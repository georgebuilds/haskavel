module Framework.Data.SchemaCheck
  ( DriftFinding (..)
  , frameworkOwnedTables
  , modelEntityDefs
  , modelWitness
  , checkSchemaDrift
  ) where

import Data.Aeson (ToJSON (..), object, (.=))
import Data.ByteString (ByteString)
import Data.Foldable (toList)
import Data.List (find, sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Database.Persist
  ( CascadeAction (..), EntityDef, EntityNameHS, FieldCascade (..), FieldDef (..), ForeignDef (..)
  , IsNullable (..), ReferenceDef (..), SqlType (..), getEntityDBName
  , getEntityForeignDefs, getEntityHaskellName, getEntityKeyFields, getEntityUniques
  , isFieldNullable, keyAndEntityFieldsDatabase, renderCascadeAction, unEntityNameDB, unFieldNameDB
  )
import Database.PostgreSQL.Simple qualified as PG
import Database.PostgreSQL.Simple.Transaction qualified as PGTx
import Database.PostgreSQL.Simple.Types qualified as PG
import Framework.Data.Migrations (MigrationConfig (..), withMigrationConnection)
import Models.Accounts qualified as Accounts
import Models.Publishing qualified as Publishing

data DriftFinding = DriftFinding
  { kind :: Text
  , tableName :: Text
  , columnName :: Maybe Text
  , expected :: Maybe Text
  , actual :: Maybe Text
  }
  deriving stock (Eq, Show)

instance ToJSON DriftFinding where
  toJSON f = object
    [ "kind" .= f.kind
    , "table" .= f.tableName
    , "column" .= f.columnName
    , "expected" .= f.expected
    , "actual" .= f.actual
    ]

data ForeignKey = ForeignKey
  { sourceColumns :: [Text]
  , targetSchema :: Text
  , targetTable :: Text
  , targetColumns :: [Text]
  , deleteRule :: Text
  }
  deriving stock (Eq)

frameworkOwnedTables :: [Text]
frameworkOwnedTables = ["schema_migrations", "job_queue", "job_outbox"]

modelEntityDefs :: [EntityDef]
modelEntityDefs = Accounts.entityDefs <> Publishing.entityDefs

tableOf :: EntityDef -> Text
tableOf = unEntityNameDB . getEntityDBName

columnOf :: FieldDef -> Text
columnOf = unFieldNameDB . fieldDB

keysOf :: EntityDef -> [Text]
keysOf = map columnOf . toList . getEntityKeyFields

modelWitness :: [EntityDef] -> ByteString
modelWitness = TE.encodeUtf8 . T.pack . show . map describeEntity . sortOn tableOf
  where
    describeEntity entity =
      ( tableOf entity
      , keysOf entity
      , sortOn columnOf (toList (keyAndEntityFieldsDatabase entity))
      , getEntityUniques entity
      , getEntityForeignDefs entity
      )

acceptableTypes :: SqlType -> [Text]
acceptableTypes ty = case ty of
  SqlString -> ["text", "varchar"]
  SqlInt32 -> ["int4"]
  SqlInt64 -> ["int8"]
  SqlReal -> ["float8"]
  SqlNumeric _ _ -> ["numeric"]
  SqlBool -> ["bool"]
  SqlDay -> ["date"]
  SqlTime -> ["time"]
  SqlDayTime -> ["timestamptz"]
  SqlBlob -> ["bytea"]
  SqlOther name -> [name]

checkSchemaDrift :: MigrationConfig -> [EntityDef] -> IO [DriftFinding]
checkSchemaDrift cfg models = withMigrationConnection cfg $ \conn ->
  PGTx.withTransactionMode (PGTx.TransactionMode PGTx.RepeatableRead PGTx.ReadOnly) conn $ do
    let scope = PG.Only cfg.targetSchema
    tables <- map PG.fromOnly <$> PG.query conn
      "SELECT table_name FROM information_schema.tables WHERE table_schema = ? AND table_type = 'BASE TABLE' ORDER BY table_name" scope
    columns <- PG.query conn
      "SELECT table_name, column_name, udt_name, is_nullable = 'YES' FROM information_schema.columns WHERE table_schema = ? ORDER BY table_name, ordinal_position" scope
    primaryKeys <- PG.query conn
      "SELECT r.relname, array_agg(a.attname::text ORDER BY k.ord) FROM pg_constraint c JOIN pg_class r ON r.oid = c.conrelid JOIN pg_namespace n ON n.oid = r.relnamespace CROSS JOIN LATERAL unnest(c.conkey) WITH ORDINALITY k(num,ord) JOIN pg_attribute a ON a.attrelid = r.oid AND a.attnum = k.num WHERE n.nspname = ? AND c.contype = 'p' GROUP BY c.oid,r.relname" scope
      :: IO [(Text, PG.PGArray Text)]
    foreignKeys <- PG.query conn
      "SELECT r.relname, array_agg(a.attname::text ORDER BY k.ord), fn.nspname, fr.relname, array_agg(fa.attname::text ORDER BY k.ord), c.confdeltype::text FROM pg_constraint c JOIN pg_class r ON r.oid = c.conrelid JOIN pg_namespace n ON n.oid = r.relnamespace JOIN pg_class fr ON fr.oid = c.confrelid JOIN pg_namespace fn ON fn.oid = fr.relnamespace CROSS JOIN LATERAL unnest(c.conkey,c.confkey) WITH ORDINALITY k(src,dst,ord) JOIN pg_attribute a ON a.attrelid = r.oid AND a.attnum = k.src JOIN pg_attribute fa ON fa.attrelid = fr.oid AND fa.attnum = k.dst WHERE n.nspname = ? AND c.contype = 'f' GROUP BY c.oid,r.relname,fn.nspname,fr.relname ORDER BY r.relname,c.conname" scope
      :: IO [(Text, PG.PGArray Text, Text, Text, PG.PGArray Text, Text)]
    let modelsByName = Map.fromList [(getEntityHaskellName entity, entity) | entity <- models]
        cols = Map.fromListWith Map.union [(t, Map.singleton c (ty, nullable)) | (t, c, ty, nullable) <- columns]
        keys = Map.fromList [(t, PG.fromPGArray fs) | (t, fs) <- primaryKeys]
        fks = Map.fromListWith (<>)
          [ (t, [ForeignKey (PG.fromPGArray cs) targetNs target (PG.fromPGArray targetCs) (decodeRule rule)])
          | (t, cs, targetNs, target, targetCs, rule) <- foreignKeys ]
        expectedTables = map tableOf models
        checkTable entity
          | tableOf entity `notElem` tables = [finding "MissingDatabaseTable" (tableOf entity)]
          | otherwise =
              let table = tableOf entity
                  liveCols = Map.findWithDefault Map.empty table cols
                  fields = toList (keyAndEntityFieldsDatabase entity)
                  extra = [atColumn "UnmappedDatabaseColumn" table name | name <- Map.keys liveCols, name `notElem` map columnOf fields]
                  key = Map.findWithDefault [] table keys
                  keyDiff = [DriftFinding "MissingPrimaryKey" table Nothing (Just (T.intercalate "," (keysOf entity))) (Just (T.intercalate "," key)) | key /= keysOf entity]
                  implicitRefs = mapMaybe (fieldKey modelsByName cfg.targetSchema entity) fields
                  explicitRefs = map (explicitKey cfg.targetSchema) (getEntityForeignDefs entity)
                  refs = Map.findWithDefault [] table fks
              in concatMap (checkColumn table liveCols) fields <> extra <> keyDiff
                  <> concatMap (checkForeignKey table refs) (implicitRefs <> explicitRefs)
    pure (concatMap checkTable (sortOn tableOf models)
          <> [finding "UnmappedDatabaseTable" t | t <- tables, t `notElem` expectedTables, t `notElem` frameworkOwnedTables])

finding :: Text -> Text -> DriftFinding
finding tag table = DriftFinding tag table Nothing Nothing Nothing

atColumn :: Text -> Text -> Text -> DriftFinding
atColumn tag table name = (finding tag table) { columnName = Just name }

checkColumn :: Text -> Map.Map Text (Text, Bool) -> FieldDef -> [DriftFinding]
checkColumn table live field =
  let name = columnOf field
      expectedTypes = acceptableTypes (fieldSqlType field)
      nullable = case isFieldNullable field of
        Nullable _ -> True
        NotNullable -> False
      nullability b = if b then "NULL" else "NOT NULL"
  in case Map.lookup name live of
    Nothing -> [atColumn "MissingDatabaseColumn" table name]
    Just (ty, allowsNull) ->
      [DriftFinding "ColumnTypeMismatch" table (Just name) (Just (T.intercalate " or " expectedTypes)) (Just ty) | ty `notElem` expectedTypes]
      <> [DriftFinding "NullabilityMismatch" table (Just name) (Just (nullability nullable)) (Just (nullability allowsNull)) | nullable /= allowsNull]

fieldKey :: Map.Map EntityNameHS EntityDef -> Text -> EntityDef -> FieldDef -> Maybe ForeignKey
fieldKey models schema entity field =
  let keyFor target = ForeignKey [columnOf field] schema (tableOf target) (keysOf target) (encodeRule (fieldCascade field))
  in case fieldReference field of
    ForeignRef target -> keyFor <$> Map.lookup target models
    SelfReference -> Just (keyFor entity)
    _ -> Nothing

explicitKey :: Text -> ForeignDef -> ForeignKey
explicitKey schema ref =
  let (sources, targets) = unzip (foreignFields ref)
  in ForeignKey (map (unFieldNameDB . snd) sources) schema (unEntityNameDB (foreignRefTableDBName ref))
      (map (unFieldNameDB . snd) targets) (encodeRule (foreignFieldCascade ref))

encodeRule :: FieldCascade -> Text
encodeRule = renderCascadeAction . fromMaybe NoAction . fcOnDelete

decodeRule :: Text -> Text
decodeRule rule = case rule of
  "a" -> "NO ACTION"
  "r" -> "RESTRICT"
  "c" -> "CASCADE"
  "n" -> "SET NULL"
  "d" -> "SET DEFAULT"
  other -> other

checkForeignKey :: Text -> [ForeignKey] -> ForeignKey -> [DriftFinding]
checkForeignKey table live expectedKey =
  let matches key = key.sourceColumns == expectedKey.sourceColumns
        && key.targetSchema == expectedKey.targetSchema
        && key.targetTable == expectedKey.targetTable
        && key.targetColumns == expectedKey.targetColumns
      source = Just (T.intercalate "," expectedKey.sourceColumns)
      target = Just (expectedKey.targetSchema <> "." <> expectedKey.targetTable <> "(" <> T.intercalate "," expectedKey.targetColumns <> ")")
  in case find matches live of
    Nothing -> [DriftFinding "MissingForeignKeyConstraint" table source target Nothing]
    Just key -> [DriftFinding "ForeignKeyDeleteRuleMismatch" table source (Just expectedKey.deleteRule) (Just key.deleteRule) | key.deleteRule /= expectedKey.deleteRule]
