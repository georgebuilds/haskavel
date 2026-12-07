module Haskavel.Data.SchemaCheck (
  DriftFinding (..),
  DraftSqlWarning (..),
  DraftSqlReport (..),
  CatalogColumn (..),
  CatalogForeignKey (..),
  CatalogSnapshot (..),
  frameworkOwnedTables,
  modelWitness,
  acceptableTypesForDialect,
  inspectCatalogSnapshot,
  checkSchemaDrift,
  checkSchemaDriftWith,
  diffCatalogAgainstModels,
  diffCatalogAgainstModelsForDialect,
  renderDraftSql,
  renderDraftSqlForDialect,
  generateDraftSql,
  generateDraftSqlWith,
) where

import Control.Exception (throwIO)
import Control.Monad (forM, unless)
import Data.Aeson (ToJSON (..), object, (.=))
import Data.ByteString (ByteString)
import Data.Foldable (toList)
import Data.List (find, groupBy, nub, sort, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Database.Persist (
  CascadeAction (..),
  EntityDef,
  EntityNameHS,
  FieldAttr (..),
  FieldCascade (..),
  FieldDef (..),
  ForeignDef (..),
  IsNullable (..),
  PersistValue (..),
  ReferenceDef (..),
  SqlType (..),
  UniqueDef,
  getEntityDBName,
  getEntityForeignDefs,
  getEntityHaskellName,
  getEntityKeyFields,
  getEntityUniques,
  isFieldNullable,
  keyAndEntityFieldsDatabase,
  renderCascadeAction,
  unEntityNameDB,
  unFieldNameDB,
  uniqueFields,
 )
import Database.PostgreSQL.Simple qualified as PG
import Database.PostgreSQL.Simple.Transaction qualified as PGTx
import Database.PostgreSQL.Simple.Types qualified as PG
import Haskavel.Config.Secret (
  DbDialect (..),
  detectDatabaseDialect,
  isMemorySqliteTarget,
  sqliteFilePathFromUrl,
 )
import Haskavel.Data.Migrations (
  MigrationConfig (..),
  MigrationError (..),
  withMigrationConnection,
 )
import Haskavel.Data.Sqlite (
  defaultSqliteBusyTimeoutMs,
  querySqliteRows,
  withSqliteConn,
 )
import System.Directory (doesFileExist)

data DriftFinding = DriftFinding
  { kind :: !Text
  , tableName :: !Text
  , columnName :: !(Maybe Text)
  , expected :: !(Maybe Text)
  , actual :: !(Maybe Text)
  }
  deriving stock (Eq, Ord, Show)

instance ToJSON DriftFinding where
  toJSON f =
    object
      [ "kind" .= f.kind
      , "table" .= f.tableName
      , "column" .= f.columnName
      , "expected" .= f.expected
      , "actual" .= f.actual
      ]

data DraftSqlWarning = DraftSqlWarning
  { warnKind :: !Text
  , warnTable :: !Text
  , warnColumn :: !(Maybe Text)
  , warnDetail :: !Text
  }
  deriving stock (Eq, Show)

instance ToJSON DraftSqlWarning where
  toJSON w =
    object
      [ "kind" .= w.warnKind
      , "table" .= w.warnTable
      , "column" .= w.warnColumn
      , "detail" .= w.warnDetail
      ]

data DraftSqlReport = DraftSqlReport
  { databaseSchema :: !Text
  , suggestedSlug :: !Text
  , hasChanges :: !Bool
  , draftSql :: !Text
  , statementsCount :: !Int
  , warnings :: ![DraftSqlWarning]
  }
  deriving stock (Eq, Show)

instance ToJSON DraftSqlReport where
  toJSON r =
    object
      [ "schemaVersion" .= (1 :: Int)
      , "databaseSchema" .= r.databaseSchema
      , "suggestedSlug" .= r.suggestedSlug
      , "hasChanges" .= r.hasChanges
      , "draftSql" .= r.draftSql
      , "statementsCount" .= r.statementsCount
      , "warnings" .= r.warnings
      ]

data CatalogColumn = CatalogColumn
  { colName :: !Text
  , colUdtName :: !Text
  , colNullable :: !Bool
  }
  deriving stock (Eq, Ord, Show)

data CatalogForeignKey = CatalogForeignKey
  { fkSourceColumns :: ![Text]
  , fkTargetSchema :: !Text
  , fkTargetTable :: !Text
  , fkTargetColumns :: ![Text]
  , fkDeleteRule :: !Text
  }
  deriving stock (Eq, Ord, Show)

data CatalogSnapshot = CatalogSnapshot
  { snapTables :: ![Text]
  , snapColumns :: !(Map Text (Map Text CatalogColumn))
  , snapPrimaryKeys :: !(Map Text [Text])
  , snapUniqueConstraints :: !(Map Text [[Text]])
  , snapForeignKeys :: !(Map Text [CatalogForeignKey])
  }
  deriving stock (Eq, Show)

emptyCatalogSnapshot :: CatalogSnapshot
emptyCatalogSnapshot =
  CatalogSnapshot
    { snapTables = []
    , snapColumns = Map.empty
    , snapPrimaryKeys = Map.empty
    , snapUniqueConstraints = Map.empty
    , snapForeignKeys = Map.empty
    }

-- | Tables managed by framework infrastructure rather than application Persistent models.
frameworkOwnedTables :: [Text]
frameworkOwnedTables =
  [ "schema_migrations"
  , "job_queue"
  , "job_outbox"
  , "auth_session"
  , "auth_token"
  , "login_attempt"
  , "scheduled_task_run"
  , "app_cache_entry"
  , "rate_limit_bucket"
  , "notification_record"
  , "oauth_identity"
  , "oauth_login_attempt"
  , "workflow_execution"
  , "workflow_step_log"
  , "workflow_patch_marker"
  , "workflow_signal"
  ]

tableOf :: EntityDef -> Text
tableOf = unEntityNameDB . getEntityDBName

columnOf :: FieldDef -> Text
columnOf = unFieldNameDB . fieldDB

keysOf :: EntityDef -> [Text]
keysOf = map columnOf . toList . getEntityKeyFields

uniqueColumnsOf :: UniqueDef -> [Text]
uniqueColumnsOf = sort . map (unFieldNameDB . snd) . toList . uniqueFields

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
  SqlOther name -> otherTypeAliases (T.toLower (T.strip name))

acceptableTypesForDialect :: DbDialect -> SqlType -> [Text]
acceptableTypesForDialect DbPostgres ty = acceptableTypes ty
acceptableTypesForDialect DbSqlite ty = case ty of
  SqlString -> ["text", "varchar", "character varying"]
  SqlInt32 -> ["integer", "int", "int4"]
  SqlInt64 -> ["integer", "bigint", "int8"]
  SqlReal -> ["real", "double precision", "float8"]
  SqlNumeric _ _ -> ["numeric", "decimal", "real"]
  SqlBool -> ["boolean", "integer", "int"]
  SqlDay -> ["date", "text"]
  SqlTime -> ["time", "text"]
  SqlDayTime -> ["timestamp", "timestamptz", "datetime", "text"]
  SqlBlob -> ["blob"]
  SqlOther name -> [T.toLower (T.strip name)]

{- | Maps a lower-cased 'SqlOther' declaration to the @udt_name@ values that PostgreSQL
reports in @information_schema.columns@ for it.
-}
otherTypeAliases :: Text -> [Text]
otherTypeAliases name = case name of
  "timestamp with time zone" -> ["timestamptz"]
  "timestamp without time zone" -> ["timestamp"]
  "integer" -> ["int4"]
  "int" -> ["int4"]
  "bigint" -> ["int8"]
  "smallint" -> ["int2"]
  "boolean" -> ["bool"]
  "double precision" -> ["float8"]
  "real" -> ["float4"]
  "character varying" -> ["varchar"]
  other -> [other]

pgTypeForSqlType :: SqlType -> Text
pgTypeForSqlType ty = case ty of
  SqlString -> "TEXT"
  SqlInt32 -> "INTEGER"
  SqlInt64 -> "BIGINT"
  SqlReal -> "DOUBLE PRECISION"
  SqlNumeric p s -> "NUMERIC(" <> T.pack (show p) <> ", " <> T.pack (show s) <> ")"
  SqlBool -> "BOOLEAN"
  SqlDay -> "DATE"
  SqlTime -> "TIME"
  SqlDayTime -> "TIMESTAMPTZ"
  SqlBlob -> "BYTEA"
  SqlOther name -> name

sqliteTypeForSqlType :: SqlType -> Text
sqliteTypeForSqlType ty = case ty of
  SqlString -> "TEXT"
  SqlInt32 -> "INTEGER"
  SqlInt64 -> "INTEGER"
  SqlReal -> "REAL"
  SqlNumeric _ _ -> "NUMERIC"
  SqlBool -> "BOOLEAN"
  SqlDay -> "DATE"
  SqlTime -> "TIME"
  SqlDayTime -> "TIMESTAMP"
  SqlBlob -> "BLOB"
  SqlOther name -> name

inspectCatalogSnapshot :: MigrationConfig -> IO CatalogSnapshot
inspectCatalogSnapshot cfg =
  case detectDatabaseDialect cfg.databaseUrl of
    DbPostgres -> inspectPostgresCatalogSnapshot cfg
    DbSqlite -> inspectSqliteCatalogSnapshot cfg

inspectPostgresCatalogSnapshot :: MigrationConfig -> IO CatalogSnapshot
inspectPostgresCatalogSnapshot cfg = withMigrationConnection cfg $ \conn ->
  PGTx.withTransactionMode (PGTx.TransactionMode PGTx.RepeatableRead PGTx.ReadOnly) conn $ do
    let scope = PG.Only cfg.targetSchema
    tables <-
      map PG.fromOnly
        <$> PG.query
          conn
          "SELECT table_name FROM information_schema.tables WHERE table_schema = ? AND table_type = 'BASE TABLE' ORDER BY table_name"
          scope
    columns <-
      PG.query
        conn
        "SELECT table_name, column_name, udt_name, is_nullable = 'YES' FROM information_schema.columns WHERE table_schema = ? ORDER BY table_name, ordinal_position"
        scope ::
        IO [(Text, Text, Text, Bool)]
    primaryKeys <-
      PG.query
        conn
        "SELECT r.relname, array_agg(a.attname::text ORDER BY k.ord) FROM pg_constraint c JOIN pg_class r ON r.oid = c.conrelid JOIN pg_namespace n ON n.oid = r.relnamespace CROSS JOIN LATERAL unnest(c.conkey) WITH ORDINALITY k(num,ord) JOIN pg_attribute a ON a.attrelid = r.oid AND a.attnum = k.num WHERE n.nspname = ? AND c.contype = 'p' GROUP BY c.oid,r.relname"
        scope ::
        IO [(Text, PG.PGArray Text)]
    uniqueConstraints <-
      PG.query
        conn
        "SELECT r.relname, array_agg(a.attname::text ORDER BY k.ord) FROM pg_constraint c JOIN pg_class r ON r.oid = c.conrelid JOIN pg_namespace n ON n.oid = r.relnamespace CROSS JOIN LATERAL unnest(c.conkey) WITH ORDINALITY k(num,ord) JOIN pg_attribute a ON a.attrelid = r.oid AND a.attnum = k.num WHERE n.nspname = ? AND c.contype = 'u' GROUP BY c.oid,r.relname"
        scope ::
        IO [(Text, PG.PGArray Text)]
    uniqueIndexes <-
      PG.query
        conn
        "SELECT t.relname, array_agg(a.attname::text ORDER BY k.ord) FROM pg_index ix JOIN pg_class t ON t.oid = ix.indrelid JOIN pg_namespace n ON n.oid = t.relnamespace CROSS JOIN LATERAL unnest(ix.indkey) WITH ORDINALITY k(num,ord) JOIN pg_attribute a ON a.attrelid = t.oid AND a.attnum = k.num WHERE n.nspname = ? AND ix.indisunique AND ix.indisvalid AND ix.indpred IS NULL AND ix.indexprs IS NULL AND k.ord <= ix.indnkeyatts GROUP BY ix.indexrelid, t.relname"
        scope ::
        IO [(Text, PG.PGArray Text)]
    foreignKeys <-
      PG.query
        conn
        "SELECT r.relname, array_agg(a.attname::text ORDER BY k.ord), fn.nspname, fr.relname, array_agg(fa.attname::text ORDER BY k.ord), c.confdeltype::text FROM pg_constraint c JOIN pg_class r ON r.oid = c.conrelid JOIN pg_namespace n ON n.oid = r.relnamespace JOIN pg_class fr ON fr.oid = c.confrelid JOIN pg_namespace fn ON fn.oid = fr.relnamespace CROSS JOIN LATERAL unnest(c.conkey,c.confkey) WITH ORDINALITY k(src,dst,ord) JOIN pg_attribute a ON a.attrelid = r.oid AND a.attnum = k.src JOIN pg_attribute fa ON fa.attrelid = fr.oid AND fa.attnum = k.dst WHERE n.nspname = ? AND c.contype = 'f' GROUP BY c.oid,r.relname,fn.nspname,fr.relname ORDER BY r.relname,c.conname"
        scope ::
        IO [(Text, PG.PGArray Text, Text, Text, PG.PGArray Text, Text)]
    let colMap =
          Map.fromListWith
            Map.union
            [ (t, Map.singleton c (CatalogColumn c ty nullable))
            | (t, c, ty, nullable) <- columns
            ]
        pkMap = Map.fromList [(t, PG.fromPGArray fs) | (t, fs) <- primaryKeys]
        uniqMap =
          Map.map (nub . sort) $
            Map.fromListWith
              (<>)
              [ (t, [sort (PG.fromPGArray fs)])
              | (t, fs) <- uniqueConstraints <> uniqueIndexes
              ]
        fkMap =
          Map.fromListWith
            (<>)
            [ ( t
              ,
                [ CatalogForeignKey
                    { fkSourceColumns = PG.fromPGArray cs
                    , fkTargetSchema = targetNs
                    , fkTargetTable = target
                    , fkTargetColumns = PG.fromPGArray targetCs
                    , fkDeleteRule = decodeRule rule
                    }
                ]
              )
            | (t, cs, targetNs, target, targetCs, rule) <- foreignKeys
            ]
    pure
      CatalogSnapshot
        { snapTables = tables
        , snapColumns = colMap
        , snapPrimaryKeys = pkMap
        , snapUniqueConstraints = uniqMap
        , snapForeignKeys = fkMap
        }

inspectSqliteCatalogSnapshot :: MigrationConfig -> IO CatalogSnapshot
inspectSqliteCatalogSnapshot cfg = do
  unless (cfg.targetSchema == "main") $
    throwIO
      (InvalidMigrationConfig ("SQLite only supports target schema \"main\", got: " <> cfg.targetSchema))
  target <-
    case sqliteFilePathFromUrl cfg.databaseUrl of
      Just t | not (T.null (T.strip t)) -> pure t
      _ -> throwIO (InvalidMigrationConfig "Invalid SQLite DATABASE_URL: missing database target path")
  exists <-
    if isMemorySqliteTarget target
      then pure True
      else doesFileExist (T.unpack target)
  if not exists
    then pure emptyCatalogSnapshot
    else withSqliteConn target defaultSqliteBusyTimeoutMs $ \conn -> do
      tableRows <-
        querySqliteRows
          conn
          "SELECT name FROM sqlite_master WHERE type = 'table' AND name NOT LIKE 'sqlite_%' ORDER BY name"
          []
      let tables = [name | [PersistText name] <- tableRows]
      -- First pass: columns and primary keys (needed to resolve implicit FK target columns).
      colAndPk <-
        forM tables $ \tbl -> do
          infoRows <- querySqliteRows conn ("PRAGMA table_info(" <> quoteIdent tbl <> ");") []
          let parsed = mapMaybe parseTableInfoRow infoRows
              cols =
                Map.fromList
                  [ (colNameTxt, CatalogColumn colNameTxt normType ((notnull == 0) && (pkOrd == 0)))
                  | (colNameTxt, normType, notnull, pkOrd) <- parsed
                  ]
              pkCols =
                map (\(c, _, _, _) -> c) $
                  sortOn (\(_, _, _, p) -> p) $
                    filter (\(_, _, _, p) -> p > 0) parsed
          pure (tbl, cols, pkCols)
      let colMap = Map.fromList [(t, cs) | (t, cs, _) <- colAndPk]
          pkMap = Map.fromList [(t, pks) | (t, _, pks) <- colAndPk, not (null pks)]
      -- Second pass: unique constraints / unique indexes and foreign keys.
      uniqPairs <-
        forM tables $ \tbl -> do
          idxRows <- querySqliteRows conn ("PRAGMA index_list(" <> quoteIdent tbl <> ");") []
          let uniqueIdxNames =
                [ idxName
                | [_, PersistText idxName, PersistInt64 isUniq, _, PersistInt64 isPartial] <- idxRows
                , isUniq /= 0
                , isPartial == 0
                ]
          uniqColSets <-
            forM uniqueIdxNames $ \idxName -> do
              idxInfoRows <- querySqliteRows conn ("PRAGMA index_info(" <> quoteIdent idxName <> ");") []
              let parsedIdxCols =
                    [ case colVal of
                        PersistText c | cid >= 0 -> Just c
                        _ -> Nothing
                    | [_, PersistInt64 cid, colVal] <- idxInfoRows
                    ]
              if null parsedIdxCols || any (== Nothing) parsedIdxCols
                then pure Nothing
                else pure (Just (sort (mapMaybe id parsedIdxCols)))
          pure (tbl, nub (sort (mapMaybe id uniqColSets)))
      fkPairs <-
        forM tables $ \tbl -> do
          fkRows <- querySqliteRows conn ("PRAGMA foreign_key_list(" <> quoteIdent tbl <> ");") []
          let parsedFks = mapMaybe parseForeignKeyRow fkRows
              grouped =
                groupBy (\a b -> fkRowId a == fkRowId b) $
                  sortOn (\r -> (fkRowId r, fkRowSeq r)) parsedFks
              builtFks = map (buildCatalogFk pkMap) grouped
          pure (tbl, builtFks)
      pure
        CatalogSnapshot
          { snapTables = tables
          , snapColumns = colMap
          , snapPrimaryKeys = pkMap
          , snapUniqueConstraints = Map.fromList [(t, us) | (t, us) <- uniqPairs, not (null us)]
          , snapForeignKeys = Map.fromList [(t, fks) | (t, fks) <- fkPairs, not (null fks)]
          }
  where
    normalizeSqliteType rawType =
      T.toLower (T.strip (T.takeWhile (/= '(') rawType))

    parseTableInfoRow [_, PersistText colNameTxt, PersistText rawType, PersistInt64 notnull, _, PersistInt64 pkOrd] =
      Just (colNameTxt, normalizeSqliteType rawType, notnull, pkOrd)
    parseTableInfoRow _ = Nothing

    parseForeignKeyRow
      [ PersistInt64 fid
        , PersistInt64 seqNo
        , PersistText targetTbl
        , PersistText fromCol
        , toColVal
        , _
        , PersistText onDel
        , _
        ] =
        let mToCol = case toColVal of
              PersistText t | not (T.null (T.strip t)) -> Just t
              _ -> Nothing
         in Just (fid, seqNo, targetTbl, fromCol, mToCol, T.toUpper (T.strip onDel))
    parseForeignKeyRow _ = Nothing

    fkRowId (fid, _, _, _, _, _) = fid
    fkRowSeq (_, seqNo, _, _, _, _) = seqNo

    buildCatalogFk pkMap rows =
      case rows of
        [] -> error "empty foreign key group"
        firstRow@(_, _, targetTbl, _, _, delRule) : _ ->
          let targetPks = Map.findWithDefault ["id"] targetTbl pkMap
              srcCols = [fromC | (_, _, _, fromC, _, _) <- rows]
              dstCols =
                zipWith
                  ( \(_, _, _, _, mTo, _) idx ->
                      fromMaybe (if idx < length targetPks then targetPks !! idx else "id") mTo
                  )
                  rows
                  [0 :: Int ..]
              _ = firstRow
           in CatalogForeignKey
                { fkSourceColumns = srcCols
                , fkTargetSchema = "main"
                , fkTargetTable = targetTbl
                , fkTargetColumns = dstCols
                , fkDeleteRule = delRule
                }

diffCatalogAgainstModels ::
  Text ->
  [Text] ->
  CatalogSnapshot ->
  [EntityDef] ->
  [DriftFinding]
diffCatalogAgainstModels = diffCatalogAgainstModelsForDialect DbPostgres

diffCatalogAgainstModelsForDialect ::
  DbDialect ->
  Text ->
  [Text] ->
  CatalogSnapshot ->
  [EntityDef] ->
  [DriftFinding]
diffCatalogAgainstModelsForDialect dialect targetSchema ignoredTables snap models =
  concatMap checkTable (sortOn tableOf models)
    <> [ finding "UnmappedDatabaseTable" t
       | t <- snap.snapTables
       , t `notElem` expectedTables
       , t `notElem` ignoredTables
       ]
  where
    modelsByName = Map.fromList [(getEntityHaskellName entity, entity) | entity <- models]
    expectedTables = map tableOf models

    checkTable entity
      | tableOf entity `notElem` snap.snapTables = [finding "MissingDatabaseTable" (tableOf entity)]
      | otherwise =
          let tbl = tableOf entity
              liveCols = Map.findWithDefault Map.empty tbl snap.snapColumns
              fields = toList (keyAndEntityFieldsDatabase entity)
              fieldColNames = map columnOf fields
              extraCols =
                [ atColumn "UnmappedDatabaseColumn" tbl name
                | name <- Map.keys liveCols
                , name `notElem` fieldColNames
                ]
              livePk = Map.findWithDefault [] tbl snap.snapPrimaryKeys
              pkDiff =
                [ DriftFinding
                    "MissingPrimaryKey"
                    tbl
                    Nothing
                    (Just (T.intercalate "," (keysOf entity)))
                    (Just (T.intercalate "," livePk))
                | livePk /= keysOf entity
                ]
              liveUniques = Map.findWithDefault [] tbl snap.snapUniqueConstraints
              uniqDiffs = concatMap (checkUnique tbl liveUniques) (getEntityUniques entity)
              implicitRefs = mapMaybe (fieldKey modelsByName targetSchema entity) fields
              explicitRefs = map (explicitKey targetSchema) (getEntityForeignDefs entity)
              liveFks = Map.findWithDefault [] tbl snap.snapForeignKeys
           in concatMap (checkColumn dialect tbl liveCols) fields
                <> extraCols
                <> pkDiff
                <> uniqDiffs
                <> concatMap (checkForeignKey tbl liveFks) (implicitRefs <> explicitRefs)

checkSchemaDrift :: MigrationConfig -> [EntityDef] -> IO [DriftFinding]
checkSchemaDrift cfg models = checkSchemaDriftWith cfg models frameworkOwnedTables

checkSchemaDriftWith :: MigrationConfig -> [EntityDef] -> [Text] -> IO [DriftFinding]
checkSchemaDriftWith cfg models ignoredTables = do
  snap <- inspectCatalogSnapshot cfg
  let dialect = detectDatabaseDialect cfg.databaseUrl
  pure (diffCatalogAgainstModelsForDialect dialect cfg.targetSchema ignoredTables snap models)

finding :: Text -> Text -> DriftFinding
finding tag tbl = DriftFinding tag tbl Nothing Nothing Nothing

atColumn :: Text -> Text -> Text -> DriftFinding
atColumn tag tbl name = (finding tag tbl) {columnName = Just name}

checkColumn :: DbDialect -> Text -> Map Text CatalogColumn -> FieldDef -> [DriftFinding]
checkColumn dialect tbl live field =
  let name = columnOf field
      expectedTypes = acceptableTypesForDialect dialect (fieldSqlType field)
      nullable = case isFieldNullable field of
        Nullable _ -> True
        NotNullable -> False
      nullability b = if b then "NULL" else "NOT NULL"
   in case Map.lookup name live of
        Nothing -> [atColumn "MissingDatabaseColumn" tbl name]
        Just catCol ->
          [ DriftFinding
              "ColumnTypeMismatch"
              tbl
              (Just name)
              (Just (T.intercalate " or " expectedTypes))
              (Just catCol.colUdtName)
          | catCol.colUdtName `notElem` expectedTypes
          ]
            <> [ DriftFinding
                   "NullabilityMismatch"
                   tbl
                   (Just name)
                   (Just (nullability nullable))
                   (Just (nullability catCol.colNullable))
               | nullable /= catCol.colNullable
               ]

checkUnique :: Text -> [[Text]] -> UniqueDef -> [DriftFinding]
checkUnique tbl liveUniques udef =
  let cols = uniqueColumnsOf udef
   in if cols `elem` liveUniques
        then []
        else
          [ DriftFinding
              "MissingUniqueConstraint"
              tbl
              (Just (T.intercalate "," cols))
              (Just ("UNIQUE(" <> T.intercalate ", " cols <> ")"))
              Nothing
          ]

fieldKey ::
  Map EntityNameHS EntityDef ->
  Text ->
  EntityDef ->
  FieldDef ->
  Maybe CatalogForeignKey
fieldKey models schema entity field =
  let keyFor target =
        CatalogForeignKey
          { fkSourceColumns = [columnOf field]
          , fkTargetSchema = schema
          , fkTargetTable = tableOf target
          , fkTargetColumns = keysOf target
          , fkDeleteRule = encodeRule (fieldCascade field)
          }
   in case fieldReference field of
        ForeignRef target -> keyFor <$> Map.lookup target models
        SelfReference -> Just (keyFor entity)
        _ -> Nothing

explicitKey :: Text -> ForeignDef -> CatalogForeignKey
explicitKey schema ref =
  let (sources, targets) = unzip (foreignFields ref)
   in CatalogForeignKey
        { fkSourceColumns = map (unFieldNameDB . snd) sources
        , fkTargetSchema = schema
        , fkTargetTable = unEntityNameDB (foreignRefTableDBName ref)
        , fkTargetColumns = map (unFieldNameDB . snd) targets
        , fkDeleteRule = encodeRule (foreignFieldCascade ref)
        }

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

checkForeignKey :: Text -> [CatalogForeignKey] -> CatalogForeignKey -> [DriftFinding]
checkForeignKey tbl live expectedKey =
  let matches key =
        key.fkSourceColumns == expectedKey.fkSourceColumns
          && key.fkTargetSchema == expectedKey.fkTargetSchema
          && key.fkTargetTable == expectedKey.fkTargetTable
          && key.fkTargetColumns == expectedKey.fkTargetColumns
      source = Just (T.intercalate "," expectedKey.fkSourceColumns)
      target =
        Just
          ( expectedKey.fkTargetSchema
              <> "."
              <> expectedKey.fkTargetTable
              <> "("
              <> T.intercalate "," expectedKey.fkTargetColumns
              <> ")"
          )
   in case find matches live of
        Nothing -> [DriftFinding "MissingForeignKeyConstraint" tbl source target Nothing]
        Just key ->
          [ DriftFinding
              "ForeignKeyDeleteRuleMismatch"
              tbl
              source
              (Just expectedKey.fkDeleteRule)
              (Just key.fkDeleteRule)
          | key.fkDeleteRule /= expectedKey.fkDeleteRule
          ]

fieldDefaultSql :: FieldDef -> Maybe Text
fieldDefaultSql field =
  listToMaybeDefault [defExpr | FieldAttrDefault defExpr <- fieldAttrs field]
  where
    listToMaybeDefault [] = Nothing
    listToMaybeDefault (x : _) = Just x

isNonConstantDefault :: Text -> Bool
isNonConstantDefault raw =
  let trimmed = T.strip raw
   in "(" `T.isInfixOf` trimmed
        || T.toLower trimmed `elem` ["current_timestamp", "current_date", "current_time"]

sqliteCreateTableDefault :: Text -> Text
sqliteCreateTableDefault raw =
  let lower = T.toLower (T.strip raw)
   in if lower == "now()" || lower == "current_timestamp"
        then "(strftime('%Y-%m-%dT%H:%M:%fZ', 'now'))"
        else raw

quoteIdent :: Text -> Text
quoteIdent ident = "\"" <> T.replace "\"" "\"\"" ident <> "\""

-- | Restricts a suggested slug to the @^[a-z0-9_]+$@ grammar accepted by migration filenames.
sanitizeSlug :: Text -> Text
sanitizeSlug raw =
  let lowered = T.map (\c -> if isSlugChar c then c else '_') (T.toLower raw)
      collapsed = T.intercalate "_" (filter (not . T.null) (T.splitOn "_" lowered))
      capped = T.dropWhileEnd (== '_') (T.take 64 collapsed)
   in if T.null capped then "schema_sync" else capped
  where
    isSlugChar c = (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || c == '_'

renderDraftSql :: Text -> [Text] -> CatalogSnapshot -> [EntityDef] -> DraftSqlReport
renderDraftSql = renderDraftSqlForDialect DbPostgres

renderDraftSqlForDialect ::
  DbDialect ->
  Text ->
  [Text] ->
  CatalogSnapshot ->
  [EntityDef] ->
  DraftSqlReport
renderDraftSqlForDialect dialect targetSchema ignoredTables snap models =
  let modelsByName = Map.fromList [(getEntityHaskellName e, e) | e <- models]
      orderedModels = sortModelsByFk modelsByName models
      findings = diffCatalogAgainstModelsForDialect dialect targetSchema ignoredTables snap models
      (stmts, comments, warns) = foldMap (renderEntity modelsByName findings) orderedModels
      unmappedTableWarns =
        [ ( "-- REVIEW: unmapped table "
              <> quoteIdent t
              <> " exists in database (omitted destructive DROP TABLE)."
          , DraftSqlWarning
              { warnKind = "DestructiveChangeOmitted"
              , warnTable = t
              , warnColumn = Nothing
              , warnDetail = "Live table is not mapped by any Persistent EntityDef; destructive DROP TABLE omitted."
              }
          )
        | f <- findings
        , f.kind == "UnmappedDatabaseTable"
        , let t = f.tableName
        ]
      allComments = comments <> map fst unmappedTableWarns
      allWarns = warns <> map snd unmappedTableWarns
      createdTables = [tableOf e | e <- orderedModels, tableOf e `notElem` snap.snapTables]
      alteredTables =
        [ tableOf e
        | e <- orderedModels
        , tableOf e `elem` snap.snapTables
        , any (\f -> f.tableName == tableOf e && f.kind `elem` statementKinds) findings
        ]
      statementKinds = ["MissingDatabaseColumn", "MissingUniqueConstraint", "MissingForeignKeyConstraint"]
      slug
        | not (null createdTables) =
            sanitizeSlug ("create_" <> T.intercalate "_and_" (take 3 createdTables))
        | not (null alteredTables) = sanitizeSlug ("alter_" <> T.intercalate "_and_" (take 3 alteredTables))
        | otherwise = "schema_sync"
      dialectLabel =
        case dialect of
          DbPostgres -> "PostgreSQL"
          DbSqlite -> "SQLite"
      header =
        T.unlines
          [ "-- DRAFT: review before committing."
          , "-- Generated by migrate:draft against " <> dialectLabel <> " schema \"" <> targetSchema <> "\"."
          , "-- This command does not execute DDL automatically."
          , "-- Review defaults, indexes, CHECK constraints, and lock impact before applying."
          ]
      bodyParts = filter (not . T.null) ([T.intercalate "\n\n" stmts, T.unlines allComments])
      fullSql =
        if null bodyParts
          then header <> "\n-- Schema is already aligned with Persistent models.\n"
          else header <> "\n" <> T.intercalate "\n\n" bodyParts <> "\n"
   in DraftSqlReport
        { databaseSchema = targetSchema
        , suggestedSlug = slug
        , hasChanges = not (null stmts) || not (null allWarns)
        , draftSql = fullSql
        , statementsCount = length stmts
        , warnings = allWarns
        }
  where
    sortModelsByFk :: Map EntityNameHS EntityDef -> [EntityDef] -> [EntityDef]
    sortModelsByFk byName ents = go [] (sortOn tableOf ents)
      where
        go acc [] = reverse acc
        go acc remaining =
          let placedNames = map tableOf acc
              (ready, blocked) = spanReady placedNames remaining
           in case ready of
                [] -> reverse acc <> remaining
                _ -> go (reverse ready <> acc) blocked

        spanReady placed = foldr classify ([], [])
          where
            classify e (rdy, blk) =
              let implicitDeps =
                    [ tableOf target
                    | f <- toList (keyAndEntityFieldsDatabase e)
                    , ForeignRef targetHs <- [fieldReference f]
                    , Just target <- [Map.lookup targetHs byName]
                    ]
                  explicitDeps =
                    [ unEntityNameDB (foreignRefTableDBName ref)
                    | ref <- getEntityForeignDefs e
                    ]
                  modelTables = map tableOf (Map.elems byName)
                  deps =
                    [ t
                    | t <- implicitDeps <> explicitDeps
                    , t /= tableOf e
                    , t `elem` modelTables
                    ]
               in if all (`elem` placed) deps
                    then (e : rdy, blk)
                    else (rdy, e : blk)

    renderEntity ::
      Map EntityNameHS EntityDef -> [DriftFinding] -> EntityDef -> ([Text], [Text], [DraftSqlWarning])
    renderEntity byName allFindings entity
      | tbl `notElem` snap.snapTables =
          ([renderCreateTable byName entity], [], [])
      | otherwise =
          let liveCols = Map.findWithDefault Map.empty tbl snap.snapColumns
              fields = toList (keyAndEntityFieldsDatabase entity)
              missingCols = [f | f <- fields, Map.notMember (columnOf f) liveCols]
              (addColStmts, addColWarns) =
                case dialect of
                  DbPostgres ->
                    let (clauses, ws) = unzip (map (renderAddColumn byName entity) missingCols)
                        stmt =
                          [ "ALTER TABLE "
                              <> quoteIdent tbl
                              <> "\n  "
                              <> T.intercalate ",\n  " clauses
                              <> ";"
                          | not (null clauses)
                          ]
                     in (stmt, concat ws)
                  DbSqlite ->
                    let (clauses, ws) = unzip (map (renderAddColumn byName entity) missingCols)
                        perColStmts =
                          [ "ALTER TABLE " <> quoteIdent tbl <> " " <> clause <> ";"
                          | clause <- clauses
                          ]
                     in (perColStmts, concat ws)
              liveUniques = Map.findWithDefault [] tbl snap.snapUniqueConstraints
              missingUniques =
                [ u
                | u <- getEntityUniques entity
                , uniqueColumnsOf u `notElem` liveUniques
                ]
              (uniqStmts, uniqWarns) = unzip (map (renderAddUnique tbl) missingUniques)
              liveFks = Map.findWithDefault [] tbl snap.snapForeignKeys
              missingColNames = map columnOf missingCols
              implicitFks = mapMaybe (fieldKey byName targetSchema entity) fields
              explicitFks = map (explicitKey targetSchema) (getEntityForeignDefs entity)
              missingFks =
                [ fk
                | fk <- implicitFks
                , not (all (`elem` missingColNames) fk.fkSourceColumns)
                , not (any (fkMatches fk) liveFks)
                ]
                  <> [ fk
                     | fk <- explicitFks
                     , not (any (fkMatches fk) liveFks)
                     ]
              (fkStmts, fkComments, fkWarns) = renderMissingFks tbl missingFks
              findingsForTbl = filter (\f -> f.tableName == tbl) allFindings
              (reviewComments, reviewWarns) = unzip (mapMaybe renderManualWarning findingsForTbl)
           in ( addColStmts <> uniqStmts <> fkStmts
              , fkComments <> reviewComments
              , addColWarns <> concat uniqWarns <> fkWarns <> reviewWarns
              )
      where
        tbl = tableOf entity

    fkMatches a b =
      a.fkSourceColumns == b.fkSourceColumns
        && a.fkTargetSchema == b.fkTargetSchema
        && a.fkTargetTable == b.fkTargetTable
        && a.fkTargetColumns == b.fkTargetColumns

    renderColumnDef :: Bool -> Map EntityNameHS EntityDef -> EntityDef -> FieldDef -> Text
    renderColumnDef isAlterAddCol byName entity field =
      let colNameTxt = columnOf field
          isPk = [colNameTxt] == keysOf entity
          inCompositePk = length (keysOf entity) > 1 && colNameTxt `elem` keysOf entity
          typeSql =
            case dialect of
              DbPostgres
                | isPk && fieldSqlType field == SqlInt64 -> "BIGSERIAL PRIMARY KEY"
                | isPk -> pgTypeForSqlType (fieldSqlType field) <> " PRIMARY KEY"
                | otherwise -> pgTypeForSqlType (fieldSqlType field)
              DbSqlite
                | isPk && fieldSqlType field == SqlInt64 -> "INTEGER PRIMARY KEY AUTOINCREMENT"
                | isPk -> sqliteTypeForSqlType (fieldSqlType field) <> " PRIMARY KEY"
                | otherwise -> sqliteTypeForSqlType (fieldSqlType field)
          nullSql
            | isPk = ""
            | inCompositePk = " NOT NULL"
            | otherwise = case isFieldNullable field of
                Nullable _ -> " NULL"
                NotNullable -> " NOT NULL"
          defSql =
            case (dialect, fieldDefaultSql field) of
              (_, Nothing) -> ""
              (DbPostgres, Just d) -> " DEFAULT " <> d
              (DbSqlite, Just d)
                | isAlterAddCol && isNonConstantDefault d ->
                    if fieldSqlType field == SqlDayTime
                      then " DEFAULT '1970-01-01T00:00:00Z'"
                      else ""
                | otherwise -> " DEFAULT " <> sqliteCreateTableDefault d
          fkSql = case fieldKey byName targetSchema entity field of
            Nothing -> ""
            Just fk ->
              " REFERENCES "
                <> quoteIdent fk.fkTargetTable
                <> "("
                <> T.intercalate ", " (map quoteIdent fk.fkTargetColumns)
                <> ") ON DELETE "
                <> fk.fkDeleteRule
       in quoteIdent colNameTxt <> " " <> typeSql <> nullSql <> defSql <> fkSql

    renderCreateTable byName entity =
      let tbl = tableOf entity
          fields = toList (keyAndEntityFieldsDatabase entity)
          colLines = map (renderColumnDef False byName entity) fields
          pkLines =
            [ "PRIMARY KEY (" <> T.intercalate ", " (map quoteIdent (keysOf entity)) <> ")"
            | length (keysOf entity) > 1
            ]
          uniqLines =
            [ "UNIQUE (" <> T.intercalate ", " (map quoteIdent (uniqueColumnsOf u)) <> ")"
            | u <- getEntityUniques entity
            ]
          explicitFkLines =
            [ "FOREIGN KEY ("
                <> T.intercalate ", " (map quoteIdent fk.fkSourceColumns)
                <> ") REFERENCES "
                <> quoteIdent fk.fkTargetTable
                <> "("
                <> T.intercalate ", " (map quoteIdent fk.fkTargetColumns)
                <> ") ON DELETE "
                <> fk.fkDeleteRule
            | fk <- map (explicitKey targetSchema) (getEntityForeignDefs entity)
            ]
       in "CREATE TABLE "
            <> quoteIdent tbl
            <> " (\n  "
            <> T.intercalate ",\n  " (colLines <> pkLines <> uniqLines <> explicitFkLines)
            <> "\n);"

    renderAddColumn byName entity field =
      let tbl = tableOf entity
          colNameTxt = columnOf field
          isNotNull = case isFieldNullable field of
            Nullable _ -> False
            NotNullable -> True
          mDef = fieldDefaultSql field
          noDefault = mDef == Nothing
          nonConstWarn =
            case (dialect, mDef) of
              (DbSqlite, Just d)
                | isNonConstantDefault d ->
                    [ DraftSqlWarning
                        { warnKind = "ManualReviewRequired"
                        , warnTable = tbl
                        , warnColumn = Just colNameTxt
                        , warnDetail =
                            "SQLite forbids non-constant defaults in ALTER TABLE ADD COLUMN; review placeholder default and backfill UPDATE."
                        }
                    ]
              _ -> []
          notNullWarn =
            [ DraftSqlWarning
                { warnKind = "ManualReviewRequired"
                , warnTable = tbl
                , warnColumn = Just colNameTxt
                , warnDetail =
                    "Adding NOT NULL column without a default requires a default or backfill on non-empty tables."
                }
            | isNotNull && noDefault
            ]
       in ("ADD COLUMN " <> renderColumnDef True byName entity field, notNullWarn <> nonConstWarn)

    renderAddUnique tbl u =
      let cols = uniqueColumnsOf u
          cname = "uq_" <> tbl <> "_" <> T.intercalate "_" cols
       in case dialect of
            DbPostgres ->
              let stmt =
                    "ALTER TABLE "
                      <> quoteIdent tbl
                      <> " ADD CONSTRAINT "
                      <> quoteIdent cname
                      <> " UNIQUE ("
                      <> T.intercalate ", " (map quoteIdent cols)
                      <> ");"
                  warn =
                    DraftSqlWarning
                      { warnKind = "ManualReviewRequired"
                      , warnTable = tbl
                      , warnColumn = Just (T.intercalate "," cols)
                      , warnDetail = "Consider CREATE UNIQUE INDEX CONCURRENTLY for large production tables."
                      }
               in (stmt, [warn])
            DbSqlite ->
              let stmt =
                    "CREATE UNIQUE INDEX "
                      <> quoteIdent cname
                      <> " ON "
                      <> quoteIdent tbl
                      <> " ("
                      <> T.intercalate ", " (map quoteIdent cols)
                      <> ");"
               in (stmt, [])

    renderMissingFks :: Text -> [CatalogForeignKey] -> ([Text], [Text], [DraftSqlWarning])
    renderMissingFks tbl fks =
      case dialect of
        DbPostgres ->
          let (stmts, warns) = unzip (map (renderAddFkPg tbl) fks)
           in (stmts, [], warns)
        DbSqlite ->
          let (comments, warns) = unzip (map (renderAddFkSqliteReview tbl) fks)
           in ([], comments, warns)

    renderAddFkPg tbl fk =
      let cname = "fk_" <> tbl <> "_" <> T.intercalate "_" fk.fkSourceColumns
          stmt =
            "ALTER TABLE "
              <> quoteIdent tbl
              <> " ADD CONSTRAINT "
              <> quoteIdent cname
              <> " FOREIGN KEY ("
              <> T.intercalate ", " (map quoteIdent fk.fkSourceColumns)
              <> ") REFERENCES "
              <> quoteIdent fk.fkTargetTable
              <> "("
              <> T.intercalate ", " (map quoteIdent fk.fkTargetColumns)
              <> ") ON DELETE "
              <> fk.fkDeleteRule
              <> ";"
          warn =
            DraftSqlWarning
              { warnKind = "ManualReviewRequired"
              , warnTable = tbl
              , warnColumn = Just (T.intercalate "," fk.fkSourceColumns)
              , warnDetail =
                  "Consider ADD CONSTRAINT ... NOT VALID followed by VALIDATE CONSTRAINT on large tables."
              }
       in (stmt, warn)

    renderAddFkSqliteReview tbl fk =
      let colsTxt = T.intercalate ", " fk.fkSourceColumns
          comment =
            "-- REVIEW: SQLite requires table recreation to add FOREIGN KEY ("
              <> colsTxt
              <> ") REFERENCES "
              <> quoteIdent fk.fkTargetTable
              <> "("
              <> T.intercalate ", " fk.fkTargetColumns
              <> ") ON DELETE "
              <> fk.fkDeleteRule
              <> " on existing table "
              <> quoteIdent tbl
              <> "."
          warn =
            DraftSqlWarning
              { warnKind = "ManualReviewRequired"
              , warnTable = tbl
              , warnColumn = Just (T.intercalate "," fk.fkSourceColumns)
              , warnDetail =
                  "SQLite does not support ALTER TABLE ADD CONSTRAINT FOREIGN KEY; recreate the table in a reviewed migration."
              }
       in (comment, warn)

    renderManualWarning f = case f.kind of
      "UnmappedDatabaseColumn" ->
        Just
          ( "-- REVIEW: unmapped column "
              <> f.tableName
              <> "."
              <> fromMaybe "" f.columnName
              <> " (omitted destructive DROP COLUMN)."
          , DraftSqlWarning
              "DestructiveChangeOmitted"
              f.tableName
              f.columnName
              "Destructive DROP COLUMN omitted for safety."
          )
      "ColumnTypeMismatch" ->
        Just
          ( "-- REVIEW: column type mismatch on "
              <> f.tableName
              <> "."
              <> fromMaybe "" f.columnName
              <> " (expected "
              <> fromMaybe "" f.expected
              <> ", actual "
              <> fromMaybe "" f.actual
              <> ")."
          , DraftSqlWarning
              "TypeChangeOmitted"
              f.tableName
              f.columnName
              "Automatic column type alteration omitted for manual review."
          )
      "NullabilityMismatch" ->
        Just
          ( "-- REVIEW: nullability mismatch on "
              <> f.tableName
              <> "."
              <> fromMaybe "" f.columnName
              <> " (expected "
              <> fromMaybe "" f.expected
              <> ", actual "
              <> fromMaybe "" f.actual
              <> ")."
          , DraftSqlWarning
              "ManualReviewRequired"
              f.tableName
              f.columnName
              "Nullability alteration requires manual review."
          )
      "ForeignKeyDeleteRuleMismatch" ->
        Just
          ( "-- REVIEW: FK delete rule mismatch on "
              <> f.tableName
              <> "."
              <> fromMaybe "" f.columnName
              <> " (expected "
              <> fromMaybe "" f.expected
              <> ", actual "
              <> fromMaybe "" f.actual
              <> ")."
          , DraftSqlWarning
              "ManualReviewRequired"
              f.tableName
              f.columnName
              "Foreign key ON DELETE rule rewrite requires manual review."
          )
      "MissingPrimaryKey" ->
        Just
          ( "-- REVIEW: primary key mismatch on "
              <> f.tableName
              <> " (expected "
              <> fromMaybe "" f.expected
              <> ", actual "
              <> fromMaybe "" f.actual
              <> ")."
          , DraftSqlWarning
              "ManualReviewRequired"
              f.tableName
              f.columnName
              "Primary key alteration requires manual review."
          )
      _ -> Nothing

generateDraftSql :: MigrationConfig -> [EntityDef] -> IO DraftSqlReport
generateDraftSql cfg models = generateDraftSqlWith cfg models frameworkOwnedTables

generateDraftSqlWith :: MigrationConfig -> [EntityDef] -> [Text] -> IO DraftSqlReport
generateDraftSqlWith cfg models ignoredTables = do
  snap <- inspectCatalogSnapshot cfg
  let dialect = detectDatabaseDialect cfg.databaseUrl
  pure (renderDraftSqlForDialect dialect cfg.targetSchema ignoredTables snap models)
