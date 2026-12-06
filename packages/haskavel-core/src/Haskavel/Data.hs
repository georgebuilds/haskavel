{- |
Module      : Haskavel.Data
Description : AppM transaction runner, Esqueleto scopes, pagination, and batch loaders.
License     : MIT

Public data-access entry point combining single-connection 'TxM' execution,
composable 'QueryScope' filters, signed cursor and bounded offset pagination,
and explicit batch loaders that prevent N+1 queries.
-}
module Haskavel.Data (
  -- * AppM transaction boundary
  transaction,
  transaction_,

  -- * Re-exported core TxM primitives (excludes Haskavel.Data.Tx.Internal)
  TxM,
  TxInfrastructureError (..),
  DbConstraintError (..),
  withSavepoint,
  runSql,
  runSqlStrictList,
  withTxPgConn,
  tryConstraint,

  -- * Not-found and constraint error translation
  requireFound,
  requireFoundOrThrow,
  getOrNotFound,
  getValOrNotFound,
  constraintToConflict,

  -- * Keyset cursor pagination (signed opaque tokens + deterministic tie-breaker)
  CursorSigningKey,
  deriveCursorSigningKey,
  CursorToken (..),
  CursorError (..),
  SortDirection (..),
  CursorParams (..),
  defaultCursorParams,
  CursorPage (..),
  encodeCursor,
  decodeCursor,
  paginateCursor,

  -- * Bounded offset pagination
  OffsetParams (..),
  defaultOffsetParams,
  OffsetPage (..),
  paginateOffset,

  -- * Composable Esqueleto query scopes
  QueryScope (..),
  matchAll,
  andScope,
  orScope,
  notScope,
  optionalScope,
  whereScopes,

  -- * Explicit batch relationship loaders (zero hidden lazy IO)
  batchLoadByKey,
  batchLoadEntitiesByKey,
  batchLoadHasMany,

  -- * Patch updates and optimistic concurrency helpers
  applyPatchValue,
  applyPatchUpdate,
  OptimisticUpdateResult (..),
) where

import Control.Exception (throwIO)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (asks)
import Crypto.Hash (SHA256)
import Crypto.MAC.HMAC (HMAC, hmac, hmacGetDigest)
import Data.Aeson (FromJSON (..), ToJSON (..), eitherDecodeStrict', object, withObject, (.:), (.=))
import Data.Aeson qualified as Aeson
import Data.ByteArray (constEq, convert)
import Data.ByteArray.Encoding (Base (Base64URLUnpadded), convertFromBase, convertToBase)
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.Int (Int64)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Database.Esqueleto.Experimental (
  Entity (..),
  EntityField,
  OrderBy,
  PersistEntity,
  PersistEntityBackend,
  PersistField,
  SqlExpr,
  SqlQuery,
  Value,
  asc,
  countRows,
  desc,
  from,
  in_,
  limit,
  not_,
  offset,
  orderBy,
  select,
  selectOne,
  table,
  unValue,
  val,
  valList,
  where_,
  (&&.),
  (<.),
  (==.),
  (>.),
  (^.),
  (||.),
 )
import Database.Persist (Key, Update, get, (=.))
import Database.Persist.Postgresql (SqlBackend)
import Database.Persist.Sql (ToBackendKey, fromSqlKey, toSqlKey)
import Haskavel.Config.Secret (Secret, exposeSecret, mkSecret)
import Haskavel.Contract (Patch (..))
import Haskavel.Core.App (AppEnv (..), AppHttpError (..), AppM)
import Haskavel.Data.Tx (
  DbConstraintError (..),
  TxInfrastructureError (..),
  TxM,
  runSql,
  runSqlStrictList,
  runTxPool,
  tryConstraint,
  withSavepoint,
  withTxPgConn,
 )

{- | Runs an atomic single-connection transaction against AppEnv.dbPool.
Throws MissingDatabasePool when AppEnv.dbPool is Nothing.
-}
transaction :: TxM (Either e a) -> AppM (Either e a)
transaction action = do
  mPool <- asks (.dbPool)
  case mPool of
    Nothing -> liftIO (throwIO MissingDatabasePool)
    Just pool -> liftIO (runTxPool pool action)

-- | Convenience wrapper for infallible read-only or write TxM blocks.
transaction_ :: TxM a -> AppM a
transaction_ action = do
  res <- transaction (Right @() <$> action)
  pure (either (\() -> error "unreachable: Right-only transaction_") id res)

-- | Translates Nothing into Left (NotFoundError message) inside TxM.
requireFound :: Text -> Maybe a -> TxM (Either AppHttpError a)
requireFound msg = pure . maybe (Left (NotFoundError msg)) Right

-- | Throws AppHttpError.NotFoundError directly inside AppM for hoistAppMToHandler 404 mapping.
requireFoundOrThrow :: Text -> Maybe a -> AppM a
requireFoundOrThrow msg = maybe (liftIO (throwIO (NotFoundError msg))) pure

getOrNotFound ::
  (PersistEntity record, PersistEntityBackend record ~ SqlBackend) =>
  Text ->
  Key record ->
  TxM (Either AppHttpError (Entity record))
getOrNotFound label key = do
  mVal <- runSql (get key)
  requireFound label (fmap (Entity key) mVal)

getValOrNotFound ::
  (PersistEntity record, PersistEntityBackend record ~ SqlBackend) =>
  Text ->
  Key record ->
  TxM (Either AppHttpError record)
getValOrNotFound label key = do
  mVal <- runSql (get key)
  requireFound label mVal

constraintToConflict :: Text -> DbConstraintError -> AppHttpError
constraintToConflict msg _ = ConflictError msg

-- * Keyset cursor pagination

cursorDomainPrefix :: ByteString
cursorDomainPrefix = "haskavel:cursor:v1:"

newtype CursorSigningKey = CursorSigningKey (Secret ByteString)
  deriving newtype (Show)

deriveCursorSigningKey :: Secret ByteString -> CursorSigningKey
deriveCursorSigningKey rootSecret =
  let mac :: HMAC SHA256
      mac = hmac (exposeSecret rootSecret) cursorDomainPrefix
      derived :: ByteString
      derived = convert (hmacGetDigest mac)
   in CursorSigningKey (mkSecret derived)

newtype CursorToken = CursorToken {unCursorToken :: Text}
  deriving stock (Eq, Ord, Show)
  deriving newtype (ToJSON, FromJSON)

data CursorError
  = InvalidCursorEncoding
  | InvalidCursorSignature
  | InvalidCursorPayload
  deriving stock (Eq, Show)

data SortDirection
  = SortAsc
  | SortDesc
  deriving stock (Eq, Show)

data CursorParams = CursorParams
  { cursorAfter :: !(Maybe CursorToken)
  , cursorLimit :: !Int
  , cursorMaxLimit :: !Int
  }
  deriving stock (Eq, Show)

defaultCursorParams :: CursorParams
defaultCursorParams =
  CursorParams
    { cursorAfter = Nothing
    , cursorLimit = 20
    , cursorMaxLimit = 100
    }

data CursorPage a = CursorPage
  { items :: ![a]
  , nextCursor :: !(Maybe CursorToken)
  , hasMore :: !Bool
  , pageLimit :: !Int
  }
  deriving stock (Eq, Show, Functor)

data CursorEnvelope k = CursorEnvelope
  { envVersion :: !Int
  , envKey :: !k
  , envId :: !Int64
  }

instance ToJSON k => ToJSON (CursorEnvelope k) where
  toJSON env =
    object
      [ "v" .= env.envVersion
      , "k" .= env.envKey
      , "id" .= env.envId
      ]

instance FromJSON k => FromJSON (CursorEnvelope k) where
  parseJSON = withObject "CursorEnvelope" $ \obj -> do
    v <- obj .: "v"
    k <- obj .: "k"
    rowId <- obj .: "id"
    pure (CursorEnvelope v k rowId)

signCursorPayload :: CursorSigningKey -> ByteString -> ByteString
signCursorPayload (CursorSigningKey keySecret) payloadB64 =
  let mac :: HMAC SHA256
      mac = hmac (exposeSecret keySecret) (cursorDomainPrefix <> payloadB64)
      digestBytes :: ByteString
      digestBytes = convert (hmacGetDigest mac)
   in convertToBase Base64URLUnpadded digestBytes

encodeCursor :: ToJSON k => CursorSigningKey -> (k, Int64) -> CursorToken
encodeCursor key (sortVal, rowId) =
  let jsonBytes = LBS.toStrict (Aeson.encode (CursorEnvelope 1 sortVal rowId))
      payloadB64 = convertToBase Base64URLUnpadded jsonBytes
      sigB64 = signCursorPayload key payloadB64
   in CursorToken (TE.decodeUtf8 (payloadB64 <> "." <> sigB64))

decodeCursor ::
  forall k. FromJSON k => CursorSigningKey -> CursorToken -> Either CursorError (k, Int64)
decodeCursor key (CursorToken raw) =
  case T.splitOn "." raw of
    [payloadTxt, sigTxt]
      | not (T.null payloadTxt) && not (T.null sigTxt) -> do
          let payloadB64 = TE.encodeUtf8 payloadTxt
              sigB64 = TE.encodeUtf8 sigTxt
              expectedSigB64 = signCursorPayload key payloadB64
          if not (constEq expectedSigB64 sigB64)
            then Left InvalidCursorSignature
            else case convertFromBase Base64URLUnpadded payloadB64 of
              Left _ -> Left InvalidCursorEncoding
              Right jsonBytes ->
                case eitherDecodeStrict' @(CursorEnvelope k) jsonBytes of
                  Left _ -> Left InvalidCursorPayload
                  Right env
                    | env.envVersion == 1 -> Right (env.envKey, env.envId)
                    | otherwise -> Left InvalidCursorPayload
    _ -> Left InvalidCursorEncoding

paginateCursor ::
  forall r k.
  ( ToBackendKey SqlBackend r
  , PersistField k
  , ToJSON k
  , FromJSON k
  ) =>
  CursorSigningKey ->
  SortDirection ->
  EntityField r k ->
  EntityField r (Key r) ->
  (r -> k) ->
  CursorParams ->
  (SqlExpr (Entity r) -> SqlQuery ()) ->
  TxM (Either CursorError (CursorPage (Entity r)))
paginateCursor signingKey direction sortField idField extractSortKey params extraFilter = do
  let safeMax = max 1 params.cursorMaxLimit
      clampedLimit = max 1 (min safeMax params.cursorLimit)
      decodedCursor =
        case params.cursorAfter of
          Nothing -> Right Nothing
          Just tok -> Just <$> decodeCursor signingKey tok
  case decodedCursor of
    Left err -> pure (Left err)
    Right mCursor -> do
      rows <- runSqlStrictList . select $ do
        row <- from $ table @r
        extraFilter row
        case mCursor of
          Nothing -> pure ()
          Just (lastSortVal, lastIdInt) -> do
            let lastKey = toSqlKey lastIdInt
            case direction of
              SortDesc ->
                where_ $
                  (row ^. sortField <. val lastSortVal)
                    ||. ( (row ^. sortField ==. val lastSortVal)
                            &&. (row ^. idField <. val lastKey)
                        )
              SortAsc ->
                where_ $
                  (row ^. sortField >. val lastSortVal)
                    ||. ( (row ^. sortField ==. val lastSortVal)
                            &&. (row ^. idField >. val lastKey)
                        )
        orderBy $ case direction of
          SortDesc -> [desc (row ^. sortField), desc (row ^. idField)]
          SortAsc -> [asc (row ^. sortField), asc (row ^. idField)]
        limit (fromIntegral (clampedLimit + 1))
        pure row
      let hasMoreRows = length rows > clampedLimit
          pageItems = take clampedLimit rows
          mNext =
            if hasMoreRows
              then case reverse pageItems of
                (Entity lastKey lastRec : _) ->
                  Just (encodeCursor signingKey (extractSortKey lastRec, fromSqlKey lastKey))
                [] -> Nothing
              else Nothing
      pure $
        Right
          CursorPage
            { items = pageItems
            , nextCursor = mNext
            , hasMore = hasMoreRows
            , pageLimit = clampedLimit
            }

-- * Bounded offset pagination

data OffsetParams = OffsetParams
  { offsetPage :: !Int
  , offsetPerPage :: !Int
  , offsetMaxPerPage :: !Int
  }
  deriving stock (Eq, Show)

defaultOffsetParams :: OffsetParams
defaultOffsetParams =
  OffsetParams
    { offsetPage = 1
    , offsetPerPage = 20
    , offsetMaxPerPage = 100
    }

data OffsetPage a = OffsetPage
  { items :: ![a]
  , currentPage :: !Int
  , perPage :: !Int
  , totalCount :: !Int64
  , totalPages :: !Int
  , hasNextPage :: !Bool
  , hasPrevPage :: !Bool
  }
  deriving stock (Eq, Show, Functor)

paginateOffset ::
  forall r.
  PersistEntity r =>
  OffsetParams ->
  (SqlExpr (Entity r) -> SqlQuery ()) ->
  (SqlExpr (Entity r) -> [SqlExpr OrderBy]) ->
  TxM (OffsetPage (Entity r))
paginateOffset params extraFilter orderFn = do
  let safeMax = max 1 params.offsetMaxPerPage
      safePerPage = max 1 (min safeMax params.offsetPerPage)
      safePage = max 1 params.offsetPage
      rawOffset :: Integer
      rawOffset = toInteger (safePage - 1) * toInteger safePerPage
      offsetVal :: Int64
      offsetVal = fromIntegral (min (toInteger (maxBound :: Int64)) (max 0 rawOffset))
  mCount <- runSql . selectOne $ do
    row <- from $ table @r
    extraFilter row
    pure (countRows :: SqlExpr (Value Int64))
  let total = maybe 0 unValue mCount
      pages :: Int
      pages =
        if total <= 0
          then 0
          else
            let rawPages :: Integer
                rawPages = (toInteger total + toInteger safePerPage - 1) `div` toInteger safePerPage
             in fromIntegral (min (toInteger (maxBound :: Int)) rawPages)
  pageItems <- runSqlStrictList . select $ do
    row <- from $ table @r
    extraFilter row
    orderBy (orderFn row)
    limit (fromIntegral safePerPage)
    offset offsetVal
    pure row
  pure
    OffsetPage
      { items = pageItems
      , currentPage = safePage
      , perPage = safePerPage
      , totalCount = total
      , totalPages = pages
      , hasNextPage = safePage < pages
      , hasPrevPage = safePage > 1
      }

-- * Composable Esqueleto query scopes

newtype QueryScope r = QueryScope {runQueryScope :: SqlExpr (Entity r) -> SqlExpr (Value Bool)}

instance Semigroup (QueryScope r) where
  (<>) = andScope

instance Monoid (QueryScope r) where
  mempty = matchAll

matchAll :: QueryScope r
matchAll = QueryScope (\_ -> val True)

andScope :: QueryScope r -> QueryScope r -> QueryScope r
andScope s1 s2 = QueryScope (\row -> s1.runQueryScope row &&. s2.runQueryScope row)

orScope :: QueryScope r -> QueryScope r -> QueryScope r
orScope s1 s2 = QueryScope (\row -> s1.runQueryScope row ||. s2.runQueryScope row)

notScope :: QueryScope r -> QueryScope r
notScope s = QueryScope (\row -> not_ (s.runQueryScope row))

optionalScope :: Maybe a -> (a -> QueryScope r) -> QueryScope r
optionalScope mVal mkScope = maybe matchAll mkScope mVal

whereScopes :: [QueryScope r] -> SqlExpr (Entity r) -> SqlQuery ()
whereScopes scopes row = mapM_ (\s -> where_ (s.runQueryScope row)) scopes

-- * Explicit batch relationship loaders

batchLoadEntitiesByKey ::
  forall t.
  PersistEntity t =>
  EntityField t (Key t) ->
  [Key t] ->
  TxM (Map (Key t) (Entity t))
batchLoadEntitiesByKey keyField keys =
  case Set.toList (Set.fromList keys) of
    [] -> pure Map.empty
    uniqueKeys -> do
      rows <- runSqlStrictList . select $ do
        row <- from $ table @t
        where_ (row ^. keyField `in_` valList uniqueKeys)
        pure row
      pure (Map.fromList [(entityKey ent, ent) | ent <- rows])

batchLoadByKey ::
  PersistEntity t =>
  EntityField t (Key t) ->
  [Key t] ->
  TxM (Map (Key t) t)
batchLoadByKey keyField keys =
  Map.map entityVal <$> batchLoadEntitiesByKey keyField keys

batchLoadHasMany ::
  forall c k.
  (PersistEntity c, PersistField k, Ord k) =>
  EntityField c k ->
  (c -> k) ->
  [k] ->
  TxM (Map k [Entity c])
batchLoadHasMany fkField extractFk keys =
  case Set.toList (Set.fromList keys) of
    [] -> pure Map.empty
    uniqueKeys -> do
      rows <- runSqlStrictList . select $ do
        row <- from $ table @c
        where_ (row ^. fkField `in_` valList uniqueKeys)
        pure row
      pure $
        Map.map reverse $
          foldl'
            (\acc ent -> Map.insertWith (<>) (extractFk (entityVal ent)) [ent] acc)
            Map.empty
            rows

-- * Patch updates and optimistic concurrency helpers

-- | Pure value transition for in-memory domain updates and property tests.
applyPatchValue :: Patch a -> Maybe a -> Maybe a
applyPatchValue Keep current = current
applyPatchValue Clear _ = Nothing
applyPatchValue (Set v) _ = Just v

{- | Translates a validated Patch a into a Persistent Update list:
  * Keep  -> [] (leaves database column untouched in SQL SET)
  * Clear -> [field =. Nothing]
  * Set v -> [field =. Just v]
-}
applyPatchUpdate ::
  PersistField (Maybe a) =>
  EntityField rec (Maybe a) ->
  Patch a ->
  [Update rec]
applyPatchUpdate _ Keep = []
applyPatchUpdate fld Clear = [fld =. Nothing]
applyPatchUpdate fld (Set v) = [fld =. Just v]

-- | Outcome of an atomic optimistic-concurrency UPDATE (... WHERE id = ? AND version = ?).
data OptimisticUpdateResult a
  = OptimisticUpdated !a
  | OptimisticStaleVersion !Int64
  | OptimisticNotFound
  deriving stock (Eq, Show, Functor)
