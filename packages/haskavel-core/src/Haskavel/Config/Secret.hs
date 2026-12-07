{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

module Haskavel.Config.Secret (
  Secret,
  mkSecret,
  exposeSecret,
  mapSecret,
  eqSecretBytes,
  eqSecretText,
  generateRandomHexSecret,
  DbDialect (..),
  DatabaseUrl,
  mkDatabaseUrl,
  mkSqliteDatabaseUrl,
  exposeDatabaseUrl,
  detectDatabaseDialect,
  sqliteFilePathFromUrl,
  isMemorySqliteTarget,
  redactDatabaseUrl,
) where

import Crypto.Random (getRandomBytes)
import Data.Aeson (ToJSON (..))
import Data.ByteArray (constEq)
import Data.ByteArray.Encoding (Base (Base16), convertToBase)
import Data.ByteString (ByteString)
import Data.Char (isSpace)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import GHC.TypeLits (ErrorMessage (..), TypeError)
import Haskavel.Contract (HasContract (..))

newtype Secret a = Secret {unSecret :: a}

instance Show (Secret a) where
  showsPrec _ _ = showString "<REDACTED>"

instance
  TypeError
    ( 'Text "Secret values cannot be serialized via ToJSON."
        ':$$: 'Text "Omit secret fields from DTOs, Inertia props, and JSON log entries."
    ) =>
  ToJSON (Secret a)
  where
  toJSON = error "unreachable: ToJSON (Secret a) is rejected at compile time"

instance
  {-# OVERLAPPING #-}
  TypeError
    ( 'Text
        "Secret values cannot be used in a Haskavel contract (`HasContract (Secret a)` is forbidden)."
        ':$$: 'Text "Remove `Secret` fields from DTOs, API responses, and Inertia page props."
    ) =>
  HasContract (Secret a)
  where
  contract = error "unreachable: HasContract (Secret a) is rejected at compile time"

mkSecret :: a -> Secret a
mkSecret = Secret

exposeSecret :: Secret a -> a
exposeSecret s = s.unSecret

mapSecret :: (a -> b) -> Secret a -> Secret b
mapSecret f s = Secret (f s.unSecret)

eqSecretBytes :: Secret ByteString -> Secret ByteString -> Bool
eqSecretBytes a b = constEq a.unSecret b.unSecret

eqSecretText :: Secret Text -> Secret Text -> Bool
eqSecretText a b = constEq (TE.encodeUtf8 a.unSecret) (TE.encodeUtf8 b.unSecret)

-- | Generates a cryptographically secure lowercase hexadecimal secret of @2 * byteCount@ chars.
generateRandomHexSecret :: Int -> IO Text
generateRandomHexSecret byteCount = do
  raw <- getRandomBytes (max 1 byteCount) :: IO ByteString
  pure (TE.decodeUtf8Lenient (convertToBase Base16 raw))

data DbDialect
  = DbPostgres
  | DbSqlite
  deriving stock (Eq, Ord, Show)

-- | Database connection string wrapper that masks password credentials in Show and logs.
newtype DatabaseUrl = DatabaseUrl {unDatabaseUrl :: Secret ByteString}

instance Show DatabaseUrl where
  showsPrec d url =
    showParen
      (d > 10)
      (showString "DatabaseUrl " . shows (redactDatabaseUrl (exposeDatabaseUrl url)))

instance
  TypeError
    ( 'Text "DatabaseUrl values cannot be serialized via ToJSON."
        ':$$: 'Text "Use redactDatabaseUrl if you need a safe diagnostic string."
    ) =>
  ToJSON DatabaseUrl
  where
  toJSON = error "unreachable: ToJSON DatabaseUrl is rejected at compile time"

instance
  {-# OVERLAPPING #-}
  TypeError
    ( 'Text
        "DatabaseUrl values cannot be used in a Haskavel contract (`HasContract DatabaseUrl` is forbidden)."
        ':$$: 'Text "Do not expose database connection strings in DTOs or Inertia props."
    ) =>
  HasContract DatabaseUrl
  where
  contract = error "unreachable: HasContract DatabaseUrl is rejected at compile time"

mkDatabaseUrl :: ByteString -> DatabaseUrl
mkDatabaseUrl = DatabaseUrl . mkSecret

mkSqliteDatabaseUrl :: Text -> DatabaseUrl
mkSqliteDatabaseUrl rawPath =
  let trimmed = T.strip rawPath
      uri
        | "sqlite:" `T.isPrefixOf` T.toLower trimmed = trimmed
        | trimmed == ":memory:" = "sqlite::memory:"
        | "/" `T.isPrefixOf` trimmed = "sqlite://" <> trimmed
        | otherwise = "sqlite:" <> trimmed
   in mkDatabaseUrl (TE.encodeUtf8 uri)

exposeDatabaseUrl :: DatabaseUrl -> ByteString
exposeDatabaseUrl url = exposeSecret url.unDatabaseUrl

detectDatabaseDialect :: DatabaseUrl -> DbDialect
detectDatabaseDialect url =
  let raw = T.toLower (T.strip (TE.decodeUtf8Lenient (exposeDatabaseUrl url)))
   in if "sqlite:" `T.isPrefixOf` raw then DbSqlite else DbPostgres

sqliteFilePathFromUrl :: DatabaseUrl -> Maybe Text
sqliteFilePathFromUrl url =
  let raw = T.strip (TE.decodeUtf8Lenient (exposeDatabaseUrl url))
      lower = T.toLower raw
   in if not ("sqlite:" `T.isPrefixOf` lower)
        then Nothing
        else
          let afterScheme = T.drop 7 raw
           in case T.stripPrefix "///" afterScheme of
                Just absPath -> Just ("/" <> absPath)
                Nothing ->
                  case T.stripPrefix "//" afterScheme of
                    Just rest -> Just rest
                    Nothing -> Just afterScheme

isMemorySqliteTarget :: Text -> Bool
isMemorySqliteTarget path =
  let lower = T.toLower (T.strip path)
      (basePart, queryPart) = T.breakOn "?" lower
      normalizedBase = fromMaybe basePart (T.stripPrefix "file:" basePart)
      queryParams =
        case T.stripPrefix "?" queryPart of
          Nothing -> []
          Just q -> T.splitOn "&" q
      hasModeMemory = any (\p -> T.strip p == "mode=memory") queryParams
   in normalizedBase == ":memory:" || hasModeMemory

{- | Masks credentials in URI-style connection strings:
  postgresql://user:pass@host:5432/db?sslmode=require
becomes:
  @postgresql:\/\/user:\<REDACTED\>\@host:5432\/db?sslmode=require@
Also masks key=value libpq "password=..." tokens if present, while preserving
sqlite: file paths intact (still redacting any password= query parameters).
-}
redactDatabaseUrl :: ByteString -> Text
redactDatabaseUrl rawBytes =
  let raw = TE.decodeUtf8Lenient rawBytes
      lower = T.toLower (T.strip raw)
   in if "sqlite:" `T.isPrefixOf` lower
        then maskSqliteQuery raw
        else case T.breakOn "://" raw of
          (scheme, rest)
            | not (T.null rest) ->
                let afterScheme = T.drop 3 rest
                    (authority, pathAndQuery) = T.break (\c -> c == '/' || c == '?') afterScheme
                 in scheme <> "://" <> maskAuthority authority <> maskQueryParams pathAndQuery
          _ -> maskLibpqTokens raw
  where
    sensitiveKeys :: [Text]
    sensitiveKeys = ["password", "passfile", "sslpassword"]

    isSensitiveKey :: Text -> Bool
    isSensitiveKey k = T.toLower (T.strip k) `elem` sensitiveKeys

    maskSqliteQuery txt =
      case T.breakOn "?" txt of
        (pathPart, "") -> pathPart
        (pathPart, queryPart) -> pathPart <> maskQueryParams queryPart

    maskAuthority auth =
      case T.breakOnEnd "@" auth of
        ("", hostPart) -> hostPart
        (userInfoWithAt, hostPart) ->
          let userInfo = T.dropEnd 1 userInfoWithAt
           in case T.breakOn ":" userInfo of
                (userPart, colonPass)
                  | not (T.null colonPass) -> userPart <> ":<REDACTED>@" <> hostPart
                  | otherwise -> userPart <> "@" <> hostPart

    maskQueryParams pq =
      case T.breakOn "?" pq of
        (_, "") -> pq
        (pathPart, qPart) ->
          let params = T.splitOn "&" (T.drop 1 qPart)
              hasSensitive =
                any
                  ( \param ->
                      let (k, eqAndVal) = T.breakOn "=" param
                       in not (T.null eqAndVal) && isSensitiveKey k
                  )
                  params
           in if hasSensitive
                then pathPart <> "<REDACTED_QUERY>"
                else pq

    maskLibpqTokens :: Text -> Text
    maskLibpqTokens = T.unwords . scanPairs . T.dropWhile isSpace
      where
        scanPairs :: Text -> [Text]
        scanPairs t
          | T.null t = []
          | otherwise =
              let (key, rest1) = T.break (\c -> isSpace c || c == '=') t
                  restAfterKey = T.dropWhile isSpace rest1
               in case T.uncons restAfterKey of
                    Just ('=', afterEq) ->
                      let valStart = T.dropWhile isSpace afterEq
                          (valTok, remaining) = consumeLibpqValue valStart
                          rendered =
                            if isSensitiveKey key
                              then key <> "=<REDACTED>"
                              else key <> "=" <> valTok
                       in rendered : scanPairs (T.dropWhile isSpace remaining)
                    _ ->
                      key : scanPairs restAfterKey

        consumeLibpqValue :: Text -> (Text, Text)
        consumeLibpqValue s =
          case T.uncons s of
            Just ('\'', afterQuote) ->
              let (quotedBody, rest) = consumeSingleQuoted afterQuote ""
               in ("'" <> quotedBody, rest)
            _ -> T.break isSpace s

        consumeSingleQuoted :: Text -> Text -> (Text, Text)
        consumeSingleQuoted s acc =
          case T.uncons s of
            Nothing -> (acc, "")
            Just ('\\', rest) ->
              case T.uncons rest of
                Nothing -> (acc <> "\\", "")
                Just (escaped, rest') ->
                  consumeSingleQuoted rest' (acc <> "\\" <> T.singleton escaped)
            Just ('\'', rest) -> (acc <> "'", rest)
            Just (c, rest) -> consumeSingleQuoted rest (acc <> T.singleton c)
