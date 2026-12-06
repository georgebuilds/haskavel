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
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import GHC.TypeLits (ErrorMessage (..), TypeError)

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
   in lower == ":memory:" || "mode=memory" `T.isInfixOf` lower

{- | Masks credentials in URI-style connection strings:
  postgresql://user:pass@host:5432/db?sslmode=require
becomes:
  postgresql://user:<REDACTED>@host:5432/db?sslmode=require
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
                    (authority, pathAndQuery) = T.breakOn "/" afterScheme
                 in scheme <> "://" <> maskAuthority authority <> maskQueryParams pathAndQuery
          _ -> maskLibpqTokens raw
  where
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
      if "password=" `T.isInfixOf` T.toLower pq
        then "<REDACTED_QUERY>"
        else pq

    maskLibpqTokens txt =
      T.unwords
        [ if "password=" `T.isPrefixOf` T.toLower tok
            then "password=<REDACTED>"
            else tok
        | tok <- T.words txt
        ]
