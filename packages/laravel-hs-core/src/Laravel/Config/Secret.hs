{-# LANGUAGE UndecidableInstances #-}

module Laravel.Config.Secret (
  Secret,
  mkSecret,
  exposeSecret,
  mapSecret,
  eqSecretBytes,
  eqSecretText,
  DatabaseUrl,
  mkDatabaseUrl,
  exposeDatabaseUrl,
  redactDatabaseUrl,
) where

import Data.Aeson (ToJSON (..))
import Data.ByteArray (constEq)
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

-- | PostgreSQL connection string wrapper that masks password credentials in Show and logs.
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

exposeDatabaseUrl :: DatabaseUrl -> ByteString
exposeDatabaseUrl url = exposeSecret url.unDatabaseUrl

{- | Masks credentials in URI-style connection strings:
  postgresql://user:pass@host:5432/db?sslmode=require
becomes:
  postgresql://user:<REDACTED>@host:5432/db?sslmode=require
Also masks key=value libpq "password=..." tokens if present.
-}
redactDatabaseUrl :: ByteString -> Text
redactDatabaseUrl rawBytes =
  let raw = TE.decodeUtf8Lenient rawBytes
   in case T.breakOn "://" raw of
        (scheme, rest)
          | not (T.null rest) ->
              let afterScheme = T.drop 3 rest
                  (authority, pathAndQuery) = T.breakOn "/" afterScheme
               in scheme <> "://" <> maskAuthority authority <> maskQueryParams pathAndQuery
        _ -> maskLibpqTokens raw
  where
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
