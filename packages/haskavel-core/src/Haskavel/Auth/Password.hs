{-# LANGUAGE UndecidableInstances #-}

module Haskavel.Auth.Password (
  PasswordHash,
  emptyPasswordHash,
  mkLegacyPasswordHash,
  Argon2Params (..),
  productionArgon2Params,
  testArgon2Params,
  validateProductionArgon2Params,
  PasswordError (..),
  LegacyPasswordVerifier (..),
  PasswordHasher (..),
  newPasswordHasher,
  newPasswordHasherWithLegacy,
  hashPasswordWithParams,
  verifyPasswordPure,
  needsRehash,
  encodePhc,
  parsePhc,
) where

import Crypto.Error (CryptoFailable (..))
import Crypto.KDF.Argon2 qualified as Argon2
import Crypto.Random (getRandomBytes)
import Data.Aeson (ToJSON (..))
import Data.ByteArray (constEq)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base64 qualified as B64
import Data.ByteString.Char8 qualified as BS8
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Word (Word32)
import Database.Persist (PersistField (..), PersistValue (..), SqlType (..))
import Database.Persist.Sql (PersistFieldSql (..))
import GHC.TypeLits (ErrorMessage (..), TypeError)
import Haskavel.Contract (HasContract (..))
import Haskavel.Core.Lifecycle (newBoundedRunner, withBoundedPermit)
import Text.Read (readMaybe)

newtype PasswordHash = PasswordHash Text

instance Eq PasswordHash where
  PasswordHash a == PasswordHash b =
    constEq (TE.encodeUtf8 a) (TE.encodeUtf8 b)

instance Show PasswordHash where
  showsPrec _ _ = showString "<REDACTED:PasswordHash>"

instance
  TypeError
    ( 'Text "PasswordHash values cannot be serialized via ToJSON."
        ':$$: 'Text "Project AccountRecord into a public DTO that omits passwordHash."
    ) =>
  ToJSON PasswordHash
  where
  toJSON = error "unreachable: ToJSON PasswordHash is rejected at compile time"

instance
  {-# OVERLAPPING #-}
  TypeError
    ( 'Text
        "PasswordHash values cannot be used in a Haskavel contract (`HasContract PasswordHash` is forbidden)."
        ':$$: 'Text
                "Cannot use `PasswordHash` as a Haskavel contract: project accounts into a public user DTO that omits password hashes."
    ) =>
  HasContract PasswordHash
  where
  contract = error "unreachable: HasContract PasswordHash is rejected at compile time"

instance PersistField PasswordHash where
  toPersistValue (PasswordHash txt) = PersistText txt
  fromPersistValue (PersistText txt) = Right (PasswordHash txt)
  fromPersistValue other =
    Left ("Expected PersistText for PasswordHash, got " <> T.pack (show other))

instance PersistFieldSql PasswordHash where
  sqlType _ = SqlString

-- | Sentinel matching SQL DEFAULT '' on pre-2.1 rows; always fails verification.
emptyPasswordHash :: PasswordHash
emptyPasswordHash = PasswordHash ""

{- | Wrap a non-empty legacy password hash string (for example a migrated bcrypt
or PBKDF2 hash) as a 'PasswordHash' without exposing the raw constructor.
Rejects empty strings and Argon2id PHC strings.
-}
mkLegacyPasswordHash :: Text -> Either PasswordError PasswordHash
mkLegacyPasswordHash raw
  | T.null raw = Left (PasswordArgon2Failure "Legacy password hash cannot be empty")
  | "$argon2id$" `T.isPrefixOf` raw =
      Left
        ( PasswordArgon2Failure
            "Use Argon2id hashing rather than mkLegacyPasswordHash for $argon2id$ hashes"
        )
  | otherwise = Right (PasswordHash raw)

data Argon2Params = Argon2Params
  { memoryKiB :: !Word32
  , iterations :: !Word32
  , parallelism :: !Word32
  , hashLengthBytes :: !Int
  , saltLengthBytes :: !Int
  }
  deriving stock (Eq, Show)

{- | OWASP Argon2id baseline (19 MiB, t=2, p=1, 16-byte salt, 32-byte tag).
Keeps p=1 to bound crypton ccall unsafe duration while meeting RFC 9106 memory hardness.
-}
productionArgon2Params :: Argon2Params
productionArgon2Params =
  Argon2Params
    { memoryKiB = 19456
    , iterations = 2
    , parallelism = 1
    , hashLengthBytes = 32
    , saltLengthBytes = 16
    }

-- | Fast preset permitted only when APP_ENV is Test or Development.
testArgon2Params :: Argon2Params
testArgon2Params =
  Argon2Params
    { memoryKiB = 1024
    , iterations = 1
    , parallelism = 1
    , hashLengthBytes = 32
    , saltLengthBytes = 16
    }

validateProductionArgon2Params :: Argon2Params -> Either Text ()
validateProductionArgon2Params p
  | p.memoryKiB < 19456 = Left "AUTH_ARGON2_MEMORY_KIB must be at least 19456 KiB in Production"
  | p.iterations < 2 = Left "AUTH_ARGON2_ITERATIONS must be at least 2 in Production"
  | p.parallelism < 1 = Left "AUTH_ARGON2_PARALLELISM must be at least 1"
  | p.hashLengthBytes < 32 = Left "Argon2 hash length must be at least 32 bytes"
  | p.saltLengthBytes < 16 = Left "Argon2 salt length must be at least 16 bytes"
  | otherwise = Right ()

data PasswordError
  = PasswordArgon2Failure !Text
  deriving stock (Eq, Show)

{- | Optional verifier hook for non-Argon2id legacy password hashes (for example
bcrypt, scrypt, or PBKDF2 digests migrated from another system).

Invoked inside the 'PasswordHasher' 'BoundedRunner' only when a stored
'PasswordHash' is non-empty and does not parse as an Argon2id v19 PHC string.
Valid Argon2id PHC hashes always verify via Argon2id and never invoke this hook.
-}
newtype LegacyPasswordVerifier = LegacyPasswordVerifier
  { verifyLegacyPassword :: Text -> Text -> IO Bool
  }

{- | Runtime capability guarding concurrent Argon2id calls via BoundedRunner
and holding a pre-computed dummy hash for constant-time unknown-email defense.
-}
data PasswordHasher = PasswordHasher
  { hasherParams :: !Argon2Params
  , hashPassword :: Text -> IO (Either PasswordError PasswordHash)
  , verifyPassword :: Text -> PasswordHash -> IO Bool
  , verifyPasswordOrDummy :: Text -> Maybe PasswordHash -> IO Bool
  , checkNeedsRehash :: PasswordHash -> Bool
  }

newPasswordHasher :: Int -> Argon2Params -> IO PasswordHasher
newPasswordHasher maxConcurrency params =
  newPasswordHasherWithLegacy maxConcurrency params Nothing

{- | Build a 'PasswordHasher' with an optional 'LegacyPasswordVerifier' hook.
All Argon2id and legacy verifications run inside the shared 'BoundedRunner'.

In 'verifyPasswordOrDummy', unknown accounts, empty hashes, and failed legacy
verifications always execute the pre-computed dummy Argon2id check so response
timing remains equalized across failed login paths. When a legacy hash verifies
successfully, 'checkNeedsRehash' returns 'True' so login handlers rehash the
password transparently with Argon2id.
-}
newPasswordHasherWithLegacy ::
  Int ->
  Argon2Params ->
  Maybe LegacyPasswordVerifier ->
  IO PasswordHasher
newPasswordHasherWithLegacy maxConcurrency params mLegacy = do
  runner <- newBoundedRunner (max 1 maxConcurrency)
  dummyRes <- hashPasswordWithParams params "haskavel-dummy-verification-password"
  dummyHash <- case dummyRes of
    Right h -> pure h
    Left err -> ioError (userError ("Failed to initialize dummy Argon2id hash: " <> show err))
  pure
    PasswordHasher
      { hasherParams = params
      , hashPassword = \plain ->
          withBoundedPermit runner (hashPasswordWithParams params plain)
      , verifyPassword = \plain stored@(PasswordHash rawStored) ->
          withBoundedPermit runner $
            case parsePhc stored of
              Just _ -> pure $! verifyPasswordPure plain stored
              Nothing ->
                if T.null rawStored
                  then pure False
                  else case mLegacy of
                    Nothing -> pure False
                    Just legacy -> legacy.verifyLegacyPassword plain rawStored
      , verifyPasswordOrDummy = \plain mStored ->
          withBoundedPermit runner $
            case mStored of
              Nothing ->
                let !_ = verifyPasswordPure plain dummyHash
                 in pure False
              Just stored@(PasswordHash rawStored) ->
                case parsePhc stored of
                  Just _ -> pure $! verifyPasswordPure plain stored
                  Nothing ->
                    if T.null rawStored
                      then
                        let !_ = verifyPasswordPure plain dummyHash
                         in pure False
                      else case mLegacy of
                        Nothing ->
                          let !_ = verifyPasswordPure plain dummyHash
                           in pure False
                        Just legacy -> do
                          matched <- legacy.verifyLegacyPassword plain rawStored
                          if matched
                            then pure True
                            else
                              let !_ = verifyPasswordPure plain dummyHash
                               in pure False
      , checkNeedsRehash = needsRehash params
      }

encodeB64NoPad :: ByteString -> Text
encodeB64NoPad = TE.decodeUtf8Lenient . BS8.dropWhileEnd (== '=') . B64.encode

decodeB64NoPad :: Text -> Maybe ByteString
decodeB64NoPad rawTxt =
  let rawBytes = TE.encodeUtf8 rawTxt
      len = BS.length rawBytes
   in if BS.null rawBytes || BS8.elem '=' rawBytes || len `mod` 4 == 1
        then Nothing
        else
          let padLen = (4 - (len `mod` 4)) `mod` 4
              padded = rawBytes <> BS8.replicate padLen '='
           in case B64.decode padded of
                Left _ -> Nothing
                Right decoded
                  | encodeB64NoPad decoded == rawTxt -> Just decoded
                  | otherwise -> Nothing

argon2OptionsFromParams :: Argon2Params -> Argon2.Options
argon2OptionsFromParams p =
  Argon2.Options
    { Argon2.iterations = p.iterations
    , Argon2.memory = p.memoryKiB
    , Argon2.parallelism = p.parallelism
    , Argon2.variant = Argon2.Argon2id
    , Argon2.version = Argon2.Version13
    }

-- | PHC format: @$argon2id$v=19$m=\<mem\>,t=\<iter\>,p=\<par\>$\<b64-nopad-salt\>$\<b64-nopad-tag\>@
encodePhc :: Argon2Params -> ByteString -> ByteString -> PasswordHash
encodePhc p salt digest =
  PasswordHash $
    "$argon2id$v=19$m="
      <> T.pack (show p.memoryKiB)
      <> ",t="
      <> T.pack (show p.iterations)
      <> ",p="
      <> T.pack (show p.parallelism)
      <> "$"
      <> encodeB64NoPad salt
      <> "$"
      <> encodeB64NoPad digest

parsePhc :: PasswordHash -> Maybe (Argon2Params, ByteString, ByteString)
parsePhc (PasswordHash raw) =
  case T.splitOn "$" raw of
    ["", "argon2id", "v=19", paramsSeg, saltSeg, digestSeg] -> do
      (mem, iter, par) <- parseParamsSegment paramsSeg
      salt <- decodeB64NoPad saltSeg
      digest <- decodeB64NoPad digestSeg
      if mem == 0 || iter == 0 || par == 0 || BS.length salt < 8 || BS.length digest < 16
        then Nothing
        else
          Just
            ( Argon2Params
                { memoryKiB = mem
                , iterations = iter
                , parallelism = par
                , hashLengthBytes = BS.length digest
                , saltLengthBytes = BS.length salt
                }
            , salt
            , digest
            )
    _ -> Nothing
  where
    parseParamsSegment seg =
      case T.splitOn "," seg of
        [mPart, tPart, pPart] -> do
          mTxt <- T.stripPrefix "m=" mPart
          tTxt <- T.stripPrefix "t=" tPart
          pTxt <- T.stripPrefix "p=" pPart
          mem <- readMaybe @Word32 (T.unpack mTxt)
          iter <- readMaybe @Word32 (T.unpack tTxt)
          par <- readMaybe @Word32 (T.unpack pTxt)
          pure (mem, iter, par)
        _ -> Nothing

hashPasswordWithParams :: Argon2Params -> Text -> IO (Either PasswordError PasswordHash)
hashPasswordWithParams params plain = do
  if params.saltLengthBytes < 8 || params.hashLengthBytes < 16
    then pure (Left (PasswordArgon2Failure "Invalid Argon2 salt or hash length"))
    else do
      salt <- getRandomBytes params.saltLengthBytes :: IO ByteString
      let opts = argon2OptionsFromParams params
          plainBytes = TE.encodeUtf8 plain
      case Argon2.hash opts plainBytes salt params.hashLengthBytes :: CryptoFailable ByteString of
        CryptoPassed digest -> pure (Right (encodePhc params salt digest))
        CryptoFailed err -> pure (Left (PasswordArgon2Failure (T.pack (show err))))

verifyPasswordPure :: Text -> PasswordHash -> Bool
verifyPasswordPure plain stored =
  case parsePhc stored of
    Nothing -> False
    Just (params, salt, expectedDigest) ->
      let opts = argon2OptionsFromParams params
          plainBytes = TE.encodeUtf8 plain
       in case Argon2.hash opts plainBytes salt (BS.length expectedDigest) :: CryptoFailable ByteString of
            CryptoPassed actualDigest ->
              BS.length actualDigest == BS.length expectedDigest
                && constEq expectedDigest actualDigest
            CryptoFailed _ -> False

needsRehash :: Argon2Params -> PasswordHash -> Bool
needsRehash target stored =
  case parsePhc stored of
    Nothing -> True
    Just (storedParams, _, _) -> storedParams /= target
