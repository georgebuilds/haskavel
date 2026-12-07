{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

{- |
Module      : Haskavel.Crypto.FieldAead
Description : Purpose-scoped AES-256-GCM field encryption with HKDF key derivation and keyring rotation.
License     : MIT

Provides authenticated column and field encryption built on frozen @crypton@
primitives:

* RFC 5869 HKDF-SHA256 derives an isolated 256-bit AES key per @(keyId, purpose)@
  pair so ciphertexts encrypted for one purpose (for example @\"totp.secret\"@)
  cannot be decrypted under another purpose (for example @\"oauth.pkce.code_verifier\"@).
* AES-256-GCM uses a fresh 12-byte OS CSPRNG nonce and 16-byte authentication tag,
  binding the envelope version, key identifier, purpose, and caller-supplied
  associated authenticated data ('FieldAeadAad').
* 'FieldAeadKeyring' supports zero-downtime key rotation with one active key and
  zero or more previous keys for decryption, paired with 'needsReencrypt' and
  'reencryptFieldIfNeeded'.
* 'EncryptedField' provides 'PersistField' and 'PersistFieldSql' instances while
  forbidding 'ToJSON' and 'HasContract' at compile time via 'TypeError', matching
  'Haskavel.Config.Secret.Secret' and 'Haskavel.Auth.Password.PasswordHash'.
-}
module Haskavel.Crypto.FieldAead (
  -- * Identifiers, purposes, and AAD
  FieldAeadKeyId,
  mkFieldAeadKeyId,
  unFieldAeadKeyId,
  FieldAeadPurpose,
  mkFieldAeadPurpose,
  unFieldAeadPurpose,
  FieldAeadAad (..),
  noFieldAad,
  fieldAadFromText,

  -- * Keyring and rotation
  FieldAeadKeyEntry (..),
  FieldAeadKeyring,
  minimumMasterKeyBytes,
  mkFieldAeadKeyring,
  singleKeyFieldAeadKeyring,
  activeFieldAeadKeyId,
  keyringKeyIds,

  -- * Encrypted field wrapper
  EncryptedField,
  encryptedFieldEnvelope,
  parseEncryptedField,
  encryptedFieldKeyId,

  -- * Errors
  FieldAeadError (..),
  renderFieldAeadError,

  -- * Encryption, decryption, and re-encryption
  encryptFieldBytes,
  encryptFieldText,
  decryptFieldBytes,
  decryptFieldText,
  needsReencrypt,
  reencryptField,
  reencryptFieldIfNeeded,
) where

import Crypto.Cipher.AES (AES256)
import Crypto.Cipher.Types (
  AEADMode (AEAD_GCM),
  AuthTag (..),
  aeadInit,
  aeadSimpleDecrypt,
  aeadSimpleEncrypt,
  cipherInit,
 )
import Crypto.Error (CryptoFailable (..))
import Crypto.Hash (SHA256 (..))
import Crypto.KDF.HKDF qualified as HKDF
import Crypto.Random (getRandomBytes)
import Data.Aeson (ToJSON (..))
import Data.Bifunctor (first)
import Data.Bits (shiftR, (.&.))
import Data.ByteArray (constEq, convert)
import Data.ByteArray.Encoding (Base (Base64URLUnpadded), convertFromBase, convertToBase)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Char (isAsciiLower, isAsciiUpper, isDigit, isPrint)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Word (Word32, Word8)
import Database.Persist (PersistField (..), PersistValue (..), SqlType (..))
import Database.Persist.Sql (PersistFieldSql (..))
import GHC.TypeLits (ErrorMessage (..), TypeError)
import Haskavel.Config.Secret (Secret, exposeSecret)
import Haskavel.Contract (HasContract (..))

-- | Minimum master key length in bytes (256 bits) enforced by keyring constructors.
minimumMasterKeyBytes :: Int
minimumMasterKeyBytes = 32

aeadNonceBytes :: Int
aeadNonceBytes = 12

aeadTagBytes :: Int
aeadTagBytes = 16

envelopeVersion :: Text
envelopeVersion = "v1"

hkdfSalt :: ByteString
hkdfSalt = "haskavel.field-aead.v1"

-- | Validated key identifier embedded in ciphertext envelopes for keyring lookup.
newtype FieldAeadKeyId = FieldAeadKeyId {unKeyId :: Text}
  deriving stock (Eq, Ord, Show)

-- | Extract the underlying key identifier text.
unFieldAeadKeyId :: FieldAeadKeyId -> Text
unFieldAeadKeyId kid = kid.unKeyId

{- | Smart constructor for 'FieldAeadKeyId'.
Permits 1 to 64 ASCII alphanumeric characters, @-@, and @_@ so key identifiers
never collide with the dot-delimited envelope framing.
-}
mkFieldAeadKeyId :: Text -> Either FieldAeadError FieldAeadKeyId
mkFieldAeadKeyId raw
  | T.null raw = Left (FieldAeadInvalidKeyId "Key identifier cannot be empty")
  | T.length raw > 64 = Left (FieldAeadInvalidKeyId "Key identifier exceeds 64 characters")
  | not (T.all isAllowedKeyIdChar raw) =
      Left
        ( FieldAeadInvalidKeyId
            "Key identifier must contain only ASCII letters, digits, '-' or '_'"
        )
  | otherwise = Right (FieldAeadKeyId raw)
  where
    isAllowedKeyIdChar c =
      isAsciiLower c || isAsciiUpper c || isDigit c || c == '-' || c == '_'

{- | Validated domain-separation purpose string bound into both HKDF key
derivation and AES-GCM associated authenticated data.
-}
newtype FieldAeadPurpose = FieldAeadPurpose {unPurpose :: Text}
  deriving stock (Eq, Ord, Show)

-- | Extract the underlying purpose text.
unFieldAeadPurpose :: FieldAeadPurpose -> Text
unFieldAeadPurpose purpose = purpose.unPurpose

{- | Smart constructor for 'FieldAeadPurpose'.
Permits 1 to 128 printable ASCII characters without whitespace or control
characters (for example @\"totp.secret\"@ or @\"oauth.pkce.code_verifier\"@).
-}
mkFieldAeadPurpose :: Text -> Either FieldAeadError FieldAeadPurpose
mkFieldAeadPurpose raw
  | T.null raw = Left (FieldAeadInvalidPurpose "Purpose cannot be empty")
  | T.length raw > 128 = Left (FieldAeadInvalidPurpose "Purpose exceeds 128 characters")
  | not (T.all isAllowedPurposeChar raw) =
      Left
        ( FieldAeadInvalidPurpose
            "Purpose must contain only printable non-whitespace ASCII characters"
        )
  | otherwise = Right (FieldAeadPurpose raw)
  where
    isAllowedPurposeChar c =
      c > ' ' && c <= '~' && isPrint c

{- | Caller-supplied associated authenticated data (for example a table, column,
and row identifier) authenticated alongside the envelope metadata without being
encrypted into the ciphertext.
-}
newtype FieldAeadAad = FieldAeadAad {unFieldAeadAad :: ByteString}
  deriving stock (Eq, Ord, Show)

-- | Empty caller AAD (envelope version, key ID, and purpose are still authenticated).
noFieldAad :: FieldAeadAad
noFieldAad = FieldAeadAad BS.empty

-- | Construct caller AAD from UTF-8 text.
fieldAadFromText :: Text -> FieldAeadAad
fieldAadFromText = FieldAeadAad . TE.encodeUtf8

-- | Named master key entry stored in a 'FieldAeadKeyring'.
data FieldAeadKeyEntry = FieldAeadKeyEntry
  { keyId :: !FieldAeadKeyId
  , keyMaterial :: !(Secret ByteString)
  }

instance Show FieldAeadKeyEntry where
  showsPrec d entry =
    showParen (d > 10) $
      showString "FieldAeadKeyEntry {keyId = "
        . shows entry.keyId
        . showString ", keyMaterial = <REDACTED>}"

instance
  TypeError
    ( 'Text "FieldAeadKeyEntry values cannot be serialized via ToJSON."
        ':$$: 'Text "Never expose encryption keys in API responses, Inertia props, or JSON logs."
    ) =>
  ToJSON FieldAeadKeyEntry
  where
  toJSON = error "unreachable: ToJSON FieldAeadKeyEntry is rejected at compile time"

instance
  {-# OVERLAPPING #-}
  TypeError
    ( 'Text
        "FieldAeadKeyEntry values cannot be used in a Haskavel contract (`HasContract FieldAeadKeyEntry` is forbidden)."
        ':$$: 'Text "Remove encryption keys from DTOs, API responses, and Inertia page props."
    ) =>
  HasContract FieldAeadKeyEntry
  where
  contract = error "unreachable: HasContract FieldAeadKeyEntry is rejected at compile time"

{- | Keyring holding one active master key for new encryptions and zero or more
previous master keys for decrypting historical envelopes during rotation.
-}
data FieldAeadKeyring = FieldAeadKeyring
  { activeEntry :: !FieldAeadKeyEntry
  , keysById :: !(Map FieldAeadKeyId (Secret ByteString))
  , previousIds :: ![FieldAeadKeyId]
  }

instance Show FieldAeadKeyring where
  showsPrec d ring =
    showParen (d > 10) $
      showString "FieldAeadKeyring {activeKeyId = "
        . shows ring.activeEntry.keyId
        . showString ", previousKeyIds = "
        . shows ring.previousIds
        . showString "}"

instance
  TypeError
    ( 'Text "FieldAeadKeyring values cannot be serialized via ToJSON."
        ':$$: 'Text "Never expose encryption keyrings in API responses, Inertia props, or JSON logs."
    ) =>
  ToJSON FieldAeadKeyring
  where
  toJSON = error "unreachable: ToJSON FieldAeadKeyring is rejected at compile time"

instance
  {-# OVERLAPPING #-}
  TypeError
    ( 'Text
        "FieldAeadKeyring values cannot be used in a Haskavel contract (`HasContract FieldAeadKeyring` is forbidden)."
        ':$$: 'Text "Remove encryption keyrings from DTOs, API responses, and Inertia page props."
    ) =>
  HasContract FieldAeadKeyring
  where
  contract = error "unreachable: HasContract FieldAeadKeyring is rejected at compile time"

{- | Construct a 'FieldAeadKeyring' with an active key and a list of previous
keys. Rejects keys shorter than 'minimumMasterKeyBytes' (32 bytes) and duplicate
key identifiers.
-}
mkFieldAeadKeyring ::
  FieldAeadKeyEntry ->
  [FieldAeadKeyEntry] ->
  Either FieldAeadError FieldAeadKeyring
mkFieldAeadKeyring active previous = do
  validateKeyEntry active
  let initMap = Map.singleton active.keyId active.keyMaterial
  finalMap <- foldEntries initMap previous
  pure
    FieldAeadKeyring
      { activeEntry = active
      , keysById = finalMap
      , previousIds = map (.keyId) previous
      }
  where
    validateKeyEntry entry =
      let byteLen = BS.length (exposeSecret entry.keyMaterial)
       in if byteLen < minimumMasterKeyBytes
            then Left (FieldAeadWeakKeyMaterial byteLen)
            else Right ()

    foldEntries acc [] = Right acc
    foldEntries acc (entry : rest) = do
      validateKeyEntry entry
      if Map.member entry.keyId acc
        then Left (FieldAeadDuplicateKeyId entry.keyId)
        else foldEntries (Map.insert entry.keyId entry.keyMaterial acc) rest

-- | Convenience constructor for a keyring with a single active key.
singleKeyFieldAeadKeyring ::
  FieldAeadKeyId ->
  Secret ByteString ->
  Either FieldAeadError FieldAeadKeyring
singleKeyFieldAeadKeyring kid material =
  mkFieldAeadKeyring FieldAeadKeyEntry {keyId = kid, keyMaterial = material} []

-- | Return the active key identifier used for new encryptions.
activeFieldAeadKeyId :: FieldAeadKeyring -> FieldAeadKeyId
activeFieldAeadKeyId ring = ring.activeEntry.keyId

-- | Return all configured key identifiers, starting with the active key.
keyringKeyIds :: FieldAeadKeyring -> [FieldAeadKeyId]
keyringKeyIds ring = ring.activeEntry.keyId : ring.previousIds

{- | Authenticated encrypted database column wrapper storing the versioned
@v1.\<kid\>.\<b64url-iv\>.\<b64url-ciphertext\>.\<b64url-tag\>@ envelope.

Redacted in 'Show' and rejected at compile time by 'ToJSON' and 'HasContract'
so raw encrypted columns cannot accidentally leak into API responses, Inertia
props, or logs.
-}
newtype EncryptedField = EncryptedField {unEncryptedField :: Text}

instance Eq EncryptedField where
  EncryptedField a == EncryptedField b =
    constEq (TE.encodeUtf8 a) (TE.encodeUtf8 b)

instance Show EncryptedField where
  showsPrec _ _ = showString "<REDACTED:EncryptedField>"

instance
  TypeError
    ( 'Text "EncryptedField values cannot be serialized via ToJSON."
        ':$$: 'Text "Decrypt and project only explicitly permitted fields into a public DTO."
    ) =>
  ToJSON EncryptedField
  where
  toJSON = error "unreachable: ToJSON EncryptedField is rejected at compile time"

instance
  {-# OVERLAPPING #-}
  TypeError
    ( 'Text
        "EncryptedField values cannot be used in a Haskavel contract (`HasContract EncryptedField` is forbidden)."
        ':$$: 'Text "Remove `EncryptedField` columns from DTOs, API responses, and Inertia page props."
    ) =>
  HasContract EncryptedField
  where
  contract = error "unreachable: HasContract EncryptedField is rejected at compile time"

instance PersistField EncryptedField where
  toPersistValue (EncryptedField env) = PersistText env
  fromPersistValue (PersistText env) = first renderFieldAeadError (parseEncryptedField env)
  fromPersistValue other =
    Left ("Expected PersistText for EncryptedField, got " <> T.pack (show other))

instance PersistFieldSql EncryptedField where
  sqlType _ = SqlString

-- | Structured errors returned by 'Haskavel.Crypto.FieldAead' operations.
data FieldAeadError
  = FieldAeadInvalidKeyId !Text
  | FieldAeadInvalidPurpose !Text
  | FieldAeadWeakKeyMaterial !Int
  | FieldAeadDuplicateKeyId !FieldAeadKeyId
  | FieldAeadMalformedEnvelope !Text
  | FieldAeadUnsupportedVersion !Text
  | FieldAeadUnknownKeyId !FieldAeadKeyId
  | FieldAeadAuthenticationFailed
  | FieldAeadInvalidUtf8
  | FieldAeadCryptoFailure !Text
  deriving stock (Eq, Show)

-- | Render a 'FieldAeadError' as a safe diagnostic message without secret material.
renderFieldAeadError :: FieldAeadError -> Text
renderFieldAeadError err = case err of
  FieldAeadInvalidKeyId msg -> "Invalid FieldAead key ID: " <> msg
  FieldAeadInvalidPurpose msg -> "Invalid FieldAead purpose: " <> msg
  FieldAeadWeakKeyMaterial n ->
    "FieldAead master key must be at least "
      <> T.pack (show minimumMasterKeyBytes)
      <> " bytes (got "
      <> T.pack (show n)
      <> ")"
  FieldAeadDuplicateKeyId kid ->
    "Duplicate FieldAead key ID in keyring: " <> unFieldAeadKeyId kid
  FieldAeadMalformedEnvelope msg -> "Malformed FieldAead envelope: " <> msg
  FieldAeadUnsupportedVersion ver -> "Unsupported FieldAead envelope version: " <> ver
  FieldAeadUnknownKeyId kid ->
    "Unknown FieldAead key ID not present in keyring: " <> unFieldAeadKeyId kid
  FieldAeadAuthenticationFailed -> "FieldAead authentication tag verification failed"
  FieldAeadInvalidUtf8 -> "Decrypted FieldAead plaintext is not valid UTF-8"
  FieldAeadCryptoFailure msg -> "FieldAead cryptographic error: " <> msg

data ParsedEnvelope = ParsedEnvelope
  { parsedKeyId :: !FieldAeadKeyId
  , parsedIv :: !ByteString
  , parsedCiphertext :: !ByteString
  , parsedTag :: !ByteString
  }

-- | Extract the encoded envelope text for raw SQL or external transport storage.
encryptedFieldEnvelope :: EncryptedField -> Text
encryptedFieldEnvelope field = field.unEncryptedField

-- | Parse and validate an encoded @v1.\<kid\>.\<iv\>.\<ct\>.\<tag\>@ envelope.
parseEncryptedField :: Text -> Either FieldAeadError EncryptedField
parseEncryptedField raw = do
  _ <- parseEnvelopeParts raw
  Right (EncryptedField raw)

-- | Inspect the key identifier embedded in an 'EncryptedField' without decrypting.
encryptedFieldKeyId :: EncryptedField -> Either FieldAeadError FieldAeadKeyId
encryptedFieldKeyId (EncryptedField raw) = (.parsedKeyId) <$> parseEnvelopeParts raw

parseEnvelopeParts :: Text -> Either FieldAeadError ParsedEnvelope
parseEnvelopeParts raw =
  case T.splitOn "." raw of
    [ver, kidTxt, ivB64, ctB64, tagB64]
      | ver /= envelopeVersion -> Left (FieldAeadUnsupportedVersion ver)
      | otherwise -> do
          kid <- mkFieldAeadKeyId kidTxt
          iv <- decodeCanonicalB64Url "iv" ivB64
          ct <- decodeCanonicalB64Url "ciphertext" ctB64
          tag <- decodeCanonicalB64Url "tag" tagB64
          if BS.length iv /= aeadNonceBytes
            then Left (FieldAeadMalformedEnvelope "AES-256-GCM IV must be 12 bytes")
            else
              if BS.length tag /= aeadTagBytes
                then Left (FieldAeadMalformedEnvelope "AES-256-GCM tag must be 16 bytes")
                else
                  Right
                    ParsedEnvelope
                      { parsedKeyId = kid
                      , parsedIv = iv
                      , parsedCiphertext = ct
                      , parsedTag = tag
                      }
    _ -> Left (FieldAeadMalformedEnvelope "Expected 5 dot-separated envelope segments")

decodeCanonicalB64Url :: Text -> Text -> Either FieldAeadError ByteString
decodeCanonicalB64Url label txt =
  let rawBytes = TE.encodeUtf8 txt
   in case convertFromBase Base64URLUnpadded rawBytes of
        Left _ -> Left (FieldAeadMalformedEnvelope ("Invalid base64url encoding in " <> label))
        Right decoded ->
          let canonical = convertToBase Base64URLUnpadded (decoded :: ByteString)
           in if canonical == rawBytes
                then Right decoded
                else Left (FieldAeadMalformedEnvelope ("Non-canonical base64url encoding in " <> label))

encodeB64Url :: ByteString -> Text
encodeB64Url = TE.decodeUtf8Lenient . convertToBase Base64URLUnpadded

derivePurposeAesKey ::
  Secret ByteString ->
  FieldAeadKeyId ->
  FieldAeadPurpose ->
  ByteString
derivePurposeAesKey masterSecret kid purpose =
  let prk :: HKDF.PRK SHA256
      prk = HKDF.extract hkdfSalt (exposeSecret masterSecret)
      info =
        "haskavel.field-aead.v1|kid="
          <> TE.encodeUtf8 (unFieldAeadKeyId kid)
          <> "|purpose="
          <> TE.encodeUtf8 (unFieldAeadPurpose purpose)
   in HKDF.expand prk info 32

buildCanonicalAad :: FieldAeadKeyId -> FieldAeadPurpose -> FieldAeadAad -> ByteString
buildCanonicalAad kid purpose callerAad =
  BS.concat
    [ frameChunk (TE.encodeUtf8 envelopeVersion)
    , frameChunk (TE.encodeUtf8 (unFieldAeadKeyId kid))
    , frameChunk (TE.encodeUtf8 (unFieldAeadPurpose purpose))
    , frameChunk callerAad.unFieldAeadAad
    ]
  where
    frameChunk bs = encodeWord32BE (fromIntegral (BS.length bs)) <> bs

encodeWord32BE :: Word32 -> ByteString
encodeWord32BE w =
  BS.pack
    [ byteAt 24
    , byteAt 16
    , byteAt 8
    , byteAt 0
    ]
  where
    byteAt :: Int -> Word8
    byteAt shiftBits = fromIntegral ((w `shiftR` shiftBits) .&. 0xff)

{- | Encrypt raw bytes under the keyring's active key for the given purpose and
associated authenticated data using AES-256-GCM with a fresh 12-byte CSPRNG IV.
-}
encryptFieldBytes ::
  FieldAeadKeyring ->
  FieldAeadPurpose ->
  FieldAeadAad ->
  ByteString ->
  IO (Either FieldAeadError EncryptedField)
encryptFieldBytes ring purpose callerAad plaintext = do
  iv <- getRandomBytes aeadNonceBytes :: IO ByteString
  let kid = ring.activeEntry.keyId
      derivedKey = derivePurposeAesKey ring.activeEntry.keyMaterial kid purpose
      aadBytes = buildCanonicalAad kid purpose callerAad
  pure $
    case cipherInit derivedKey of
      CryptoFailed err -> Left (FieldAeadCryptoFailure (T.pack (show err)))
      CryptoPassed (cipher :: AES256) ->
        case aeadInit AEAD_GCM cipher iv of
          CryptoFailed err -> Left (FieldAeadCryptoFailure (T.pack (show err)))
          CryptoPassed aead ->
            let (AuthTag tagBytes, ciphertext) =
                  aeadSimpleEncrypt aead aadBytes plaintext aeadTagBytes
                envelope =
                  T.intercalate
                    "."
                    [ envelopeVersion
                    , unFieldAeadKeyId kid
                    , encodeB64Url iv
                    , encodeB64Url ciphertext
                    , encodeB64Url (convert tagBytes :: ByteString)
                    ]
             in Right (EncryptedField envelope)

-- | Encrypt UTF-8 'Text' under the keyring's active key.
encryptFieldText ::
  FieldAeadKeyring ->
  FieldAeadPurpose ->
  FieldAeadAad ->
  Text ->
  IO (Either FieldAeadError EncryptedField)
encryptFieldText ring purpose callerAad =
  encryptFieldBytes ring purpose callerAad . TE.encodeUtf8

{- | Decrypt and authenticate an 'EncryptedField' using the key referenced by
its envelope @kid@ (active or previous key in the keyring).
-}
decryptFieldBytes ::
  FieldAeadKeyring ->
  FieldAeadPurpose ->
  FieldAeadAad ->
  EncryptedField ->
  Either FieldAeadError ByteString
decryptFieldBytes ring purpose callerAad (EncryptedField raw) = do
  parsed <- parseEnvelopeParts raw
  masterKey <-
    case Map.lookup parsed.parsedKeyId ring.keysById of
      Nothing -> Left (FieldAeadUnknownKeyId parsed.parsedKeyId)
      Just key -> Right key
  let derivedKey = derivePurposeAesKey masterKey parsed.parsedKeyId purpose
      aadBytes = buildCanonicalAad parsed.parsedKeyId purpose callerAad
  case cipherInit derivedKey of
    CryptoFailed err -> Left (FieldAeadCryptoFailure (T.pack (show err)))
    CryptoPassed (cipher :: AES256) ->
      case aeadInit AEAD_GCM cipher parsed.parsedIv of
        CryptoFailed err -> Left (FieldAeadCryptoFailure (T.pack (show err)))
        CryptoPassed aead ->
          case aeadSimpleDecrypt
            aead
            aadBytes
            parsed.parsedCiphertext
            (AuthTag (convert parsed.parsedTag)) of
            Nothing -> Left FieldAeadAuthenticationFailed
            Just plaintext -> Right plaintext

-- | Decrypt an 'EncryptedField' and decode its plaintext strictly as UTF-8 'Text'.
decryptFieldText ::
  FieldAeadKeyring ->
  FieldAeadPurpose ->
  FieldAeadAad ->
  EncryptedField ->
  Either FieldAeadError Text
decryptFieldText ring purpose callerAad field = do
  plainBytes <- decryptFieldBytes ring purpose callerAad field
  case TE.decodeUtf8' plainBytes of
    Left _ -> Left FieldAeadInvalidUtf8
    Right txt -> Right txt

{- | Returns 'True' when the encrypted field was sealed with a key other than
the keyring's active key (or has an unreadable header), indicating that callers
should re-encrypt and persist the refreshed ciphertext.
-}
needsReencrypt :: FieldAeadKeyring -> EncryptedField -> Bool
needsReencrypt ring field =
  case encryptedFieldKeyId field of
    Left _ -> True
    Right kid -> kid /= activeFieldAeadKeyId ring

-- | Decrypt an 'EncryptedField' and re-encrypt it under the keyring's active key.
reencryptField ::
  FieldAeadKeyring ->
  FieldAeadPurpose ->
  FieldAeadAad ->
  EncryptedField ->
  IO (Either FieldAeadError EncryptedField)
reencryptField ring purpose callerAad field =
  case decryptFieldBytes ring purpose callerAad field of
    Left err -> pure (Left err)
    Right plaintext -> encryptFieldBytes ring purpose callerAad plaintext

{- | Authenticate an 'EncryptedField' and re-encrypt it under the active key
only when 'needsReencrypt' returns 'True'. Returns @(True, freshField)@ when
re-encrypted, or @(False, field)@ when already sealed with the active key.
-}
reencryptFieldIfNeeded ::
  FieldAeadKeyring ->
  FieldAeadPurpose ->
  FieldAeadAad ->
  EncryptedField ->
  IO (Either FieldAeadError (Bool, EncryptedField))
reencryptFieldIfNeeded ring purpose callerAad field =
  case decryptFieldBytes ring purpose callerAad field of
    Left err -> pure (Left err)
    Right plaintext ->
      if needsReencrypt ring field
        then fmap (True,) <$> encryptFieldBytes ring purpose callerAad plaintext
        else pure (Right (False, field))
