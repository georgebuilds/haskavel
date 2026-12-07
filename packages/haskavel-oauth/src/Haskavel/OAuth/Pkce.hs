{- |
Module      : Haskavel.OAuth.Pkce
Description : PKCE S256 generation, CSPRNG state/nonce minting, SHA-256 hashing, and AES-256-GCM code-verifier encryption.
License     : MIT

Generates RFC 7636 PKCE S256 verifier/challenge pairs (32-byte CSPRNG, 43-char
unpadded base64url), CSPRNG state and nonce tokens, constant-time SHA-256 hash
comparisons, and authenticated AES-256-GCM encryption for persisting
@code_verifier_ciphertext@ in @oauth_login_attempt@.
-}
module Haskavel.OAuth.Pkce (
  PkceVerifier (..),
  PkceChallenge (..),
  OAuthState (..),
  OAuthNonce (..),
  generatePkcePair,
  computePkceChallenge,
  generateOAuthState,
  generateOAuthNonce,
  hashOAuthSecretText,
  verifyOAuthHashConstantTime,
  encryptCodeVerifier,
  decryptCodeVerifier,
) where

import Crypto.Cipher.AES (AES256)
import Crypto.Cipher.Types (
  AEADMode (AEAD_GCM),
  AuthTag (..),
  aeadInit,
  aeadSimpleDecrypt,
  cipherInit,
 )
import Crypto.Error (CryptoFailable (..))
import Crypto.Hash (Digest, SHA256 (..), hash)
import Crypto.Random (getRandomBytes)
import Data.Bifunctor (first)
import Data.ByteArray (constEq, convert)
import Data.ByteArray.Encoding (Base (Base16, Base64URLUnpadded), convertFromBase, convertToBase)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Haskavel.Config.Secret (Secret, exposeSecret, mkSecret)
import Haskavel.Crypto.FieldAead (
  FieldAeadAad,
  FieldAeadKeyId,
  FieldAeadKeyring,
  FieldAeadPurpose,
  decryptFieldText,
  encryptFieldText,
  encryptedFieldEnvelope,
  fieldAadFromText,
  minimumMasterKeyBytes,
  mkFieldAeadKeyId,
  mkFieldAeadPurpose,
  parseEncryptedField,
  renderFieldAeadError,
  singleKeyFieldAeadKeyring,
 )

newtype PkceVerifier = PkceVerifier {unPkceVerifier :: Text}
  deriving stock (Eq)

instance Show PkceVerifier where
  show _ = "PkceVerifier <redacted>"

newtype PkceChallenge = PkceChallenge {unPkceChallenge :: Text}
  deriving stock (Eq, Show)

newtype OAuthState = OAuthState {unOAuthState :: Text}
  deriving stock (Eq)

instance Show OAuthState where
  show _ = "OAuthState <redacted>"

newtype OAuthNonce = OAuthNonce {unOAuthNonce :: Text}
  deriving stock (Eq)

instance Show OAuthNonce where
  show _ = "OAuthNonce <redacted>"

randomBase64Url32 :: IO Text
randomBase64Url32 = do
  raw <- getRandomBytes 32 :: IO ByteString
  pure (TE.decodeUtf8 (convertToBase Base64URLUnpadded raw))

-- | Generates a 32-byte CSPRNG PKCE verifier (43-char unpadded base64url) and its S256 challenge.
generatePkcePair :: IO (PkceVerifier, PkceChallenge)
generatePkcePair = do
  v <- randomBase64Url32
  pure (PkceVerifier v, PkceChallenge (computePkceChallenge v))

-- | Computes RFC 7636 S256 challenge: @BASE64URL-UNPADDED(SHA256(ASCII(verifier)))@.
computePkceChallenge :: Text -> Text
computePkceChallenge verifier =
  let digest = hash (TE.encodeUtf8 verifier) :: Digest SHA256
   in TE.decodeUtf8 (convertToBase Base64URLUnpadded (convert digest :: ByteString))

generateOAuthState :: IO OAuthState
generateOAuthState = OAuthState <$> randomBase64Url32

generateOAuthNonce :: IO OAuthNonce
generateOAuthNonce = OAuthNonce <$> randomBase64Url32

-- | Computes lowercase hex SHA-256 digest for storing @state_hash@, @nonce_hash@, and @session_hash@.
hashOAuthSecretText :: Text -> Text
hashOAuthSecretText raw =
  let digest = hash (TE.encodeUtf8 raw) :: Digest SHA256
   in T.toLower (TE.decodeUtf8 (convertToBase Base16 (convert digest :: ByteString)))

-- | Constant-time equality check over SHA-256 hex digests.
verifyOAuthHashConstantTime :: Text -> Text -> Bool
verifyOAuthHashConstantTime a b =
  constEq (TE.encodeUtf8 a) (TE.encodeUtf8 b)

oauthPkceKeyId :: FieldAeadKeyId
oauthPkceKeyId =
  either (error . T.unpack . renderFieldAeadError) id (mkFieldAeadKeyId "oauth-pkce-v1")

oauthPkcePurpose :: FieldAeadPurpose
oauthPkcePurpose =
  either (error . T.unpack . renderFieldAeadError) id (mkFieldAeadPurpose "oauth.pkce.code_verifier")

oauthPkceAad :: FieldAeadAad
oauthPkceAad = fieldAadFromText "haskavel-oauth-code-verifier-v1"

oauthPkceKeyring :: Secret ByteString -> Either Text FieldAeadKeyring
oauthPkceKeyring appSecret =
  let raw = exposeSecret appSecret
      masterSecret =
        if BS.length raw >= minimumMasterKeyBytes
          then appSecret
          else
            let stretched = hash ("haskavel-oauth-pkce-master-v1:" <> raw) :: Digest SHA256
             in mkSecret (convert stretched)
   in first renderFieldAeadError (singleKeyFieldAeadKeyring oauthPkceKeyId masterSecret)

deriveLegacyAes256Key :: Secret ByteString -> ByteString
deriveLegacyAes256Key secret =
  let material = "haskavel-oauth-pkce-v1:" <> exposeSecret secret
      digest = hash material :: Digest SHA256
   in convert digest

legacyAeadAad :: ByteString
legacyAeadAad = "haskavel-oauth-code-verifier-v1"

{- | Encrypts a PKCE @code_verifier@ using "Haskavel.Crypto.FieldAead"
(HKDF-SHA256 purpose-scoped AES-256-GCM with a fresh 12-byte CSPRNG IV).
Encoded as @v1.oauth-pkce-v1.\<b64url-iv\>.\<b64url-ciphertext\>.\<b64url-tag\>@.
-}
encryptCodeVerifier :: Secret ByteString -> Text -> IO Text
encryptCodeVerifier appSecret verifier = do
  ring <- either (fail . T.unpack) pure (oauthPkceKeyring appSecret)
  res <- encryptFieldText ring oauthPkcePurpose oauthPkceAad verifier
  case res of
    Left err -> fail (T.unpack (renderFieldAeadError err))
    Right sealed -> pure (encryptedFieldEnvelope sealed)

{- | Decrypts and authenticates an AES-256-GCM encrypted PKCE @code_verifier@.
Accepts both "Haskavel.Crypto.FieldAead" 5-segment envelopes and legacy
4-segment @v1.\<iv\>.\<ct\>.\<tag\>@ envelopes created before the upgrade.
-}
decryptCodeVerifier :: Secret ByteString -> Text -> Either Text Text
decryptCodeVerifier appSecret encoded =
  case T.splitOn "." encoded of
    [_, _, _, _, _] -> do
      ring <- oauthPkceKeyring appSecret
      sealed <- first renderFieldAeadError (parseEncryptedField encoded)
      first renderFieldAeadError (decryptFieldText ring oauthPkcePurpose oauthPkceAad sealed)
    ["v1", ivB64, ctB64, tagB64] ->
      decryptLegacyV1 appSecret ivB64 ctB64 tagB64
    _ -> Left "Unsupported code verifier ciphertext envelope"
  where
    decryptLegacyV1 secret ivB64 ctB64 tagB64 = do
      iv <- decodeB64Url "iv" ivB64
      ct <- decodeB64Url "ciphertext" ctB64
      tag <- decodeB64Url "tag" tagB64
      if BS.length iv /= 12 || BS.length tag /= 16
        then Left "Malformed AES-256-GCM envelope dimensions"
        else do
          let key = deriveLegacyAes256Key secret
          case cipherInit key of
            CryptoFailed _ -> Left "Failed to initialize AES-256 cipher"
            CryptoPassed (cipher :: AES256) ->
              case aeadInit AEAD_GCM cipher iv of
                CryptoFailed _ -> Left "Failed to initialize AES-256-GCM AEAD"
                CryptoPassed aead ->
                  case aeadSimpleDecrypt aead legacyAeadAad ct (AuthTag (convert tag)) of
                    Nothing -> Left "Code verifier authentication tag verification failed"
                    Just plainBytes ->
                      case TE.decodeUtf8' plainBytes of
                        Left _ -> Left "Decrypted code verifier is not valid UTF-8"
                        Right plainTxt -> Right plainTxt

    decodeB64Url label txt =
      case convertFromBase Base64URLUnpadded (TE.encodeUtf8 txt) of
        Left _ -> Left ("Invalid base64url encoding in " <> label)
        Right bs -> Right bs
