{-# LANGUAGE UndecidableInstances #-}

module Haskavel.Auth.Tokens (
  OpaqueToken,
  TokenHash (..),
  generateOpaqueToken,
  exposeOpaqueToken,
  mkOpaqueToken,
  hashTokenSha256,
  hashOpaqueToken,
  verifyTokenHash,
) where

import Crypto.Hash (SHA256 (..), hashWith)
import Crypto.Random (getRandomBytes)
import Data.Aeson (ToJSON (..))
import Data.ByteArray (constEq)
import Data.ByteArray.Encoding (Base (Base16, Base64URLUnpadded), convertToBase)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Text.Encoding qualified as TE
import GHC.TypeLits (ErrorMessage (..), TypeError)

newtype OpaqueToken = OpaqueToken {unOpaqueToken :: Text}
  deriving stock (Eq)

instance Show OpaqueToken where
  showsPrec _ _ = showString "<REDACTED:OpaqueToken>"

instance
  TypeError
    ( 'Text "OpaqueToken values cannot be serialized via ToJSON."
        ':$$: 'Text "Keep raw session, verification, and reset tokens out of props and JSON logs."
    ) =>
  ToJSON OpaqueToken
  where
  toJSON = error "unreachable: ToJSON OpaqueToken is rejected at compile time"

-- | Lowercase 64-character SHA-256 hex digest stored in PostgreSQL.
newtype TokenHash = TokenHash {unTokenHash :: Text}
  deriving stock (Eq, Ord, Show)

generateOpaqueToken :: IO OpaqueToken
generateOpaqueToken = do
  raw <- getRandomBytes 32 :: IO ByteString
  pure (OpaqueToken (TE.decodeUtf8Lenient (convertToBase Base64URLUnpadded raw)))

exposeOpaqueToken :: OpaqueToken -> Text
exposeOpaqueToken t = t.unOpaqueToken

mkOpaqueToken :: Text -> OpaqueToken
mkOpaqueToken = OpaqueToken

hashTokenSha256 :: Text -> TokenHash
hashTokenSha256 raw =
  let digest = hashWith SHA256 (TE.encodeUtf8 raw)
      hexBytes = convertToBase Base16 digest :: ByteString
   in TokenHash (TE.decodeUtf8Lenient hexBytes)

hashOpaqueToken :: OpaqueToken -> TokenHash
hashOpaqueToken = hashTokenSha256 . exposeOpaqueToken

verifyTokenHash :: TokenHash -> TokenHash -> Bool
verifyTokenHash expected actual =
  let a = TE.encodeUtf8 expected.unTokenHash
      b = TE.encodeUtf8 actual.unTokenHash
   in not (BS.null a) && constEq a b
