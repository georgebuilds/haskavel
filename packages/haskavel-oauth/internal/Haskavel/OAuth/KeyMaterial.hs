{-# OPTIONS_HADDOCK hide #-}

{- |
Module      : Haskavel.OAuth.KeyMaterial
Description : Checks of the public key values in a JWK.
License     : MIT

Not exposed by the library. Key set decoding and signature verification use the
same checks, so a key that passes decoding does not fail later for its values.
-}
module Haskavel.OAuth.KeyMaterial (
  rsaPublicKey,
  ecdsaCoordinates,
  mlDsaPublicKey,
) where

import Control.Monad (when)
import Crypto.PubKey.RSA.Types (PublicKey (..))
import Data.ByteArray.Encoding (Base (Base64URLUnpadded), convertFromBase, convertToBase)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Text.Encoding qualified as TE
import Haskavel.OAuth.JwsEcdsa (JwsEcdsa, bytesToInteger, checkJwsEcdsaKey)
import Haskavel.OAuth.JwsMlDsa (JwsMlDsa, checkJwsMlDsaKey)

{- | The largest accepted RSA modulus: 16384 bits, as in OpenSSL. Converting and
using a larger number costs more time than a sign-in should take.
-}
maxRsaModulusBytes :: Int
maxRsaModulusBytes = 2048

-- | Reads the JWK members @n@ and @e@ as an RSA public key.
rsaPublicKey :: Maybe Text -> Maybe Text -> Either Text PublicKey
rsaPublicKey modulus publicExponent = do
  modulusBytes <- keyBytes "n" modulus
  exponentBytes <- keyBytes "e" publicExponent
  when (BS.take 1 modulusBytes == BS.singleton 0) $
    Left "RSA modulus has a leading zero octet"
  when (BS.take 1 exponentBytes == BS.singleton 0) $
    Left "RSA public exponent has a leading zero octet"
  when (BS.length modulusBytes > maxRsaModulusBytes) $
    Left "RSA modulus must not have more than 16384 bits"
  when (BS.length exponentBytes > BS.length modulusBytes) $
    Left "RSA public exponent must be less than modulus"
  let modulusInteger = bytesToInteger modulusBytes
      exponentInteger = bytesToInteger exponentBytes
  when (modulusInteger < 2 ^ (2047 :: Int)) $
    Left "RSA modulus must have at least 2048 bits"
  when (even modulusInteger) $
    Left "RSA modulus must be odd"
  when (exponentInteger < 3) $
    Left "RSA public exponent must be at least 3"
  when (even exponentInteger) $
    Left "RSA public exponent must be odd"
  when (exponentInteger >= modulusInteger) $
    Left "RSA public exponent must be less than modulus"
  Right
    PublicKey
      { public_size = BS.length modulusBytes
      , public_n = modulusInteger
      , public_e = exponentInteger
      }

-- | Reads the JWK members @x@ and @y@ as a point on the curve of the algorithm.
ecdsaCoordinates :: JwsEcdsa -> Maybe Text -> Maybe Text -> Either Text (ByteString, ByteString)
ecdsaCoordinates algorithm x y = do
  xBytes <- keyBytes "x" x
  yBytes <- keyBytes "y" y
  checkJwsEcdsaKey algorithm xBytes yBytes
  Right (xBytes, yBytes)

-- | Reads the JWK member @pub@ as a public key of the algorithm.
mlDsaPublicKey :: JwsMlDsa -> Maybe Text -> Either Text ByteString
mlDsaPublicKey algorithm publicKey = do
  bytes <- keyBytes "pub" publicKey
  checkJwsMlDsaKey algorithm bytes
  Right bytes

keyBytes :: Text -> Maybe Text -> Either Text ByteString
keyBytes label Nothing = Left ("JWK is missing required " <> label)
keyBytes label (Just raw) =
  case convertFromBase Base64URLUnpadded (TE.encodeUtf8 raw) of
    Left _ -> Left ("Invalid base64url JWK " <> label)
    Right bytes
      | BS.null bytes -> Left ("Empty JWK " <> label)
      | convertToBase Base64URLUnpadded (bytes :: ByteString) == TE.encodeUtf8 raw -> Right bytes
      | otherwise -> Left ("Non-canonical base64url JWK " <> label)
