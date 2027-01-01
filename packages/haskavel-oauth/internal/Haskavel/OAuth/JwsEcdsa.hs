{-# OPTIONS_HADDOCK hide #-}

{- |
Module      : Haskavel.OAuth.JwsEcdsa
Description : Fixed-length JWS ECDSA signature verification for P-256 and P-384.
License     : MIT

Not exposed by the library. The test suite compiles this module directly so the
published ECDSA vectors, whose messages are not JWTs, reach the same code that
verifies ID tokens.
-}
module Haskavel.OAuth.JwsEcdsa (
  JwsEcdsa (..),
  jwsEcdsaName,
  jwsEcdsaCurve,
  checkJwsEcdsaKey,
  verifyJwsEcdsa,
  bytesToInteger,
) where

import Control.Monad (unless, when)
import Crypto.Hash (SHA256 (..), SHA384 (..))
import Crypto.PubKey.ECC.ECDSA qualified as ECDSA
import Crypto.PubKey.ECC.Prim (isPointValid)
import Crypto.PubKey.ECC.Types (Curve, CurveName (..), Point (..), getCurveByName)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Text qualified as T

-- | RFC 7518 section 3.4 algorithms. Each one fixes both the curve and the hash.
data JwsEcdsa
  = JwsEs256
  | JwsEs384
  deriving stock (Eq, Ord, Show)

-- | The JOSE @alg@ value.
jwsEcdsaName :: JwsEcdsa -> Text
jwsEcdsaName JwsEs256 = "ES256"
jwsEcdsaName JwsEs384 = "ES384"

-- | The only JWK @crv@ value the algorithm accepts.
jwsEcdsaCurve :: JwsEcdsa -> Text
jwsEcdsaCurve JwsEs256 = "P-256"
jwsEcdsaCurve JwsEs384 = "P-384"

coordinateBytes :: JwsEcdsa -> Int
coordinateBytes JwsEs256 = 32
coordinateBytes JwsEs384 = 48

curveOf :: JwsEcdsa -> Curve
curveOf algorithm =
  getCurveByName $ case algorithm of
    JwsEs256 -> SEC_p256r1
    JwsEs384 -> SEC_p384r1

-- | Checks the width of raw public key coordinates and that the point is on the curve.
checkJwsEcdsaKey :: JwsEcdsa -> ByteString -> ByteString -> Either Text ()
checkJwsEcdsaKey algorithm xBytes yBytes
  | BS.length xBytes /= size || BS.length yBytes /= size =
      Left (name <> " public key coordinates must be " <> T.pack (show size) <> " bytes")
  | not (isPointValid (curveOf algorithm) (Point (bytesToInteger xBytes) (bytesToInteger yBytes))) =
      Left (name <> " public key point is invalid")
  | otherwise = Right ()
  where
    name = jwsEcdsaName algorithm
    size = coordinateBytes algorithm

{- | Verifies a signature in the fixed-length @r || s@ encoding against raw
public key coordinates. DER signatures and unpadded integers are refused.
-}
verifyJwsEcdsa ::
  JwsEcdsa ->
  -- | Public key @x@ coordinate
  ByteString ->
  -- | Public key @y@ coordinate
  ByteString ->
  -- | Signed message
  ByteString ->
  -- | Signature
  ByteString ->
  Either Text ()
verifyJwsEcdsa algorithm xBytes yBytes message signature = do
  checkJwsEcdsaKey algorithm xBytes yBytes
  when (BS.length signature /= 2 * size) $
    Left (jwsEcdsaName algorithm <> " signature must be " <> T.pack (show (2 * size)) <> " bytes")
  unless verified $ Left "id_token signature is invalid"
  where
    size = coordinateBytes algorithm
    point = Point (bytesToInteger xBytes) (bytesToInteger yBytes)
    (rBytes, sBytes) = BS.splitAt size signature
    ecdsaSignature = ECDSA.Signature (bytesToInteger rBytes) (bytesToInteger sBytes)
    publicKey = ECDSA.PublicKey (curveOf algorithm) point
    verified = case algorithm of
      JwsEs256 -> ECDSA.verify SHA256 publicKey ecdsaSignature message
      JwsEs384 -> ECDSA.verify SHA384 publicKey ecdsaSignature message

-- | Reads an unsigned big-endian integer.
bytesToInteger :: ByteString -> Integer
bytesToInteger =
  BS.foldl' (\acc byte -> acc * 256 + fromIntegral byte) 0
