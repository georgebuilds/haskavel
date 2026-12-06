module Haskavel.Test.Security (
  -- * Test principal builders
  testOtherAuthorPrincipal,
  testEditorPrincipal,
  testAdminPrincipal,
  testUnverifiedPrincipal,

  -- * Proxied WAI request helpers
  mkIpv4SockAddr,
  mkIpv6SockAddr,
  mkIpv4MappedIpv6SockAddr,
  withRemoteHost,
  withForwardedHeaders,

  -- * CSRF and form request builders
  encodeUrlEncodedPairs,
  buildMultipartBody,
  withMultipartContentType,

  -- * Secret-leakage response assertions
  assertNoSecretInResponse,
) where

import Control.Monad (forM_, unless)
import Data.Aeson (Value, eitherDecode)
import Data.ByteString (ByteString)
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Word (Word16, Word8)
import GHC.Stack (HasCallStack)
import Haskavel.Auth (Principal (..))
import Haskavel.Web.Security (SecretAuditConfig (..), assertNoSecretLeak)
import Network.HTTP.Types (Header, hContentType)
import Network.HTTP.Types.URI (renderSimpleQuery)
import Network.Socket (
  PortNumber,
  SockAddr (..),
  tupleToHostAddress,
  tupleToHostAddress6,
 )
import Network.Wai qualified as Wai
import Network.Wai.Test (SResponse (..))
import Test.Hspec (expectationFailure)

testOtherAuthorPrincipal :: Principal
testOtherAuthorPrincipal =
  Principal
    { principalId = "43"
    , principalAccountId = Just 43
    , principalEmail = Just "other-author@example.test"
    , principalDisplayName = Just "Other Author"
    , principalRoles = ["author"]
    , principalEmailVerified = True
    , principalSessionId = Nothing
    }

testEditorPrincipal :: Principal
testEditorPrincipal =
  Principal
    { principalId = "50"
    , principalAccountId = Just 50
    , principalEmail = Just "editor@example.test"
    , principalDisplayName = Just "Staff Editor"
    , principalRoles = ["editor"]
    , principalEmailVerified = True
    , principalSessionId = Nothing
    }

testAdminPrincipal :: Principal
testAdminPrincipal =
  Principal
    { principalId = "1"
    , principalAccountId = Just 1
    , principalEmail = Just "admin@example.test"
    , principalDisplayName = Just "Site Admin"
    , principalRoles = ["admin"]
    , principalEmailVerified = True
    , principalSessionId = Nothing
    }

testUnverifiedPrincipal :: Principal
testUnverifiedPrincipal =
  Principal
    { principalId = "99"
    , principalAccountId = Just 99
    , principalEmail = Just "unverified@example.test"
    , principalDisplayName = Just "Unverified Author"
    , principalRoles = ["author"]
    , principalEmailVerified = False
    , principalSessionId = Nothing
    }

mkIpv4SockAddr :: (Word8, Word8, Word8, Word8) -> PortNumber -> SockAddr
mkIpv4SockAddr octets port = SockAddrInet port (tupleToHostAddress octets)

mkIpv6SockAddr ::
  (Word16, Word16, Word16, Word16, Word16, Word16, Word16, Word16) ->
  PortNumber ->
  SockAddr
mkIpv6SockAddr groups port = SockAddrInet6 port 0 (tupleToHostAddress6 groups) 0

mkIpv4MappedIpv6SockAddr :: (Word8, Word8, Word8, Word8) -> PortNumber -> SockAddr
mkIpv4MappedIpv6SockAddr (a, b, c, d) port =
  let hi :: Word16
      hi = fromIntegral a * 256 + fromIntegral b
      lo :: Word16
      lo = fromIntegral c * 256 + fromIntegral d
   in SockAddrInet6 port 0 (tupleToHostAddress6 (0, 0, 0, 0, 0, 0xFFFF, hi, lo)) 0

withRemoteHost :: SockAddr -> Wai.Request -> Wai.Request
withRemoteHost addr req = req {Wai.remoteHost = addr}

withForwardedHeaders :: Maybe ByteString -> Maybe ByteString -> [Header] -> [Header]
withForwardedHeaders mXff mProto hdrs =
  [("X-Forwarded-For", xff) | Just xff <- [mXff]]
    <> [("X-Forwarded-Proto", proto) | Just proto <- [mProto]]
    <> hdrs

encodeUrlEncodedPairs :: [(Text, Text)] -> LazyByteString
encodeUrlEncodedPairs pairs =
  LBS.fromStrict (renderSimpleQuery False [(TE.encodeUtf8 k, TE.encodeUtf8 v) | (k, v) <- pairs])

buildMultipartBody :: ByteString -> [(ByteString, Maybe ByteString, ByteString)] -> LazyByteString
buildMultipartBody boundary parts =
  LBS.fromStrict $
    mconcat (map renderPart parts) <> "--" <> boundary <> "--\r\n"
  where
    renderPart (fieldName, mFilename, payload) =
      let filenameAttr =
            case mFilename of
              Nothing -> ""
              Just fn -> "; filename=\"" <> fn <> "\""
       in "--"
            <> boundary
            <> "\r\n"
            <> "Content-Disposition: form-data; name=\""
            <> fieldName
            <> "\""
            <> filenameAttr
            <> "\r\n\r\n"
            <> payload
            <> "\r\n"

withMultipartContentType :: ByteString -> [Header] -> [Header]
withMultipartContentType boundary hdrs =
  (hContentType, "multipart/form-data; boundary=" <> boundary) : hdrs

{- | Asserts that a WAI response does not contain any canary secret values in its
raw body or headers, and if the body is JSON (or embedded Inertia script JSON),
that it passes 'assertNoSecretLeak'.
-}
assertNoSecretInResponse :: HasCallStack => SecretAuditConfig -> SResponse -> IO ()
assertNoSecretInResponse cfg resp = do
  let bodyTxt = TE.decodeUtf8Lenient (LBS.toStrict (simpleBody resp))
      hdrsTxt =
        T.unlines
          [ TE.decodeUtf8Lenient v
          | (_, v) <- simpleHeaders resp
          ]
  forM_ (zip [1 :: Int ..] cfg.canarySecretValues) $ \(idx, canary) ->
    unless (T.null canary) $ do
      if canary `T.isInfixOf` bodyTxt
        then expectationFailure ("Response body leaked canary secret #" <> show idx)
        else pure ()
      if canary `T.isInfixOf` hdrsTxt
        then expectationFailure ("Response headers leaked canary secret #" <> show idx)
        else pure ()
  case eitherDecode @Value (simpleBody resp) of
    Right jsonVal ->
      case assertNoSecretLeak cfg jsonVal of
        Right () -> pure ()
        Left findings ->
          expectationFailure ("JSON response failed assertNoSecretLeak: " <> show findings)
    Left _ ->
      case extractEmbeddedInertiaJson bodyTxt of
        Nothing -> pure ()
        Just scriptBytes ->
          case eitherDecode @Value scriptBytes of
            Right jsonVal ->
              case assertNoSecretLeak cfg jsonVal of
                Right () -> pure ()
                Left findings ->
                  expectationFailure ("Inertia script JSON failed assertNoSecretLeak: " <> show findings)
            Left _ -> pure ()
  where
    extractEmbeddedInertiaJson htmlTxt =
      let marker = "<script type=\"application/json\" data-page=\"app\">"
          (_, afterStart) = T.breakOn marker htmlTxt
       in if T.null afterStart
            then Nothing
            else
              let bodyAfter = T.drop (T.length marker) afterStart
                  (jsonTxt, closing) = T.breakOn "</script>" bodyAfter
               in if T.null closing
                    then Nothing
                    else Just (LBS.fromStrict (TE.encodeUtf8 jsonTxt))
