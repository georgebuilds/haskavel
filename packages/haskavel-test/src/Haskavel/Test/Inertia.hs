module Haskavel.Test.Inertia (
  InertiaPageSnapshot (..),
  extractInertiaPageJson,
  assertInertiaComponent,
  assertInertiaVersion,
  assertInertiaProp,
  assertInertiaErrors,
  assertInertiaFlash,
  assertInertiaRedirect,
  assertVaryContains,
  withInertiaHeaders,
  withHtmxHeaders,
  withCsrfHeader,
  extractCookiePair,
  extractHiddenToken,
  assertHtmlContains,
  assertHtmlNotContains,
) where

import Control.Monad (forM_, unless, when)
import Data.Aeson (Object, Value (..), eitherDecode)
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy qualified as LBS
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import GHC.Stack (HasCallStack)
import Haskavel.Inertia (hVary, hXInertia, hXInertiaVersion)
import Haskavel.Views (hHxRequest)
import Network.HTTP.Types (Header, hContentType, hLocation, status303)
import Network.Wai.Test (SResponse (..))
import Test.Hspec (expectationFailure, shouldBe)

data InertiaPageSnapshot = InertiaPageSnapshot
  { pageComponent :: !Text
  , pageProps :: !Object
  , pageUrl :: !Text
  , pageVersion :: !Text
  }
  deriving stock (Eq, Show)

responseBodyText :: SResponse -> Text
responseBodyText = TE.decodeUtf8Lenient . LBS.toStrict . simpleBody

extractInertiaPageJson :: HasCallStack => SResponse -> IO InertiaPageSnapshot
extractInertiaPageJson resp = do
  let mCt = lookup hContentType (simpleHeaders resp)
      rawJsonBytes =
        case mCt of
          Just ct | "application/json" `BS.isInfixOf` ct -> Right (simpleBody resp)
          _ -> extractScriptJson (responseBodyText resp)
  case rawJsonBytes of
    Left err -> do
      expectationFailure (T.unpack err)
      fail (T.unpack err)
    Right jsonLbs ->
      case eitherDecode @Value jsonLbs of
        Left err -> do
          expectationFailure ("Failed to decode Inertia page JSON: " <> err)
          fail err
        Right (Object obj) -> parseSnapshot obj
        Right other -> do
          expectationFailure ("Expected Inertia page JSON object, got: " <> show other)
          fail "Invalid Inertia page JSON"
  where
    extractScriptJson htmlTxt =
      let startTag = "<script type=\"application/json\" data-page=\"app\">"
          (_, afterStart) = T.breakOn startTag htmlTxt
       in if T.null afterStart
            then Left "Missing <script type=\"application/json\" data-page=\"app\"> in HTML response"
            else
              let bodyAfter = T.drop (T.length startTag) afterStart
                  (jsonTxt, closing) = T.breakOn "</script>" bodyAfter
               in if T.null closing
                    then Left "Unterminated Inertia page <script> element"
                    else Right (LBS.fromStrict (TE.encodeUtf8 jsonTxt))

    parseSnapshot obj =
      case ( KM.lookup "component" obj
           , KM.lookup "props" obj
           , KM.lookup "url" obj
           , KM.lookup "version" obj
           ) of
        (Just (String comp), Just (Object propsObj), Just (String urlTxt), Just (String verTxt)) ->
          pure
            InertiaPageSnapshot
              { pageComponent = comp
              , pageProps = propsObj
              , pageUrl = urlTxt
              , pageVersion = verTxt
              }
        _ -> do
          expectationFailure ("Incomplete Inertia page envelope: " <> show obj)
          fail "Incomplete Inertia page envelope"

assertInertiaComponent :: HasCallStack => Text -> SResponse -> IO InertiaPageSnapshot
assertInertiaComponent expected resp = do
  snap <- extractInertiaPageJson resp
  snap.pageComponent `shouldBe` expected
  pure snap

assertInertiaVersion :: HasCallStack => Text -> SResponse -> IO InertiaPageSnapshot
assertInertiaVersion expected resp = do
  snap <- extractInertiaPageJson resp
  snap.pageVersion `shouldBe` expected
  pure snap

assertInertiaProp :: HasCallStack => Text -> (Value -> Bool) -> SResponse -> IO Value
assertInertiaProp keyName predicate resp = do
  snap <- extractInertiaPageJson resp
  case KM.lookup (Key.fromText keyName) snap.pageProps of
    Nothing -> do
      expectationFailure ("Expected Inertia prop '" <> T.unpack keyName <> "' to be present.")
      fail "Missing Inertia prop"
    Just val -> do
      unless (predicate val) $
        expectationFailure
          ("Inertia prop '" <> T.unpack keyName <> "' did not satisfy predicate: " <> show val)
      pure val

assertInertiaErrors :: HasCallStack => Maybe Text -> [Text] -> SResponse -> IO Object
assertInertiaErrors mBag expectedKeys resp = do
  snap <- extractInertiaPageJson resp
  case KM.lookup "errors" snap.pageProps of
    Just (Object errObj) -> do
      targetObj <-
        case mBag of
          Nothing -> pure errObj
          Just bagName ->
            case KM.lookup (Key.fromText bagName) errObj of
              Just (Object bagObj) -> pure bagObj
              other -> do
                expectationFailure
                  ("Expected Inertia error bag '" <> T.unpack bagName <> "', got: " <> show other)
                fail "Missing error bag"
      forM_ expectedKeys $ \k ->
        unless (KM.member (Key.fromText k) targetObj) $
          expectationFailure
            ("Expected validation error key '" <> T.unpack k <> "' in: " <> show targetObj)
      pure targetObj
    other -> do
      expectationFailure ("Expected props.errors object, got: " <> show other)
      fail "Missing props.errors"

assertInertiaFlash :: HasCallStack => Text -> Maybe Text -> SResponse -> IO ()
assertInertiaFlash keyName expected resp = do
  snap <- extractInertiaPageJson resp
  case KM.lookup "flash" snap.pageProps of
    Just (Object fl) ->
      let expectedVal = maybe Null String expected
       in KM.lookup (Key.fromText keyName) fl `shouldBe` Just expectedVal
    other ->
      expectationFailure ("Expected props.flash object, got: " <> show other)

assertInertiaRedirect :: HasCallStack => Text -> SResponse -> IO ()
assertInertiaRedirect expectedLoc resp = do
  simpleStatus resp `shouldBe` status303
  lookup hLocation (simpleHeaders resp) `shouldBe` Just (TE.encodeUtf8 expectedLoc)

assertVaryContains :: HasCallStack => Text -> SResponse -> IO ()
assertVaryContains expectedToken resp =
  case lookup hVary (simpleHeaders resp) of
    Nothing ->
      expectationFailure
        ("Expected Vary header containing '" <> T.unpack expectedToken <> "', but header was absent.")
    Just rawVary -> do
      let tokens = map (T.toLower . T.strip) (T.splitOn "," (TE.decodeUtf8Lenient rawVary))
      unless (T.toLower (T.strip expectedToken) `elem` tokens) $
        expectationFailure
          ( "Expected Vary header '"
              <> BS8.unpack rawVary
              <> "' to contain token '"
              <> T.unpack expectedToken
              <> "'."
          )

withInertiaHeaders :: Maybe Text -> [Header] -> [Header]
withInertiaHeaders mVer hdrs =
  (hXInertia, "true")
    : maybe hdrs (\v -> (hXInertiaVersion, TE.encodeUtf8 v) : hdrs) mVer

withHtmxHeaders :: [Header] -> [Header]
withHtmxHeaders hdrs = (hHxRequest, "true") : hdrs

withCsrfHeader :: ByteString -> [Header] -> [Header]
withCsrfHeader token hdrs = ("X-XSRF-TOKEN", token) : hdrs

extractCookiePair :: [Header] -> (Maybe ByteString, Maybe ByteString)
extractCookiePair hdrs =
  let setCookies = [v | (k, v) <- hdrs, k == "Set-Cookie"]
      cookiePair raw = BS8.takeWhile (/= ';') raw
      findPrefix p =
        case filter (p `BS.isPrefixOf`) setCookies of
          c : _ -> Just (cookiePair c)
          [] -> Nothing
      xsrfVal = fmap (BS.drop (BS.length "XSRF-TOKEN=")) (findPrefix "XSRF-TOKEN=")
      cookieHdr =
        case mapMaybe findPrefix ["haskavel_session=", "XSRF-TOKEN="] of
          [] -> Nothing
          ps -> Just (BS8.intercalate "; " ps)
   in (cookieHdr, xsrfVal)

extractHiddenToken :: Text -> Maybe Text
extractHiddenToken htmlTxt =
  let marker = "name=\"_token\""
      (_, afterName) = T.breakOn marker htmlTxt
   in if T.null afterName
        then Nothing
        else
          let afterMarker = T.drop (T.length marker) afterName
              (tagChunk, _) = T.breakOn ">" afterMarker
              (_, afterVal) = T.breakOn "value=\"" tagChunk
           in if T.null afterVal
                then Nothing
                else Just (fst (T.breakOn "\"" (T.drop (T.length "value=\"") afterVal)))

assertHtmlContains :: HasCallStack => Text -> SResponse -> IO ()
assertHtmlContains needle resp =
  let bodyTxt = responseBodyText resp
   in unless (needle `T.isInfixOf` bodyTxt) $
        expectationFailure ("Expected HTML response to contain: " <> T.unpack needle)

assertHtmlNotContains :: HasCallStack => Text -> SResponse -> IO ()
assertHtmlNotContains needle resp =
  let bodyTxt = responseBodyText resp
   in when (needle `T.isInfixOf` bodyTxt) $
        expectationFailure ("Expected HTML response NOT to contain: " <> T.unpack needle)
