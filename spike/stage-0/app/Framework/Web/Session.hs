module Framework.Web.Session
  ( SessionId (..)
  , SessionData (..)
  , SessionStore (..)
  , SessionHandle (..)
  , sessionCookieName
  , xsrfCookieName
  , newInMemorySessionStore
  , resolveOrInitSession
  , verifyCsrfConstantTime
  , checkRequestCsrf
  , putFlashErrors
  , putFlashSuccess
  , popFlashAndErrors
  , sessionSetCookieHeaders
  ) where

import Control.Concurrent.STM (TVar, atomically, modifyTVar', newTVarIO, readTVar, stateTVar)
import Crypto.Hash.Algorithms (SHA256)
import Crypto.MAC.HMAC (HMAC, hmac, hmacGetDigest)
import Crypto.Random (getRandomBytes)
import Data.Aeson (Object, Value (..), object, (.=))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.ByteArray (constEq)
import Data.ByteArray.Encoding (Base (Base16, Base64URLUnpadded), convertFromBase, convertToBase)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text.Encoding qualified as TE
import Network.HTTP.Types (Header, hCookie)
import Network.Wai qualified as Wai
import Web.Cookie (defaultSetCookie, parseCookies, renderSetCookie, sameSiteLax, setCookieHttpOnly, setCookieName, setCookiePath, setCookieSameSite, setCookieSecure, setCookieValue)

newtype SessionId = SessionId { unSessionId :: Text }
  deriving stock (Eq, Ord, Show)

data SessionData = SessionData
  { csrfToken :: Text, flashSuccess :: Maybe Text, flashError :: Maybe Text, pendingErrors :: Object }
  deriving stock (Eq, Show)

newtype SessionStore = SessionStore { sessionsVar :: TVar (Map SessionId SessionData) }

data SessionHandle = SessionHandle
  { sessionId :: SessionId, store :: SessionStore, secret :: ByteString, errorBag :: Maybe Text }

sessionCookieName, xsrfCookieName :: ByteString
sessionCookieName = "lh_session"
xsrfCookieName = "XSRF-TOKEN"

newInMemorySessionStore :: IO SessionStore
newInMemorySessionStore = SessionStore <$> newTVarIO Map.empty

randomTokenText :: IO Text
randomTokenText = do
  raw <- getRandomBytes 32 :: IO ByteString
  pure (TE.decodeUtf8Lenient (convertToBase Base64URLUnpadded raw))

signSessionToken :: ByteString -> SessionId -> ByteString
signSessionToken secret sid =
  let rawSid = TE.encodeUtf8 sid.unSessionId
      sigHex = convertToBase Base16 (hmacGetDigest (hmac secret rawSid :: HMAC SHA256))
   in convertToBase Base64URLUnpadded (rawSid <> "." <> sigHex)

verifySessionToken :: ByteString -> ByteString -> Maybe SessionId
verifySessionToken secret cookieVal =
  case convertFromBase Base64URLUnpadded cookieVal :: Either String ByteString of
    Left _ -> Nothing
    Right decoded -> case BS.break (== 0x2E) decoded of
      (rawSid, dotSig) | not (BS.null rawSid) && BS.length dotSig > 1 ->
        let expectedSig :: ByteString
            expectedSig = convertToBase Base16 (hmacGetDigest (hmac secret rawSid :: HMAC SHA256))
         in if constEq expectedSig (BS.drop 1 dotSig) then Just (SessionId (TE.decodeUtf8Lenient rawSid)) else Nothing
      _ -> Nothing

resolveOrInitSession :: SessionStore -> ByteString -> Wai.Request -> IO (SessionHandle, Text)
resolveOrInitSession store secret req = do
  let hdrs = Wai.requestHeaders req
      cookies = maybe [] parseCookies (lookup hCookie hdrs)
      mSid = lookup sessionCookieName cookies >>= verifySessionToken secret
      mBag = TE.decodeUtf8Lenient <$> lookup "X-Inertia-Error-Bag" hdrs
  existing <- case mSid of
    Nothing  -> pure Nothing
    Just sid -> atomically (fmap (sid,) . Map.lookup sid <$> readTVar store.sessionsVar)
  case existing of
    Just (sid, sd) -> pure (SessionHandle sid store secret mBag, sd.csrfToken)
    Nothing -> do
      freshSid <- SessionId <$> randomTokenText
      freshCsrf <- randomTokenText
      atomically $ modifyTVar' store.sessionsVar (Map.insert freshSid (SessionData freshCsrf Nothing Nothing KM.empty))
      pure (SessionHandle freshSid store secret mBag, freshCsrf)

verifyCsrfConstantTime :: Text -> Text -> Bool
verifyCsrfConstantTime expected provided =
  let e = TE.encodeUtf8 expected in not (BS.null e) && constEq e (TE.encodeUtf8 provided)

checkRequestCsrf :: SessionHandle -> Wai.Request -> IO Bool
checkRequestCsrf sh req = do
  let hdrs = Wai.requestHeaders req
      mProvided = TE.decodeUtf8Lenient <$> case lookup "X-XSRF-TOKEN" hdrs of
        Just v  -> Just v
        Nothing -> lookup "X-CSRF-Token" hdrs
  mData <- atomically (Map.lookup sh.sessionId <$> readTVar sh.store.sessionsVar)
  pure $ case (mData, mProvided) of
    (Just sd, Just provided) -> verifyCsrfConstantTime sd.csrfToken provided
    _                        -> False

putFlashErrors :: SessionHandle -> Map Text Text -> IO ()
putFlashErrors sh fieldErrs =
  let flatObj = KM.fromList [(Key.fromText k, String v) | (k, v) <- Map.toList fieldErrs]
      scopedObj = case sh.errorBag of
        Just bag | not (BS.null (TE.encodeUtf8 bag)) -> KM.singleton (Key.fromText bag) (Object flatObj)
        _                                            -> flatObj
   in atomically $ modifyTVar' sh.store.sessionsVar (Map.adjust (\sd -> sd { pendingErrors = scopedObj }) sh.sessionId)

putFlashSuccess :: SessionHandle -> Text -> IO ()
putFlashSuccess sh msg =
  atomically $ modifyTVar' sh.store.sessionsVar (Map.adjust (\sd -> sd { flashSuccess = Just msg, pendingErrors = KM.empty }) sh.sessionId)

popFlashAndErrors :: SessionHandle -> IO (Value, Value, Text)
popFlashAndErrors sh = atomically $ stateTVar sh.store.sessionsVar $ \m ->
  case Map.lookup sh.sessionId m of
    Nothing -> ((Object KM.empty, object ["success" .= Null, "error" .= Null], ""), m)
    Just sd ->
      let flashVal = object ["success" .= sd.flashSuccess, "error" .= sd.flashError]
          cleared = sd { flashSuccess = Nothing, flashError = Nothing, pendingErrors = KM.empty }
       in ((Object sd.pendingErrors, flashVal, sd.csrfToken), Map.insert sh.sessionId cleared m)

sessionSetCookieHeaders :: Bool -> ByteString -> SessionId -> Text -> [Header]
sessionSetCookieHeaders isSecure secret sid csrf =
  [ ("Set-Cookie", mkCookie sessionCookieName (signSessionToken secret sid) True)
  , ("Set-Cookie", mkCookie xsrfCookieName (TE.encodeUtf8 csrf) False)
  ]
  where
    mkCookie name val httpOnly =
      LBS.toStrict . Builder.toLazyByteString . renderSetCookie $
        defaultSetCookie
          { setCookieName = name, setCookieValue = val, setCookiePath = Just "/"
          , setCookieHttpOnly = httpOnly, setCookieSameSite = Just sameSiteLax, setCookieSecure = isSecure
          }
