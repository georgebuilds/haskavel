module Laravel.Web.Session (
  SessionId (..),
  FlashBag (..),
  emptyFlashBag,
  SessionData (..),
  SessionStore (..),
  SessionHandle (..),
  sessionCookieName,
  xsrfCookieName,
  newInMemorySessionStore,
  resolveOrInitSession,
  verifyCsrfConstantTime,
  checkRequestCsrf,
  checkRequestOrFormCsrf,
  putFlashErrors,
  putFlashSuccess,
  putFlashNotice,
  putFlashError,
  putFlashOldInput,
  stripSecretInputKeys,
  popFlashBag,
  popFlashAndErrors,
  sessionSetCookieHeaders,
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
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Laravel.Config.Secret (Secret, exposeSecret)
import Network.HTTP.Types (Header, hCookie)
import Network.HTTP.Types.URI (urlDecode)
import Network.Wai qualified as Wai
import Web.Cookie (
  defaultSetCookie,
  parseCookies,
  renderSetCookie,
  sameSiteLax,
  setCookieHttpOnly,
  setCookieName,
  setCookiePath,
  setCookieSameSite,
  setCookieSecure,
  setCookieValue,
 )

newtype SessionId = SessionId {unSessionId :: Text}
  deriving stock (Eq, Ord, Show)

data FlashBag = FlashBag
  { flashSuccess :: !(Maybe Text)
  , flashNotice :: !(Maybe Text)
  , flashError :: !(Maybe Text)
  , pendingErrors :: !Object
  , oldInput :: !(Map Text Text)
  }
  deriving stock (Eq, Show)

emptyFlashBag :: FlashBag
emptyFlashBag =
  FlashBag
    { flashSuccess = Nothing
    , flashNotice = Nothing
    , flashError = Nothing
    , pendingErrors = KM.empty
    , oldInput = Map.empty
    }

data SessionData = SessionData
  { csrfToken :: !Text
  , flashBag :: !FlashBag
  }
  deriving stock (Eq, Show)

newtype SessionStore = SessionStore
  { sessionsVar :: TVar (Map SessionId SessionData)
  }

data SessionHandle = SessionHandle
  { sessionId :: !SessionId
  , store :: !SessionStore
  , secret :: !(Secret ByteString)
  , errorBag :: !(Maybe Text)
  }

sessionCookieName, xsrfCookieName :: ByteString
sessionCookieName = "lh_session"
xsrfCookieName = "XSRF-TOKEN"

newInMemorySessionStore :: IO SessionStore
newInMemorySessionStore = SessionStore <$> newTVarIO Map.empty

randomTokenText :: IO Text
randomTokenText = do
  raw <- getRandomBytes 32 :: IO ByteString
  pure (TE.decodeUtf8Lenient (convertToBase Base64URLUnpadded raw))

signSessionToken :: Secret ByteString -> SessionId -> ByteString
signSessionToken secretKey sid =
  let rawSid = TE.encodeUtf8 sid.unSessionId
      sigHex = convertToBase Base16 (hmacGetDigest (hmac (exposeSecret secretKey) rawSid :: HMAC SHA256))
   in convertToBase Base64URLUnpadded (rawSid <> "." <> sigHex)

verifySessionToken :: Secret ByteString -> ByteString -> Maybe SessionId
verifySessionToken secretKey cookieVal =
  case convertFromBase Base64URLUnpadded cookieVal :: Either String ByteString of
    Left _ -> Nothing
    Right decoded ->
      case BS.break (== 0x2E) decoded of
        (rawSid, dotSig)
          | not (BS.null rawSid) && BS.length dotSig > 1 ->
              let expectedSig :: ByteString
                  expectedSig =
                    convertToBase Base16 (hmacGetDigest (hmac (exposeSecret secretKey) rawSid :: HMAC SHA256))
               in if constEq expectedSig (BS.drop 1 dotSig)
                    then Just (SessionId (TE.decodeUtf8Lenient rawSid))
                    else Nothing
        _ -> Nothing

resolveOrInitSession :: SessionStore -> Secret ByteString -> Wai.Request -> IO (SessionHandle, Text)
resolveOrInitSession store secretKey req = do
  let hdrs = Wai.requestHeaders req
      cookies = maybe [] parseCookies (lookup hCookie hdrs)
      mSid = lookup sessionCookieName cookies >>= verifySessionToken secretKey
      mBag = lookup "X-Inertia-Error-Bag" hdrs >>= sanitizeErrorBag . TE.decodeUtf8Lenient
  existing <- case mSid of
    Nothing -> pure Nothing
    Just sid -> atomically (fmap (sid,) . Map.lookup sid <$> readTVar store.sessionsVar)
  case existing of
    Just (sid, sd) -> pure (SessionHandle sid store secretKey mBag, sd.csrfToken)
    Nothing -> do
      freshSid <- SessionId <$> randomTokenText
      freshCsrf <- randomTokenText
      atomically $
        modifyTVar'
          store.sessionsVar
          (Map.insert freshSid SessionData {csrfToken = freshCsrf, flashBag = emptyFlashBag})
      pure (SessionHandle freshSid store secretKey mBag, freshCsrf)

sanitizeErrorBag :: Text -> Maybe Text
sanitizeErrorBag raw =
  let trimmed = T.strip raw
   in if not (T.null trimmed) && T.all isAllowedBagChar trimmed
        then Just trimmed
        else Nothing
  where
    isAllowedBagChar c = isAsciiLower c || isAsciiUpper c || isDigit c || c == '-' || c == '_'

verifyCsrfConstantTime :: Text -> Text -> Bool
verifyCsrfConstantTime expected provided =
  let e = TE.encodeUtf8 expected
   in not (BS.null e) && constEq e (TE.encodeUtf8 provided)

checkRequestCsrf :: SessionHandle -> Wai.Request -> IO Bool
checkRequestCsrf sh req = checkRequestOrFormCsrf sh req Nothing

checkRequestOrFormCsrf :: SessionHandle -> Wai.Request -> Maybe Text -> IO Bool
checkRequestOrFormCsrf sh req mFormToken = do
  let hdrs = Wai.requestHeaders req
      mHeaderToken =
        case lookup "X-XSRF-TOKEN" hdrs of
          Just v -> Just (TE.decodeUtf8Lenient (urlDecode False v))
          Nothing -> TE.decodeUtf8Lenient <$> lookup "X-CSRF-Token" hdrs
      mProvided =
        case mHeaderToken of
          Just tok -> Just tok
          Nothing -> mFormToken
  mData <- atomically (Map.lookup sh.sessionId <$> readTVar sh.store.sessionsVar)
  pure $ case (mData, mProvided) of
    (Just sd, Just provided) -> verifyCsrfConstantTime sd.csrfToken provided
    _ -> False

modifyFlashBag :: SessionHandle -> (FlashBag -> FlashBag) -> IO ()
modifyFlashBag sh f =
  atomically $
    modifyTVar'
      sh.store.sessionsVar
      (Map.adjust (\sd -> sd {flashBag = f sd.flashBag}) sh.sessionId)

putFlashErrors :: SessionHandle -> Map Text Text -> IO ()
putFlashErrors sh fieldErrs =
  let flatObj = KM.fromList [(Key.fromText k, String v) | (k, v) <- Map.toList fieldErrs]
      scopedObj = case sh.errorBag of
        Just bag | not (BS.null (TE.encodeUtf8 bag)) -> KM.singleton (Key.fromText bag) (Object flatObj)
        _ -> flatObj
   in modifyFlashBag sh (\bag -> bag {pendingErrors = scopedObj})

putFlashSuccess :: SessionHandle -> Text -> IO ()
putFlashSuccess sh msg =
  modifyFlashBag sh (\bag -> bag {flashSuccess = Just msg, pendingErrors = KM.empty})

putFlashNotice :: SessionHandle -> Text -> IO ()
putFlashNotice sh msg =
  modifyFlashBag sh (\bag -> bag {flashNotice = Just msg})

putFlashError :: SessionHandle -> Text -> IO ()
putFlashError sh msg =
  modifyFlashBag sh (\bag -> bag {flashError = Just msg})

{- | Filter out sensitive field keys (passwords, secrets, tokens, card details)
before storing form input in session flash state.
-}
stripSecretInputKeys :: Map Text Text -> Map Text Text
stripSecretInputKeys =
  Map.filterWithKey (\k _ -> not (isSecretFieldName k))
  where
    isSecretFieldName key =
      let lower = T.toLower (T.strip key)
       in lower == "_method"
            || any
              (`T.isInfixOf` lower)
              [ "password"
              , "secret"
              , "token"
              , "csrf"
              , "cvv"
              , "cvc"
              , "card_number"
              , "credit_card"
              , "api_key"
              , "authorization"
              ]

putFlashOldInput :: SessionHandle -> Map Text Text -> IO ()
putFlashOldInput sh inputMap =
  let sanitized = stripSecretInputKeys inputMap
   in modifyFlashBag sh (\bag -> bag {oldInput = sanitized})

popFlashBag :: SessionHandle -> IO (FlashBag, Text)
popFlashBag sh =
  atomically $ stateTVar sh.store.sessionsVar $ \m ->
    case Map.lookup sh.sessionId m of
      Nothing -> ((emptyFlashBag, ""), m)
      Just sd ->
        let cleared = sd {flashBag = emptyFlashBag}
         in ((sd.flashBag, sd.csrfToken), Map.insert sh.sessionId cleared m)

popFlashAndErrors :: SessionHandle -> IO (Value, Value, Text)
popFlashAndErrors sh = do
  (bag, csrf) <- popFlashBag sh
  let flashVal =
        object
          [ "success" .= bag.flashSuccess
          , "notice" .= bag.flashNotice
          , "error" .= bag.flashError
          , "oldInput" .= bag.oldInput
          ]
  pure (Object bag.pendingErrors, flashVal, csrf)

sessionSetCookieHeaders :: Bool -> Secret ByteString -> SessionId -> Text -> [Header]
sessionSetCookieHeaders isSecure secretKey sid csrf =
  [ ("Set-Cookie", mkCookie sessionCookieName (signSessionToken secretKey sid) True)
  , ("Set-Cookie", mkCookie xsrfCookieName (TE.encodeUtf8 csrf) False)
  ]
  where
    mkCookie name val httpOnly =
      LBS.toStrict . Builder.toLazyByteString . renderSetCookie $
        defaultSetCookie
          { setCookieName = name
          , setCookieValue = val
          , setCookiePath = Just "/"
          , setCookieHttpOnly = httpOnly
          , setCookieSameSite = Just sameSiteLax
          , setCookieSecure = isSecure
          }
