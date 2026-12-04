module Framework.Web.Session
  ( SessionId (..)
  , SessionData (..)
  , SessionStore (..)
  , SessionHandle (..)
  , sessionCookieName
  , xsrfCookieName
  , emptySessionData
  , newInMemorySessionStore
  , newSessionHandle
  , signSessionToken
  , verifyCsrfConstantTime
  , mkSessionSetCookie
  , mkXsrfSetCookie
  ) where

import Control.Concurrent.STM (TVar, atomically, modifyTVar', newTVarIO, readTVarIO)
import Crypto.Hash.Algorithms (SHA256)
import Crypto.MAC.HMAC (HMAC, hmac, hmacGetDigest)
import Data.ByteArray (constEq)
import Data.ByteArray.Encoding (Base (Base16), convertToBase)
import Data.ByteString (ByteString)
import Data.ByteString.Base64 qualified as B64
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text.Encoding qualified as TE
import Web.Cookie (SetCookie, defaultSetCookie, sameSiteLax, setCookieHttpOnly, setCookieName, setCookiePath, setCookieSameSite, setCookieValue)

newtype SessionId = SessionId { unSessionId :: Text }
  deriving stock (Eq, Ord, Show)

data SessionData = SessionData
  { csrfToken     :: Text
  , flashBanner   :: Maybe Text
  , pendingErrors :: Map Text Text
  }
  deriving stock (Eq, Show)

newtype SessionStore = SessionStore
  { sessionsVar :: TVar (Map SessionId SessionData)
  }

data SessionHandle = SessionHandle
  { sessionId :: SessionId
  , store     :: SessionStore
  , secret    :: ByteString
  }

sessionCookieName :: ByteString
sessionCookieName = "lh_session"

xsrfCookieName :: ByteString
xsrfCookieName = "XSRF-TOKEN"

emptySessionData :: Text -> SessionData
emptySessionData token =
  SessionData
    { csrfToken = token
    , flashBanner = Nothing
    , pendingErrors = Map.empty
    }

newInMemorySessionStore :: IO SessionStore
newInMemorySessionStore = SessionStore <$> newTVarIO Map.empty

newSessionHandle :: SessionStore -> ByteString -> SessionId -> Text -> IO SessionHandle
newSessionHandle store secret sid csrf = do
  atomically $
    modifyTVar' store.sessionsVar $ \m ->
      Map.insertWith (\_ old -> old) sid (emptySessionData csrf) m
  pure SessionHandle { sessionId = sid, store = store, secret = secret }

signSessionToken :: ByteString -> SessionId -> ByteString
signSessionToken secret sid =
  let rawSid = TE.encodeUtf8 sid.unSessionId
      mac    = hmac secret rawSid :: HMAC SHA256
      sigHex = convertToBase Base16 (hmacGetDigest mac)
   in B64.encode (rawSid <> "." <> sigHex)

verifyCsrfConstantTime :: Text -> Text -> Bool
verifyCsrfConstantTime expected provided =
  constEq (TE.encodeUtf8 expected) (TE.encodeUtf8 provided)

mkSessionSetCookie :: ByteString -> SessionId -> SetCookie
mkSessionSetCookie secret sid =
  defaultSetCookie
    { setCookieName = sessionCookieName
    , setCookieValue = signSessionToken secret sid
    , setCookiePath = Just "/"
    , setCookieHttpOnly = True
    , setCookieSameSite = Just sameSiteLax
    }

mkXsrfSetCookie :: Text -> SetCookie
mkXsrfSetCookie csrf =
  defaultSetCookie
    { setCookieName = xsrfCookieName
    , setCookieValue = TE.encodeUtf8 csrf
    , setCookiePath = Just "/"
    , setCookieHttpOnly = False
    , setCookieSameSite = Just sameSiteLax
    }

_readSessionSnapshot :: SessionStore -> IO (Map SessionId SessionData)
_readSessionSnapshot s = readTVarIO s.sessionsVar
