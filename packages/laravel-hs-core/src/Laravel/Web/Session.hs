module Laravel.Web.Session (
  SessionId (..),
  FlashBag (..),
  emptyFlashBag,
  SessionHandle (..),
  SessionStore (..),
) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)

newtype SessionId = SessionId {unSessionId :: Text}
  deriving stock (Eq, Ord, Show)

data FlashBag = FlashBag
  { flashErrors :: !(Map Text [Text])
  , flashNotice :: !(Maybe Text)
  }
  deriving stock (Eq, Show)

emptyFlashBag :: FlashBag
emptyFlashBag =
  FlashBag
    { flashErrors = Map.empty
    , flashNotice = Nothing
    }

data SessionHandle = SessionHandle
  { sessionId :: !SessionId
  , sessionCsrfToken :: !Text
  , sessionFlash :: !FlashBag
  }
  deriving stock (Eq, Show)

data SessionStore = SessionStore
  { loadSession :: SessionId -> IO (Maybe SessionHandle)
  , saveSession :: SessionHandle -> IO ()
  , destroySession :: SessionId -> IO ()
  }
