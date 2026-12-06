module Snippet_hs_01_appm_txm where

import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (asks)
import Data.Int (Int64)
import Data.Text (Text)
import Data.Time (UTCTime)
import Database.Persist.Sql (SqlPersistT)
import Haskavel.Core.App (AppEnv (..), AppM)
import Haskavel.Data (runSql, transaction)
import Haskavel.Services (Clock (..))

newtype UserId = UserId Int64
newtype PostId = PostId Int64
data DomainPost = DomainPost
newtype PublishError = PublishError Text

loadDomainPost :: PostId -> SqlPersistT IO (Maybe DomainPost)
loadDomainPost _ = pure (Just DomainPost)

publishPost :: UserId -> UTCTime -> DomainPost -> Either PublishError DomainPost
publishPost _ _ post = Right post

persistPublishedState :: DomainPost -> SqlPersistT IO ()
persistPublishedState _ = pure ()

-- @SNIPPET_BODY@
