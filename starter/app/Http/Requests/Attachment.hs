{-# LANGUAGE DerivingVia #-}

module Http.Requests.Attachment (
  AttachmentId (..),
  attachmentIdContract,
  AttachmentDto (..),
  toAttachmentDto,
) where

import Data.Aeson (FromJSON, ToJSON)
import Data.Int (Int64)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime)
import Domain.Posts (PostId (..), postIdContract)
import Haskavel.Contract (
  HasContract (..),
  ValueContract,
  ViaContract (..),
  idContract,
  int64DecimalContract,
  objectContract,
  reqField,
  rfc3339UtcContract,
  textContract,
 )
import Haskavel.Routing (HasParamTsType (..))
import Text.Read (readMaybe)
import Web.HttpApiData (FromHttpApiData, ToHttpApiData)

newtype AttachmentId = AttachmentId {unAttachmentId :: Int64}
  deriving stock (Eq, Ord, Show)
  deriving newtype (FromHttpApiData, ToHttpApiData)
  deriving (ToJSON, FromJSON) via (ViaContract AttachmentId)

instance HasParamTsType AttachmentId where
  paramHaskellType _ = "AttachmentId"
  paramTsType _ = "AttachmentId"

attachmentIdContract :: ValueContract AttachmentId
attachmentIdContract =
  idContract
    "AttachmentId"
    (\(AttachmentId n) -> T.pack (show n))
    ( \t ->
        case readMaybe @Int64 (T.unpack t) of
          Just n | T.pack (show n) == t -> Right (AttachmentId n)
          _ -> Left ("Invalid AttachmentId string: " <> t)
    )

instance HasContract AttachmentId where
  contract = attachmentIdContract

{- | Public attachment representation safe for Inertia props, HTML views, and JSON.
Does not include objectKey, local filesystem paths, temp paths, or storage credentials.
-}
data AttachmentDto = AttachmentDto
  { id :: !AttachmentId
  , postId :: !PostId
  , originalFilename :: !Text
  , contentType :: !Text
  , byteSize :: !Int64
  , downloadUrl :: !Text
  , createdAt :: !UTCTime
  }
  deriving stock (Eq, Show)
  deriving (ToJSON, FromJSON) via (ViaContract AttachmentDto)

instance HasContract AttachmentDto where
  contract =
    objectContract "AttachmentDto" $
      AttachmentDto
        <$> reqField "id" (.id) attachmentIdContract
        <*> reqField "postId" (.postId) postIdContract
        <*> reqField "originalFilename" (.originalFilename) textContract
        <*> reqField "contentType" (.contentType) textContract
        <*> reqField "byteSize" (.byteSize) int64DecimalContract
        <*> reqField "downloadUrl" (.downloadUrl) textContract
        <*> reqField "createdAt" (.createdAt) rfc3339UtcContract

toAttachmentDto ::
  AttachmentId ->
  PostId ->
  Text ->
  Text ->
  Int64 ->
  Text ->
  UTCTime ->
  AttachmentDto
toAttachmentDto attId pid origName mime sz dlUrl created =
  AttachmentDto
    { id = attId
    , postId = pid
    , originalFilename = origName
    , contentType = mime
    , byteSize = sz
    , downloadUrl = dlUrl
    , createdAt = created
    }
