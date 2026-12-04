{-# LANGUAGE DerivingVia #-}

module Domain.Posts (
  PostId (..),
  UserId (..),
  TeamSlug (..),
  PostTitle,
  TitleError (..),
  maxPostTitleLength,
  mkPostTitle,
  unPostTitle,
  PostStatus (..),
  DomainPost (..),
  PublishError (..),
  applyPostEdits,
  publishPost,
  ExternalPermalink (..),
  externalPermalinkMeta,
  externalPermalinkContract,
  postIdContract,
  userIdContract,
  teamSlugContract,
  postStatusContract,
) where

import Data.Aeson (FromJSON, ToJSON, Value (..), withText)
import Data.Int (Int64)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime)
import Laravel.Contract (
  HasContract (..),
  ManualContractMeta (..),
  ValueContract,
  ViaContract (..),
  emptyVariant,
  idContract,
  manualOverrideContract,
  reqField,
  rfc3339UtcContract,
  taggedSumContract,
  variant,
 )
import Laravel.Routing (HasParamTsType (..))
import Text.Read (readMaybe)
import Web.HttpApiData (FromHttpApiData, ToHttpApiData)

newtype PostId = PostId {unPostId :: Int64}
  deriving stock (Eq, Ord, Show)
  deriving newtype (FromHttpApiData, ToHttpApiData)
  deriving (ToJSON, FromJSON) via (ViaContract PostId)

instance HasParamTsType PostId where
  paramHaskellType _ = "PostId"
  paramTsType _ = "PostId"

postIdContract :: ValueContract PostId
postIdContract =
  idContract
    "PostId"
    (\(PostId n) -> T.pack (show n))
    ( \t ->
        case readMaybe @Int64 (T.unpack t) of
          Just n | T.pack (show n) == t -> Right (PostId n)
          _ -> Left ("Invalid PostId string: " <> t)
    )

instance HasContract PostId where
  contract = postIdContract

newtype UserId = UserId {unUserId :: Int64}
  deriving stock (Eq, Ord, Show)
  deriving newtype (FromHttpApiData, ToHttpApiData)
  deriving (ToJSON, FromJSON) via (ViaContract UserId)

instance HasParamTsType UserId where
  paramHaskellType _ = "UserId"
  paramTsType _ = "UserId"

userIdContract :: ValueContract UserId
userIdContract =
  idContract
    "UserId"
    (\(UserId n) -> T.pack (show n))
    ( \t ->
        case readMaybe @Int64 (T.unpack t) of
          Just n | T.pack (show n) == t -> Right (UserId n)
          _ -> Left ("Invalid UserId string: " <> t)
    )

instance HasContract UserId where
  contract = userIdContract

newtype TeamSlug = TeamSlug {unTeamSlug :: Text}
  deriving stock (Eq, Ord, Show)
  deriving newtype (FromHttpApiData, ToHttpApiData)
  deriving (ToJSON, FromJSON) via (ViaContract TeamSlug)

instance HasParamTsType TeamSlug where
  paramHaskellType _ = "TeamSlug"
  paramTsType _ = "TeamSlug"

teamSlugContract :: ValueContract TeamSlug
teamSlugContract =
  idContract
    "TeamSlug"
    (.unTeamSlug)
    ( \t ->
        if T.null (T.strip t)
          then Left "TeamSlug cannot be blank."
          else Right (TeamSlug t)
    )

instance HasContract TeamSlug where
  contract = teamSlugContract

newtype PostTitle = PostTitle Text
  deriving stock (Eq, Ord, Show)

unPostTitle :: PostTitle -> Text
unPostTitle (PostTitle t) = t

data TitleError
  = TitleBlank
  | TitleTooLong !Int
  deriving stock (Eq, Show)

maxPostTitleLength :: Int
maxPostTitleLength = 140

mkPostTitle :: Text -> Either TitleError PostTitle
mkPostTitle raw =
  let trimmed = T.strip raw
      len = T.length trimmed
   in if T.null trimmed
        then Left TitleBlank
        else
          if len > maxPostTitleLength
            then Left (TitleTooLong len)
            else Right (PostTitle trimmed)

data PostStatus
  = Draft
  | Scheduled !UTCTime
  | Published !UTCTime !UserId
  deriving stock (Eq, Show)
  deriving (ToJSON, FromJSON) via (ViaContract PostStatus)

postStatusContract :: ValueContract PostStatus
postStatusContract =
  taggedSumContract
    "PostStatus"
    "tag"
    [ emptyVariant "Draft" Draft (\s -> case s of Draft -> True; _ -> False)
    , variant
        "Scheduled"
        (\s -> case s of Scheduled ts -> Just ts; _ -> Nothing)
        Scheduled
        (reqField "scheduledFor" id rfc3339UtcContract)
    , variant
        "Published"
        (\s -> case s of Published ts rev -> Just (ts, rev); _ -> Nothing)
        (uncurry Published)
        ( (,)
            <$> reqField "publishedAt" fst rfc3339UtcContract
            <*> reqField "reviewerId" snd userIdContract
        )
    ]

instance HasContract PostStatus where
  contract = postStatusContract

data DomainPost = DomainPost
  { postId :: !PostId
  , authorId :: !UserId
  , title :: !PostTitle
  , subtitle :: !(Maybe Text)
  , body :: !Text
  , status :: !PostStatus
  }
  deriving stock (Eq, Show)

data PublishError
  = AlreadyPublished !UTCTime
  | EmptyBodyCannotPublish
  deriving stock (Eq, Show)

applyPostEdits :: PostTitle -> Maybe Text -> Text -> DomainPost -> DomainPost
applyPostEdits newTitle newSubtitle newBody post =
  post {title = newTitle, subtitle = newSubtitle, body = newBody}

publishPost :: UserId -> UTCTime -> DomainPost -> Either PublishError DomainPost
publishPost reviewerId publishedAt post =
  case post.status of
    Published existingAt _ ->
      Left (AlreadyPublished existingAt)
    _
      | T.null (T.strip post.body) ->
          Left EmptyBodyCannotPublish
      | otherwise ->
          Right post {status = Published publishedAt reviewerId}

newtype ExternalPermalink = ExternalPermalink {unExternalPermalink :: Text}
  deriving stock (Eq, Show)
  deriving (ToJSON, FromJSON) via (ViaContract ExternalPermalink)

externalPermalinkMeta :: ManualContractMeta ExternalPermalink
externalPermalinkMeta =
  ManualContractMeta
    { tsTypeName = "ExternalPermalink"
    , tsDefinition = "`https://${string}`"
    , encodeManual = String . (.unExternalPermalink)
    , decodeManual = withText "ExternalPermalink" $ \t ->
        if "https://" `T.isPrefixOf` t && T.length t > 8
          then pure (ExternalPermalink t)
          else fail ("ExternalPermalink must start with https://, got: " <> T.unpack t)
    , fixtureRelPath = "test/Fixtures/Contracts/ExternalPermalink.json"
    , goldenSamples = [ExternalPermalink "https://example.test/posts/starter"]
    }

externalPermalinkContract :: ValueContract ExternalPermalink
externalPermalinkContract = manualOverrideContract externalPermalinkMeta

instance HasContract ExternalPermalink where
  contract = externalPermalinkContract
