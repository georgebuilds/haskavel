{-# LANGUAGE DerivingVia #-}

module Http.Requests.StorePost
  ( ExternalPermalink (..)
  , externalPermalinkMeta
  , externalPermalinkContract
  , postIdContract
  , userIdContract
  , teamSlugContract
  , postStatusContract
  , PostDto (..)
  , PostsIndexItemDto (..)
  , PostsIndexProps (..)
  , PostEditProps (..)
  , UpdatePostInput (..)
  , ValidatedPostPatch (..)
  , toPostDto
  , domainPostToDto
  , validateUpdatePost
  , allContractDecls
  , inertiaPageContractNames
  ) where

import Data.Aeson (FromJSON, ToJSON, Value (..), withText)
import Data.Int (Int64)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Proxy (Proxy (..))
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (Day, UTCTime)
import Domain.Posts
  ( DomainPost (..)
  , PostId (..)
  , PostStatus (..)
  , PostTitle
  , TeamSlug (..)
  , TitleError (..)
  , UserId (..)
  , maxPostTitleLength
  , mkPostTitle
  , unPostTitle
  )
import Framework.Contract
  ( HasContract (..)
  , ManualContractMeta (..)
  , Patch (..)
  , TsDecl
  , ValueContract (..)
  , ViaContract (..)
  , contractDeclsOf
  , emptyVariant
  , idContract
  , int64DecimalContract
  , isoDateContract
  , listContract
  , manualOverrideContract
  , nullableField
  , objectContract
  , patchField
  , reqField
  , rfc3339UtcContract
  , taggedSumContract
  , textContract
  , variant
  )
import Text.Read (readMaybe)

postIdContract :: ValueContract PostId
postIdContract =
  idContract
    "PostId"
    (\(PostId n) -> T.pack (show n))
    ( \t ->
        case readMaybe @Int64 (T.unpack t) of
          Just n | T.pack (show n) == t -> Right (PostId n)
          _                             -> Left ("Invalid PostId string: " <> t)
    )

userIdContract :: ValueContract UserId
userIdContract =
  idContract
    "UserId"
    (\(UserId n) -> T.pack (show n))
    ( \t ->
        case readMaybe @Int64 (T.unpack t) of
          Just n | T.pack (show n) == t -> Right (UserId n)
          _                             -> Left ("Invalid UserId string: " <> t)
    )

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

newtype ExternalPermalink = ExternalPermalink { unExternalPermalink :: Text }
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
    , goldenSamples = [ExternalPermalink "https://example.test/posts/stage-0"]
    }

externalPermalinkContract :: ValueContract ExternalPermalink
externalPermalinkContract = manualOverrideContract externalPermalinkMeta

instance HasContract ExternalPermalink where
  contract = externalPermalinkContract

data PostDto = PostDto
  { id          :: PostId
  , authorId    :: UserId
  , title       :: Text
  , subtitle    :: Maybe Text
  , embargoDate :: Maybe Day
  , body        :: Text
  , status      :: PostStatus
  , wordBudget  :: Int64
  , updatedAt   :: UTCTime
  }
  deriving stock (Eq, Show)
  deriving (ToJSON, FromJSON) via (ViaContract PostDto)

instance HasContract PostDto where
  contract =
    objectContract "PostDto" $
      PostDto
        <$> reqField "id" (.id) postIdContract
        <*> reqField "authorId" (.authorId) userIdContract
        <*> reqField "title" (.title) textContract
        <*> nullableField "subtitle" (.subtitle) textContract
        <*> nullableField "embargoDate" (.embargoDate) isoDateContract
        <*> reqField "body" (.body) textContract
        <*> reqField "status" (.status) postStatusContract
        <*> reqField "wordBudget" (.wordBudget) int64DecimalContract
        <*> reqField "updatedAt" (.updatedAt) rfc3339UtcContract

data PostsIndexItemDto = PostsIndexItemDto
  { id    :: PostId
  , title :: Text
  }
  deriving stock (Eq, Show)
  deriving (ToJSON, FromJSON) via (ViaContract PostsIndexItemDto)

instance HasContract PostsIndexItemDto where
  contract =
    objectContract "PostsIndexItemDto" $
      PostsIndexItemDto
        <$> reqField "id" (.id) postIdContract
        <*> reqField "title" (.title) textContract

data PostsIndexProps = PostsIndexProps
  { posts :: [PostsIndexItemDto]
  }
  deriving stock (Eq, Show)
  deriving (ToJSON, FromJSON) via (ViaContract PostsIndexProps)

instance HasContract PostsIndexProps where
  contract =
    objectContract "PostsIndexProps" $
      PostsIndexProps
        <$> reqField "posts" (.posts) (listContract contract)

data PostEditProps = PostEditProps
  { post      :: PostDto
  , submitUrl :: Text
  , indexUrl  :: Text
  }
  deriving stock (Eq, Show)
  deriving (ToJSON, FromJSON) via (ViaContract PostEditProps)

instance HasContract PostEditProps where
  contract =
    objectContract "PostEditProps" $
      PostEditProps
        <$> reqField "post" (.post) contract
        <*> reqField "submitUrl" (.submitUrl) textContract
        <*> reqField "indexUrl" (.indexUrl) textContract

data UpdatePostInput = UpdatePostInput
  { title       :: Text
  , subtitle    :: Patch Text
  , embargoDate :: Patch Day
  , status      :: PostStatus
  , wordBudget  :: Int64
  }
  deriving stock (Eq, Show)
  deriving (ToJSON, FromJSON) via (ViaContract UpdatePostInput)

instance HasContract UpdatePostInput where
  contract =
    objectContract "UpdatePostInput" $
      UpdatePostInput
        <$> reqField "title" (.title) textContract
        <*> patchField "subtitle" (.subtitle) textContract
        <*> patchField "embargoDate" (.embargoDate) isoDateContract
        <*> reqField "status" (.status) postStatusContract
        <*> reqField "wordBudget" (.wordBudget) int64DecimalContract

data ValidatedPostPatch = ValidatedPostPatch
  { validTitle       :: PostTitle
  , validSubtitle    :: Patch Text
  , validEmbargoDate :: Patch Day
  , validStatus      :: PostStatus
  , validWordBudget  :: Int64
  }
  deriving stock (Eq, Show)

toPostDto :: DomainPost -> Maybe Day -> Int64 -> UTCTime -> PostDto
toPostDto p embargo budget updated =
  PostDto
    { id = p.postId
    , authorId = p.authorId
    , title = unPostTitle p.title
    , subtitle = p.subtitle
    , embargoDate = embargo
    , body = p.body
    , status = p.status
    , wordBudget = budget
    , updatedAt = updated
    }

domainPostToDto :: DomainPost -> Maybe Day -> Int64 -> UTCTime -> PostDto
domainPostToDto = toPostDto

validateUpdatePost :: UpdatePostInput -> Either (Map Text Text) ValidatedPostPatch
validateUpdatePost inp =
  let titleCheck =
        case mkPostTitle inp.title of
          Right t -> Right t
          Left TitleBlank -> Left ("title", "Title cannot be blank.")
          Left (TitleTooLong n) ->
            Left
              ( "title"
              , "Title length (" <> T.pack (show n) <> ") exceeds maximum of " <> T.pack (show maxPostTitleLength) <> "."
              )
      budgetCheck =
        if inp.wordBudget <= 0
          then Left ("wordBudget", "Word budget must be positive.")
          else Right inp.wordBudget
      errs =
        Map.fromList $
          [e | Left e <- [titleCheck]] <> [e | Left e <- [budgetCheck]]
   in case (titleCheck, budgetCheck) of
        (Right vt, Right wb) ->
          Right
            ValidatedPostPatch
              { validTitle = vt
              , validSubtitle = fmap T.strip inp.subtitle
              , validEmbargoDate = inp.embargoDate
              , validStatus = inp.status
              , validWordBudget = wb
              }
        _ -> Left errs

inertiaPageContractNames :: Set Text
inertiaPageContractNames = Set.fromList ["PostsIndexProps", "PostEditProps"]

allContractDecls :: [TsDecl]
allContractDecls =
  concat
    [ teamSlugContract.vcDecls
    , contractDeclsOf (Proxy @PostDto)
    , contractDeclsOf (Proxy @PostsIndexItemDto)
    , contractDeclsOf (Proxy @PostsIndexProps)
    , contractDeclsOf (Proxy @PostEditProps)
    , contractDeclsOf (Proxy @UpdatePostInput)
    , contractDeclsOf (Proxy @ExternalPermalink)
    ]
