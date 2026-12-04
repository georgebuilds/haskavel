{-# LANGUAGE DerivingVia #-}

module Http.Requests.StorePost (
  ExternalPermalink (..),
  externalPermalinkMeta,
  PostDto (..),
  PostsIndexItemDto (..),
  PostsIndexProps (..),
  PostEditProps (..),
  UpdatePostInput (..),
  ValidatedPostPatch (..),
  toPostDto,
  validateUpdatePost,
  starterExtraDecls,
  starterManualContracts,
) where

import Data.Aeson (FromJSON, ToJSON)
import Data.Int (Int64)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (Day, UTCTime)
import Domain.Posts (
  DomainPost (..),
  ExternalPermalink (..),
  PostId,
  PostStatus,
  PostTitle,
  TeamSlug,
  TitleError (..),
  UserId,
  externalPermalinkMeta,
  maxPostTitleLength,
  mkPostTitle,
  postIdContract,
  postStatusContract,
  unPostTitle,
  userIdContract,
 )
import Laravel.Contract (
  HasContract (..),
  Patch (..),
  SomeManualContract (..),
  TsDecl,
  ViaContract (..),
  contractDeclsOf,
  int64DecimalContract,
  isoDateContract,
  listContract,
  nullableField,
  objectContract,
  patchField,
  reqField,
  rfc3339UtcContract,
  textContract,
 )

data PostDto = PostDto
  { id :: !PostId
  , authorId :: !UserId
  , title :: !Text
  , subtitle :: !(Maybe Text)
  , embargoDate :: !(Maybe Day)
  , body :: !Text
  , status :: !PostStatus
  , wordBudget :: !Int64
  , updatedAt :: !UTCTime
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
  { id :: !PostId
  , title :: !Text
  }
  deriving stock (Eq, Show)
  deriving (ToJSON, FromJSON) via (ViaContract PostsIndexItemDto)

instance HasContract PostsIndexItemDto where
  contract =
    objectContract "PostsIndexItemDto" $
      PostsIndexItemDto
        <$> reqField "id" (.id) postIdContract
        <*> reqField "title" (.title) textContract

newtype PostsIndexProps = PostsIndexProps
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
  { post :: !PostDto
  , submitUrl :: !Text
  , indexUrl :: !Text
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
  { title :: !Text
  , subtitle :: !(Patch Text)
  , embargoDate :: !(Patch Day)
  , status :: !PostStatus
  , wordBudget :: !Int64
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
  { validTitle :: !PostTitle
  , validSubtitle :: !(Patch Text)
  , validEmbargoDate :: !(Patch Day)
  , validStatus :: !PostStatus
  , validWordBudget :: !Int64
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

validateUpdatePost :: UpdatePostInput -> Either (Map Text Text) ValidatedPostPatch
validateUpdatePost inp =
  let titleCheck =
        case mkPostTitle inp.title of
          Right t -> Right t
          Left TitleBlank -> Left ("title", "Title cannot be blank.")
          Left (TitleTooLong n) ->
            Left
              ( "title"
              , "Title length ("
                  <> T.pack (show n)
                  <> ") exceeds maximum of "
                  <> T.pack (show maxPostTitleLength)
                  <> "."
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

-- | Additional non-page contract declarations emitted alongside PageRegistry declarations.
starterExtraDecls :: [TsDecl]
starterExtraDecls =
  concat
    [ contractDeclsOf (Proxy @TeamSlug)
    , contractDeclsOf (Proxy @PostDto)
    , contractDeclsOf (Proxy @UpdatePostInput)
    , contractDeclsOf (Proxy @ExternalPermalink)
    ]

starterManualContracts :: [SomeManualContract]
starterManualContracts =
  [ SomeManualContract externalPermalinkMeta
  ]
