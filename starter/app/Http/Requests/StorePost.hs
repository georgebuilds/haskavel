{-# LANGUAGE DerivingVia #-}

module Http.Requests.StorePost (
  ExternalPermalink (..),
  externalPermalinkMeta,
  PostAuthorDto (..),
  PaginationMetaDto (..),
  PostsIndexFiltersDto (..),
  PostDto (..),
  PostsIndexItemDto (..),
  PostsIndexProps (..),
  PostCreateProps (..),
  PostEditProps (..),
  InertiaErrorProps (..),
  CreatePostInput (..),
  ValidatedCreatePost (..),
  UpdatePostInput (..),
  ValidatedPostPatch (..),
  toPostDto,
  validateCreatePost,
  validateUpdatePost,
  parseUrlEncodedForm,
  decodeCreatePostForm,
  decodeUpdatePostForm,
  starterExtraDecls,
  starterManualContracts,
) where

import Data.Aeson (FromJSON, ToJSON)
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.Int (Int64)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (Day, UTCTime)
import Data.Time.Format.ISO8601 (iso8601ParseM)
import Domain.Posts (
  DomainPost (..),
  ExternalPermalink (..),
  PostId,
  PostStatus (..),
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
  boolContract,
  contractDeclsOf,
  int64DecimalContract,
  isoDateContract,
  listContract,
  nullableField,
  objectContract,
  patchField,
  reqField,
  rfc3339UtcContract,
  safeIntContract,
  textContract,
 )
import Network.HTTP.Types.URI (parseSimpleQuery)
import Text.Read (readMaybe)

data PostAuthorDto = PostAuthorDto
  { id :: !UserId
  , displayName :: !Text
  }
  deriving stock (Eq, Show)
  deriving (ToJSON, FromJSON) via (ViaContract PostAuthorDto)

instance HasContract PostAuthorDto where
  contract =
    objectContract "PostAuthorDto" $
      PostAuthorDto
        <$> reqField "id" (.id) userIdContract
        <*> reqField "displayName" (.displayName) textContract

data PaginationMetaDto = PaginationMetaDto
  { currentPage :: !Int
  , perPage :: !Int
  , totalCount :: !Int64
  , totalPages :: !Int
  , hasNextPage :: !Bool
  , hasPrevPage :: !Bool
  }
  deriving stock (Eq, Show)
  deriving (ToJSON, FromJSON) via (ViaContract PaginationMetaDto)

instance HasContract PaginationMetaDto where
  contract =
    objectContract "PaginationMetaDto" $
      PaginationMetaDto
        <$> reqField "currentPage" (.currentPage) safeIntContract
        <*> reqField "perPage" (.perPage) safeIntContract
        <*> reqField "totalCount" (.totalCount) int64DecimalContract
        <*> reqField "totalPages" (.totalPages) safeIntContract
        <*> reqField "hasNextPage" (.hasNextPage) boolContract
        <*> reqField "hasPrevPage" (.hasPrevPage) boolContract

newtype PostsIndexFiltersDto = PostsIndexFiltersDto
  { search :: Maybe Text
  }
  deriving stock (Eq, Show)
  deriving (ToJSON, FromJSON) via (ViaContract PostsIndexFiltersDto)

instance HasContract PostsIndexFiltersDto where
  contract =
    objectContract "PostsIndexFiltersDto" $
      PostsIndexFiltersDto
        <$> nullableField "search" (.search) textContract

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
  , subtitle :: !(Maybe Text)
  , authorName :: !Text
  , status :: !PostStatus
  , wordBudget :: !Int64
  , updatedAt :: !UTCTime
  }
  deriving stock (Eq, Show)
  deriving (ToJSON, FromJSON) via (ViaContract PostsIndexItemDto)

instance HasContract PostsIndexItemDto where
  contract =
    objectContract "PostsIndexItemDto" $
      PostsIndexItemDto
        <$> reqField "id" (.id) postIdContract
        <*> reqField "title" (.title) textContract
        <*> nullableField "subtitle" (.subtitle) textContract
        <*> reqField "authorName" (.authorName) textContract
        <*> reqField "status" (.status) postStatusContract
        <*> reqField "wordBudget" (.wordBudget) int64DecimalContract
        <*> reqField "updatedAt" (.updatedAt) rfc3339UtcContract

data PostsIndexProps = PostsIndexProps
  { posts :: ![PostsIndexItemDto]
  , pagination :: !PaginationMetaDto
  , filters :: !PostsIndexFiltersDto
  }
  deriving stock (Eq, Show)
  deriving (ToJSON, FromJSON) via (ViaContract PostsIndexProps)

instance HasContract PostsIndexProps where
  contract =
    objectContract "PostsIndexProps" $
      PostsIndexProps
        <$> reqField "posts" (.posts) (listContract contract)
        <*> reqField "pagination" (.pagination) contract
        <*> reqField "filters" (.filters) contract

data PostCreateProps = PostCreateProps
  { defaultWordBudget :: !Int64
  , defaultStatus :: !PostStatus
  }
  deriving stock (Eq, Show)
  deriving (ToJSON, FromJSON) via (ViaContract PostCreateProps)

instance HasContract PostCreateProps where
  contract =
    objectContract "PostCreateProps" $
      PostCreateProps
        <$> reqField "defaultWordBudget" (.defaultWordBudget) int64DecimalContract
        <*> reqField "defaultStatus" (.defaultStatus) postStatusContract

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

data InertiaErrorProps = InertiaErrorProps
  { status :: !Int
  , message :: !Text
  }
  deriving stock (Eq, Show)
  deriving (ToJSON, FromJSON) via (ViaContract InertiaErrorProps)

instance HasContract InertiaErrorProps where
  contract =
    objectContract "InertiaErrorProps" $
      InertiaErrorProps
        <$> reqField "status" (.status) safeIntContract
        <*> reqField "message" (.message) textContract

data CreatePostInput = CreatePostInput
  { title :: !Text
  , subtitle :: !(Maybe Text)
  , embargoDate :: !(Maybe Day)
  , body :: !Text
  , wordBudget :: !Int64
  }
  deriving stock (Eq, Show)
  deriving (ToJSON, FromJSON) via (ViaContract CreatePostInput)

instance HasContract CreatePostInput where
  contract =
    objectContract "CreatePostInput" $
      CreatePostInput
        <$> reqField "title" (.title) textContract
        <*> nullableField "subtitle" (.subtitle) textContract
        <*> nullableField "embargoDate" (.embargoDate) isoDateContract
        <*> reqField "body" (.body) textContract
        <*> reqField "wordBudget" (.wordBudget) int64DecimalContract

data ValidatedCreatePost = ValidatedCreatePost
  { validTitle :: !PostTitle
  , validSubtitle :: !(Maybe Text)
  , validEmbargoDate :: !(Maybe Day)
  , validBody :: !Text
  , validWordBudget :: !Int64
  }
  deriving stock (Eq, Show)

data UpdatePostInput = UpdatePostInput
  { title :: !Text
  , subtitle :: !(Patch Text)
  , embargoDate :: !(Patch Day)
  , status :: !PostStatus
  , wordBudget :: !Int64
  , body :: !(Patch Text)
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
        <*> patchField "body" (.body) textContract

data ValidatedPostPatch = ValidatedPostPatch
  { validTitle :: !PostTitle
  , validSubtitle :: !(Patch Text)
  , validEmbargoDate :: !(Patch Day)
  , validStatus :: !PostStatus
  , validWordBudget :: !Int64
  , validBody :: !(Patch Text)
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

validateTitleField :: Text -> Either (Text, Text) PostTitle
validateTitleField raw =
  case mkPostTitle raw of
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

validateBudgetField :: Int64 -> Either (Text, Text) Int64
validateBudgetField wb =
  if wb <= 0
    then Left ("wordBudget", "Word budget must be positive.")
    else Right wb

normalizeOptionalText :: Maybe Text -> Maybe Text
normalizeOptionalText mTxt =
  case fmap T.strip mTxt of
    Just t | not (T.null t) -> Just t
    _ -> Nothing

validateCreatePost :: CreatePostInput -> Either (Map Text Text) ValidatedCreatePost
validateCreatePost inp =
  let titleCheck = validateTitleField inp.title
      budgetCheck = validateBudgetField inp.wordBudget
      errs =
        Map.fromList $
          [e | Left e <- [titleCheck]] <> [e | Left e <- [budgetCheck]]
   in case (titleCheck, budgetCheck) of
        (Right vt, Right wb) ->
          Right
            ValidatedCreatePost
              { validTitle = vt
              , validSubtitle = normalizeOptionalText inp.subtitle
              , validEmbargoDate = inp.embargoDate
              , validBody = inp.body
              , validWordBudget = wb
              }
        _ -> Left errs

validateUpdatePost :: UpdatePostInput -> Either (Map Text Text) ValidatedPostPatch
validateUpdatePost inp =
  let titleCheck = validateTitleField inp.title
      budgetCheck = validateBudgetField inp.wordBudget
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
              , validBody = inp.body
              }
        _ -> Left errs

parseUrlEncodedForm :: LazyByteString -> Map Text Text
parseUrlEncodedForm raw =
  Map.fromList
    [ (TE.decodeUtf8Lenient k, TE.decodeUtf8Lenient v)
    | (k, v) <- parseSimpleQuery (LBS.toStrict raw)
    ]

parseOptionalIsoDay :: Text -> Either (Text, Text) (Maybe Day)
parseOptionalIsoDay raw =
  let trimmed = T.strip raw
   in if T.null trimmed
        then Right Nothing
        else case iso8601ParseM (T.unpack trimmed) of
          Just d -> Right (Just d)
          Nothing -> Left ("embargoDate", "Embargo date must use YYYY-MM-DD format.")

parseWordBudgetText :: Text -> Either (Text, Text) Int64
parseWordBudgetText raw =
  let trimmed = T.strip raw
   in case readMaybe @Int64 (T.unpack trimmed) of
        Just n -> validateBudgetField n
        Nothing -> Left ("wordBudget", "Word budget must be a valid integer.")

decodeCreatePostForm :: Map Text Text -> Either (Map Text Text) CreatePostInput
decodeCreatePostForm form =
  let rawTitle = fromMaybe "" (Map.lookup "title" form)
      rawSubtitle = fromMaybe "" (Map.lookup "subtitle" form)
      rawEmbargo = fromMaybe "" (Map.lookup "embargoDate" form)
      rawBudget = fromMaybe "" (Map.lookup "wordBudget" form)
      rawBody = fromMaybe "" (Map.lookup "body" form)
      titleCheck = validateTitleField rawTitle
      embargoCheck = parseOptionalIsoDay rawEmbargo
      budgetCheck = parseWordBudgetText rawBudget
      errs =
        Map.fromList $
          [e | Left e <- [titleCheck]]
            <> [e | Left e <- [embargoCheck]]
            <> [e | Left e <- [budgetCheck]]
   in case (titleCheck, embargoCheck, budgetCheck) of
        (Right _, Right mDay, Right wb) ->
          Right
            CreatePostInput
              { title = rawTitle
              , subtitle = normalizeOptionalText (Just rawSubtitle)
              , embargoDate = mDay
              , body = rawBody
              , wordBudget = wb
              }
        _ -> Left errs

decodeUpdatePostForm :: PostStatus -> Map Text Text -> Either (Map Text Text) UpdatePostInput
decodeUpdatePostForm currentStatus form =
  let rawTitle = fromMaybe "" (Map.lookup "title" form)
      rawSubtitle = Map.lookup "subtitle" form
      rawEmbargo = Map.lookup "embargoDate" form
      rawBudget = fromMaybe "" (Map.lookup "wordBudget" form)
      rawBody = Map.lookup "body" form
      titleCheck = validateTitleField rawTitle
      embargoCheck =
        case rawEmbargo of
          Nothing -> Right Keep
          Just txt ->
            case parseOptionalIsoDay txt of
              Left err -> Left err
              Right Nothing -> Right Clear
              Right (Just d) -> Right (Set d)
      budgetCheck = parseWordBudgetText rawBudget
      subtitlePatch =
        case rawSubtitle of
          Nothing -> Keep
          Just txt ->
            let trimmed = T.strip txt
             in if T.null trimmed then Clear else Set trimmed
      bodyPatch =
        case rawBody of
          Nothing -> Keep
          Just txt -> Set txt
      errs =
        Map.fromList $
          [e | Left e <- [titleCheck]]
            <> [e | Left e <- [embargoCheck]]
            <> [e | Left e <- [budgetCheck]]
   in case (titleCheck, embargoCheck, budgetCheck) of
        (Right _, Right embargoPatch, Right wb) ->
          Right
            UpdatePostInput
              { title = rawTitle
              , subtitle = subtitlePatch
              , embargoDate = embargoPatch
              , status = currentStatus
              , wordBudget = wb
              , body = bodyPatch
              }
        _ -> Left errs

-- | Additional non-page contract declarations emitted alongside PageRegistry declarations.
starterExtraDecls :: [TsDecl]
starterExtraDecls =
  concat
    [ contractDeclsOf (Proxy @TeamSlug)
    , contractDeclsOf (Proxy @PostAuthorDto)
    , contractDeclsOf (Proxy @PaginationMetaDto)
    , contractDeclsOf (Proxy @PostsIndexFiltersDto)
    , contractDeclsOf (Proxy @PostDto)
    , contractDeclsOf (Proxy @CreatePostInput)
    , contractDeclsOf (Proxy @UpdatePostInput)
    , contractDeclsOf (Proxy @InertiaErrorProps)
    , contractDeclsOf (Proxy @ExternalPermalink)
    ]

starterManualContracts :: [SomeManualContract]
starterManualContracts =
  [ SomeManualContract externalPermalinkMeta
  ]
