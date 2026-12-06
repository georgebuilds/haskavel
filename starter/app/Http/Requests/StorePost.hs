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
  decodeHtmlPatchText,
  decodeHtmlPatchDay,
  decodeCreatePostForm,
  decodeAndValidateCreatePostForm,
  decodeUpdatePostForm,
  decodeAndValidateUpdatePostForm,
  updateInputToOldInput,
  starterExtraDecls,
  starterManualContracts,
) where

import Control.Applicative ((<|>))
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
import Data.Time.Format.ISO8601 (iso8601ParseM, iso8601Show)
import Domain.Posts (
  DomainPost (..),
  ExternalPermalink (..),
  PostId,
  PostStatus (..),
  PostSubtitle,
  PostTitle,
  TeamSlug,
  UserId,
  ValidatedPostPatch (..),
  WordBudget,
  externalPermalinkMeta,
  formatSlugError,
  formatSubtitleError,
  formatTitleError,
  formatVersionError,
  formatWordBudgetError,
  mkExpectedVersion,
  mkPostSlug,
  mkPostSubtitle,
  mkPostTitle,
  mkWordBudget,
  postIdContract,
  postStatusContract,
  unPostSlug,
  unPostSubtitle,
  unPostTitle,
  unWordBudget,
  userIdContract,
 )
import Haskavel.Contract (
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
import Haskavel.Validation (
  FieldErrors,
  Validation (..),
  failField,
  fromEitherField,
  validatePatch,
 )
import Http.Requests.Attachment (AttachmentDto, AttachmentId)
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
  , slug :: !Text
  , title :: !Text
  , subtitle :: !(Maybe Text)
  , embargoDate :: !(Maybe Day)
  , body :: !Text
  , status :: !PostStatus
  , wordBudget :: !Int64
  , version :: !Int64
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
        <*> reqField "slug" (.slug) textContract
        <*> reqField "title" (.title) textContract
        <*> nullableField "subtitle" (.subtitle) textContract
        <*> nullableField "embargoDate" (.embargoDate) isoDateContract
        <*> reqField "body" (.body) textContract
        <*> reqField "status" (.status) postStatusContract
        <*> reqField "wordBudget" (.wordBudget) int64DecimalContract
        <*> reqField "version" (.version) int64DecimalContract
        <*> reqField "updatedAt" (.updatedAt) rfc3339UtcContract

data PostsIndexItemDto = PostsIndexItemDto
  { id :: !PostId
  , slug :: !Text
  , title :: !Text
  , subtitle :: !(Maybe Text)
  , authorName :: !Text
  , status :: !PostStatus
  , wordBudget :: !Int64
  , version :: !Int64
  , updatedAt :: !UTCTime
  }
  deriving stock (Eq, Show)
  deriving (ToJSON, FromJSON) via (ViaContract PostsIndexItemDto)

instance HasContract PostsIndexItemDto where
  contract =
    objectContract "PostsIndexItemDto" $
      PostsIndexItemDto
        <$> reqField "id" (.id) postIdContract
        <*> reqField "slug" (.slug) textContract
        <*> reqField "title" (.title) textContract
        <*> nullableField "subtitle" (.subtitle) textContract
        <*> reqField "authorName" (.authorName) textContract
        <*> reqField "status" (.status) postStatusContract
        <*> reqField "wordBudget" (.wordBudget) int64DecimalContract
        <*> reqField "version" (.version) int64DecimalContract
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
  , attachments :: ![AttachmentDto]
  , attachmentUploadUrl :: !Text
  , maxAttachmentBytes :: !Int64
  , allowedAttachmentMimes :: ![Text]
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
        <*> reqField "attachments" (.attachments) (listContract contract)
        <*> reqField "attachmentUploadUrl" (.attachmentUploadUrl) textContract
        <*> reqField "maxAttachmentBytes" (.maxAttachmentBytes) int64DecimalContract
        <*> reqField "allowedAttachmentMimes" (.allowedAttachmentMimes) (listContract textContract)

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
  , validSubtitle :: !(Maybe PostSubtitle)
  , validEmbargoDate :: !(Maybe Day)
  , validBody :: !Text
  , validWordBudget :: !WordBudget
  }
  deriving stock (Eq, Show)

data UpdatePostInput = UpdatePostInput
  { slug :: !Text
  , title :: !Text
  , subtitle :: !(Patch Text)
  , embargoDate :: !(Patch Day)
  , status :: !PostStatus
  , wordBudget :: !Int64
  , expectedVersion :: !Int64
  , body :: !(Patch Text)
  }
  deriving stock (Eq, Show)
  deriving (ToJSON, FromJSON) via (ViaContract UpdatePostInput)

instance HasContract UpdatePostInput where
  contract =
    objectContract "UpdatePostInput" $
      UpdatePostInput
        <$> reqField "slug" (.slug) textContract
        <*> reqField "title" (.title) textContract
        <*> patchField "subtitle" (.subtitle) textContract
        <*> patchField "embargoDate" (.embargoDate) isoDateContract
        <*> reqField "status" (.status) postStatusContract
        <*> reqField "wordBudget" (.wordBudget) int64DecimalContract
        <*> reqField "expectedVersion" (.expectedVersion) int64DecimalContract
        <*> patchField "body" (.body) textContract

toPostDto :: DomainPost -> PostDto
toPostDto p =
  PostDto
    { id = p.postId
    , authorId = p.authorId
    , slug = unPostSlug p.slug
    , title = unPostTitle p.title
    , subtitle = fmap unPostSubtitle p.subtitle
    , embargoDate = p.embargoDate
    , body = p.body
    , status = p.status
    , wordBudget = unWordBudget p.wordBudget
    , version = p.version
    , updatedAt = p.updatedAt
    }

validateOptionalSubtitle :: Maybe Text -> Validation FieldErrors (Maybe PostSubtitle)
validateOptionalSubtitle mRaw =
  case fmap T.strip mRaw of
    Nothing -> VSuccess Nothing
    Just trimmed
      | T.null trimmed -> VSuccess Nothing
      | otherwise -> Just <$> fromEitherField "subtitle" formatSubtitleError (mkPostSubtitle trimmed)

validateCreatePost :: CreatePostInput -> Validation FieldErrors ValidatedCreatePost
validateCreatePost inp =
  ValidatedCreatePost
    <$> fromEitherField "title" formatTitleError (mkPostTitle inp.title)
    <*> validateOptionalSubtitle inp.subtitle
    <*> VSuccess inp.embargoDate
    <*> VSuccess inp.body
    <*> fromEitherField "wordBudget" formatWordBudgetError (mkWordBudget inp.wordBudget)

{- | Pure applicative validator: accumulates errors across slug, title, subtitle,
wordBudget, and expectedVersion in a single pass.
-}
validateUpdatePost :: UpdatePostInput -> Validation FieldErrors ValidatedPostPatch
validateUpdatePost inp =
  ValidatedPostPatch
    <$> fromEitherField "slug" formatSlugError (mkPostSlug inp.slug)
    <*> fromEitherField "title" formatTitleError (mkPostTitle inp.title)
    <*> validatePatch
      "subtitle"
      (fromEitherField "subtitle" formatSubtitleError . mkPostSubtitle)
      inp.subtitle
    <*> VSuccess inp.embargoDate
    <*> VSuccess inp.status
    <*> fromEitherField "wordBudget" formatWordBudgetError (mkWordBudget inp.wordBudget)
    <*> fromEitherField "expectedVersion" formatVersionError (mkExpectedVersion inp.expectedVersion)
    <*> VSuccess inp.body

parseUrlEncodedForm :: LazyByteString -> Map Text Text
parseUrlEncodedForm raw =
  Map.fromList
    [ (TE.decodeUtf8Lenient k, TE.decodeUtf8Lenient v)
    | (k, v) <- parseSimpleQuery (LBS.toStrict raw)
    ]

parseOptionalIsoDay :: Text -> Validation FieldErrors (Maybe Day)
parseOptionalIsoDay raw =
  let trimmed = T.strip raw
   in if T.null trimmed
        then VSuccess Nothing
        else case iso8601ParseM (T.unpack trimmed) of
          Just d -> VSuccess (Just d)
          Nothing -> failField "embargoDate" "Embargo date must use YYYY-MM-DD format."

parseWordBudgetText :: Text -> Validation FieldErrors Int64
parseWordBudgetText raw =
  let trimmed = T.strip raw
   in case readMaybe @Int64 (T.unpack trimmed) of
        Just n -> VSuccess n
        Nothing -> failField "wordBudget" "Word budget must be a valid integer."

parseExpectedVersionText :: Text -> Validation FieldErrors Int64
parseExpectedVersionText raw =
  let trimmed = T.strip raw
   in case readMaybe @Int64 (T.unpack trimmed) of
        Just n -> VSuccess n
        Nothing -> failField "expectedVersion" "Expected version must be a valid integer."

isClearFlag :: Maybe Text -> Bool
isClearFlag mFlag =
  case fmap (T.toLower . T.strip) mFlag of
    Just "1" -> True
    Just "true" -> True
    Just "on" -> True
    _ -> False

{- | Decodes Server HTML urlencoded form fields into Patch values using explicit
checkbox sentinels and hidden initial baselines:
  * clear_<field> == "1" | "true" | "on" -> Clear
  * submitted == _initial_<field>        -> Keep
  * otherwise                            -> Set submitted
-}
decodeHtmlPatchText ::
  Map Text Text ->
  Text ->
  Patch Text
decodeHtmlPatchText params name =
  let clearFlag = Map.lookup ("clear_" <> name) params
      submitted = fromMaybe "" (Map.lookup name params)
      initialVal = fromMaybe "" (Map.lookup ("_initial_" <> name) params)
   in if isClearFlag clearFlag
        then Clear
        else
          if submitted == initialVal
            then Keep
            else Set submitted

-- | Decodes Server HTML ISO date patch fields using clear checkbox and initial baseline.
decodeHtmlPatchDay ::
  Map Text Text ->
  Text ->
  Text ->
  Validation FieldErrors (Patch Day)
decodeHtmlPatchDay params fieldName sentinelKey =
  let clearFlag =
        Map.lookup ("clear_" <> sentinelKey) params
          <|> Map.lookup ("clear_" <> fieldName) params
      submitted = T.strip (fromMaybe "" (Map.lookup fieldName params))
      initialVal =
        T.strip $
          fromMaybe
            ""
            ( Map.lookup ("_initial_" <> sentinelKey) params
                <|> Map.lookup ("_initial_" <> fieldName) params
            )
   in if isClearFlag clearFlag
        then VSuccess Clear
        else
          if submitted == initialVal
            then VSuccess Keep
            else
              if T.null submitted
                then VSuccess Clear
                else case iso8601ParseM (T.unpack submitted) of
                  Just d -> VSuccess (Set d)
                  Nothing -> failField fieldName "Embargo date must use YYYY-MM-DD format."

decodeCreatePostForm :: Map Text Text -> Validation FieldErrors CreatePostInput
decodeCreatePostForm form =
  let rawTitle = fromMaybe "" (Map.lookup "title" form)
      rawSubtitle = fromMaybe "" (Map.lookup "subtitle" form)
      rawEmbargo = fromMaybe "" (Map.lookup "embargoDate" form)
      rawBudget = fromMaybe "" (Map.lookup "wordBudget" form)
      rawBody = fromMaybe "" (Map.lookup "body" form)
   in CreatePostInput
        <$> VSuccess rawTitle
        <*> VSuccess (let t = T.strip rawSubtitle in if T.null t then Nothing else Just t)
        <*> parseOptionalIsoDay rawEmbargo
        <*> VSuccess rawBody
        <*> parseWordBudgetText rawBudget

decodeAndValidateCreatePostForm :: Map Text Text -> Validation FieldErrors ValidatedCreatePost
decodeAndValidateCreatePostForm form =
  let rawTitle = fromMaybe "" (Map.lookup "title" form)
      rawSubtitle = Map.lookup "subtitle" form
      rawEmbargo = fromMaybe "" (Map.lookup "embargoDate" form)
      rawBudget = fromMaybe "" (Map.lookup "wordBudget" form)
      rawBody = fromMaybe "" (Map.lookup "body" form)
      budgetVal =
        case parseWordBudgetText rawBudget of
          VFailure fe -> VFailure fe
          VSuccess n -> fromEitherField "wordBudget" formatWordBudgetError (mkWordBudget n)
   in ValidatedCreatePost
        <$> fromEitherField "title" formatTitleError (mkPostTitle rawTitle)
        <*> validateOptionalSubtitle rawSubtitle
        <*> parseOptionalIsoDay rawEmbargo
        <*> VSuccess rawBody
        <*> budgetVal

decodeBodyPatch :: Map Text Text -> Patch Text
decodeBodyPatch form =
  case Map.lookup "body" form of
    Nothing -> Keep
    Just b ->
      case Map.lookup "_initial_body" form of
        Just initB | initB == b -> Keep
        _ -> Set b

decodeUpdatePostForm :: PostStatus -> Map Text Text -> Validation FieldErrors UpdatePostInput
decodeUpdatePostForm currentStatus form =
  let rawSlug = fromMaybe "" (Map.lookup "slug" form)
      rawTitle = fromMaybe "" (Map.lookup "title" form)
      rawBudget = fromMaybe "" (Map.lookup "wordBudget" form)
      rawVersion =
        fromMaybe "" (Map.lookup "expected_version" form <|> Map.lookup "expectedVersion" form)
      subtitlePatch = decodeHtmlPatchText form "subtitle"
      embargoCheck = decodeHtmlPatchDay form "embargoDate" "embargo_date"
      bodyPatch = decodeBodyPatch form
   in UpdatePostInput
        <$> VSuccess rawSlug
        <*> VSuccess rawTitle
        <*> VSuccess subtitlePatch
        <*> embargoCheck
        <*> VSuccess currentStatus
        <*> parseWordBudgetText rawBudget
        <*> parseExpectedVersionText rawVersion
        <*> VSuccess bodyPatch

decodeAndValidateUpdatePostForm ::
  PostStatus ->
  Map Text Text ->
  Validation FieldErrors ValidatedPostPatch
decodeAndValidateUpdatePostForm currentStatus form =
  let rawSlug = fromMaybe "" (Map.lookup "slug" form)
      rawTitle = fromMaybe "" (Map.lookup "title" form)
      rawBudget = fromMaybe "" (Map.lookup "wordBudget" form)
      rawVersion =
        fromMaybe "" (Map.lookup "expected_version" form <|> Map.lookup "expectedVersion" form)
      subtitlePatch = decodeHtmlPatchText form "subtitle"
      embargoCheck = decodeHtmlPatchDay form "embargoDate" "embargo_date"
      bodyPatch = decodeBodyPatch form
      budgetVal =
        case parseWordBudgetText rawBudget of
          VFailure fe -> VFailure fe
          VSuccess n -> fromEitherField "wordBudget" formatWordBudgetError (mkWordBudget n)
      versionVal =
        case parseExpectedVersionText rawVersion of
          VFailure fe -> VFailure fe
          VSuccess v -> fromEitherField "expectedVersion" formatVersionError (mkExpectedVersion v)
   in ValidatedPostPatch
        <$> fromEitherField "slug" formatSlugError (mkPostSlug rawSlug)
        <*> fromEitherField "title" formatTitleError (mkPostTitle rawTitle)
        <*> validatePatch
          "subtitle"
          (fromEitherField "subtitle" formatSubtitleError . mkPostSubtitle)
          subtitlePatch
        <*> embargoCheck
        <*> VSuccess currentStatus
        <*> budgetVal
        <*> versionVal
        <*> VSuccess bodyPatch

-- | Converts an UpdatePostInput into a flat Map suitable for flashOldInput (secret-stripped in Session).
updateInputToOldInput :: UpdatePostInput -> Map Text Text
updateInputToOldInput inp =
  Map.fromList $
    [ ("slug", inp.slug)
    , ("title", inp.title)
    , ("wordBudget", T.pack (show inp.wordBudget))
    , ("expectedVersion", T.pack (show inp.expectedVersion))
    ]
      <> patchEntry "subtitle" id inp.subtitle
      <> patchEntry "embargoDate" (T.pack . iso8601Show) inp.embargoDate
      <> patchEntry "body" id inp.body
  where
    patchEntry _ _ Keep = []
    patchEntry k _ Clear = [(k, "")]
    patchEntry k renderVal (Set v) = [(k, renderVal v)]

-- | Additional non-page contract declarations emitted alongside PageRegistry declarations.
starterExtraDecls :: [TsDecl]
starterExtraDecls =
  concat
    [ contractDeclsOf (Proxy @TeamSlug)
    , contractDeclsOf (Proxy @AttachmentId)
    , contractDeclsOf (Proxy @AttachmentDto)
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
