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
  formatTitleError,
  PostSlug,
  SlugError (..),
  minPostSlugLength,
  maxPostSlugLength,
  mkPostSlug,
  unPostSlug,
  formatSlugError,
  PostSubtitle,
  SubtitleError (..),
  maxPostSubtitleLength,
  mkPostSubtitle,
  unPostSubtitle,
  formatSubtitleError,
  WordBudget,
  WordBudgetError (..),
  minWordBudget,
  maxWordBudget,
  mkWordBudget,
  unWordBudget,
  formatWordBudgetError,
  ExpectedVersion,
  VersionError (..),
  mkExpectedVersion,
  unExpectedVersion,
  formatVersionError,
  PostStatus (..),
  DomainPost (..),
  ValidatedPostPatch (..),
  PublishError (..),
  postSlugUniqueRule,
  postSlugUniqueRules,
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
import Data.Char (isAsciiLower, isDigit, ord)
import Data.Int (Int64)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (Day, UTCTime)
import Haskavel.Contract (
  HasContract (..),
  ManualContractMeta (..),
  Patch (..),
  ValueContract,
  ViaContract (..),
  emptyVariant,
  idContract,
  manualOverrideContract,
  nullableField,
  reqField,
  rfc3339UtcContract,
  taggedSumContract,
  variant,
 )
import Haskavel.Routing (HasParamTsType (..))
import Haskavel.Validation (ConstraintRule, uniqueConstraintRule)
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

isAsciiControlChar :: Char -> Bool
isAsciiControlChar c =
  let code = ord c
   in code <= 0x1F || code == 0x7F

-- * Opaque PostTitle

newtype PostTitle = PostTitle Text
  deriving stock (Eq, Ord, Show)

unPostTitle :: PostTitle -> Text
unPostTitle (PostTitle t) = t

data TitleError
  = TitleBlank
  | TitleTooLong !Int
  | TitleContainsControlChars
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
          if T.any isAsciiControlChar trimmed
            then Left TitleContainsControlChars
            else
              if len > maxPostTitleLength
                then Left (TitleTooLong len)
                else Right (PostTitle trimmed)

formatTitleError :: TitleError -> Text
formatTitleError TitleBlank = "Title cannot be blank."
formatTitleError (TitleTooLong n) =
  "Title length ("
    <> T.pack (show n)
    <> ") exceeds maximum of "
    <> T.pack (show maxPostTitleLength)
    <> "."
formatTitleError TitleContainsControlChars =
  "Title must not contain ASCII control characters."

-- * Opaque PostSlug

newtype PostSlug = PostSlug Text
  deriving stock (Eq, Ord, Show)

unPostSlug :: PostSlug -> Text
unPostSlug (PostSlug t) = t

data SlugError
  = SlugBlank
  | SlugTooShort !Int
  | SlugTooLong !Int
  | SlugInvalidFormat
  deriving stock (Eq, Show)

minPostSlugLength :: Int
minPostSlugLength = 3

maxPostSlugLength :: Int
maxPostSlugLength = 120

mkPostSlug :: Text -> Either SlugError PostSlug
mkPostSlug raw =
  let normalized = T.toLower (T.strip raw)
      len = T.length normalized
      allowedChar c = isAsciiLower c || isDigit c || c == '-'
      edgesOk =
        not (T.isPrefixOf "-" normalized)
          && not (T.isSuffixOf "-" normalized)
          && not ("--" `T.isInfixOf` normalized)
   in if T.null normalized
        then Left SlugBlank
        else
          if len < minPostSlugLength
            then Left (SlugTooShort len)
            else
              if len > maxPostSlugLength
                then Left (SlugTooLong len)
                else
                  if T.all allowedChar normalized && edgesOk
                    then Right (PostSlug normalized)
                    else Left SlugInvalidFormat

formatSlugError :: SlugError -> Text
formatSlugError SlugBlank = "Slug cannot be blank."
formatSlugError (SlugTooShort n) =
  "Slug length ("
    <> T.pack (show n)
    <> ") is below minimum of "
    <> T.pack (show minPostSlugLength)
    <> "."
formatSlugError (SlugTooLong n) =
  "Slug length ("
    <> T.pack (show n)
    <> ") exceeds maximum of "
    <> T.pack (show maxPostSlugLength)
    <> "."
formatSlugError SlugInvalidFormat =
  "Slug may only contain lowercase letters, digits, and single hyphens."

-- * Opaque PostSubtitle

newtype PostSubtitle = PostSubtitle Text
  deriving stock (Eq, Ord, Show)

unPostSubtitle :: PostSubtitle -> Text
unPostSubtitle (PostSubtitle t) = t

data SubtitleError
  = SubtitleBlank
  | SubtitleTooLong !Int
  | SubtitleContainsControlChars
  deriving stock (Eq, Show)

maxPostSubtitleLength :: Int
maxPostSubtitleLength = 240

mkPostSubtitle :: Text -> Either SubtitleError PostSubtitle
mkPostSubtitle raw =
  let trimmed = T.strip raw
      len = T.length trimmed
   in if T.null trimmed
        then Left SubtitleBlank
        else
          if T.any isAsciiControlChar trimmed
            then Left SubtitleContainsControlChars
            else
              if len > maxPostSubtitleLength
                then Left (SubtitleTooLong len)
                else Right (PostSubtitle trimmed)

formatSubtitleError :: SubtitleError -> Text
formatSubtitleError SubtitleBlank = "Subtitle cannot be blank when set; clear it explicitly instead."
formatSubtitleError (SubtitleTooLong n) =
  "Subtitle length ("
    <> T.pack (show n)
    <> ") exceeds maximum of "
    <> T.pack (show maxPostSubtitleLength)
    <> "."
formatSubtitleError SubtitleContainsControlChars =
  "Subtitle must not contain ASCII control characters."

-- * Opaque WordBudget

newtype WordBudget = WordBudget Int64
  deriving stock (Eq, Ord, Show)

unWordBudget :: WordBudget -> Int64
unWordBudget (WordBudget n) = n

data WordBudgetError
  = WordBudgetNonPositive !Int64
  | WordBudgetTooLarge !Int64
  deriving stock (Eq, Show)

minWordBudget :: Int64
minWordBudget = 1

maxWordBudget :: Int64
maxWordBudget = 100000

mkWordBudget :: Int64 -> Either WordBudgetError WordBudget
mkWordBudget n
  | n < minWordBudget = Left (WordBudgetNonPositive n)
  | n > maxWordBudget = Left (WordBudgetTooLarge n)
  | otherwise = Right (WordBudget n)

formatWordBudgetError :: WordBudgetError -> Text
formatWordBudgetError (WordBudgetNonPositive _) = "Word budget must be positive."
formatWordBudgetError (WordBudgetTooLarge n) =
  "Word budget ("
    <> T.pack (show n)
    <> ") exceeds maximum of "
    <> T.pack (show maxWordBudget)
    <> "."

-- * Opaque ExpectedVersion

newtype ExpectedVersion = ExpectedVersion Int64
  deriving stock (Eq, Ord, Show)

unExpectedVersion :: ExpectedVersion -> Int64
unExpectedVersion (ExpectedVersion v) = v

data VersionError
  = VersionMustBePositive !Int64
  deriving stock (Eq, Show)

mkExpectedVersion :: Int64 -> Either VersionError ExpectedVersion
mkExpectedVersion v
  | v >= 1 = Right (ExpectedVersion v)
  | otherwise = Left (VersionMustBePositive v)

formatVersionError :: VersionError -> Text
formatVersionError (VersionMustBePositive v) =
  "Expected version (" <> T.pack (show v) <> ") must be at least 1."

-- * PostStatus and DomainPost

data PostStatus
  = Draft
  | Scheduled !UTCTime
  | Published !UTCTime !(Maybe UserId)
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
            <*> nullableField "reviewerId" snd userIdContract
        )
    ]

instance HasContract PostStatus where
  contract = postStatusContract

data DomainPost = DomainPost
  { postId :: !PostId
  , authorId :: !UserId
  , slug :: !PostSlug
  , title :: !PostTitle
  , subtitle :: !(Maybe PostSubtitle)
  , body :: !Text
  , status :: !PostStatus
  , embargoDate :: !(Maybe Day)
  , wordBudget :: !WordBudget
  , version :: !Int64
  , updatedAt :: !UTCTime
  }
  deriving stock (Eq, Show)

data ValidatedPostPatch = ValidatedPostPatch
  { validSlug :: !PostSlug
  , validTitle :: !PostTitle
  , validSubtitle :: !(Patch PostSubtitle)
  , validEmbargoDate :: !(Patch Day)
  , validWordBudget :: !WordBudget
  , validExpectedVersion :: !ExpectedVersion
  , validBody :: !(Patch Text)
  }
  deriving stock (Eq, Show)

data PublishError
  = AlreadyPublished !UTCTime
  | EmptyBodyCannotPublish
  deriving stock (Eq, Show)

postSlugUniqueRule :: ConstraintRule
postSlugUniqueRule =
  uniqueConstraintRule
    "uq_post_record_slug"
    "slug"
    "This slug is already in use. Choose a different URL slug."

postSlugUniqueRules :: [ConstraintRule]
postSlugUniqueRules =
  [ postSlugUniqueRule
  , uniqueConstraintRule
      "post_record.slug"
      "slug"
      "This slug is already in use. Choose a different URL slug."
  ]

applyPostEdits :: PostTitle -> Maybe PostSubtitle -> Text -> DomainPost -> DomainPost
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
          Right post {status = Published publishedAt (Just reviewerId)}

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
