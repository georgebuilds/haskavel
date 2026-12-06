module Snippet_hs_03_validation_smart where

import Data.Int (Int64)
import Data.Text (Text)
import Data.Time (Day)
import Haskavel.Contract (Patch)
import Haskavel.Validation (FieldErrors, Validation (..), fromEitherField, validatePatch)

newtype PostSlug = PostSlug Text
newtype PostTitle = PostTitle Text
newtype PostSubtitle = PostSubtitle Text
newtype WordBudget = WordBudget Int64
newtype ExpectedVersion = ExpectedVersion Int64
data PostStatus = Draft

data UpdatePostInput = UpdatePostInput
  { slug :: !Text
  , title :: !Text
  , subtitle :: !(Patch Text)
  , embargoDate :: !(Patch Day)
  , status :: !PostStatus
  , wordBudget :: !Int64
  , expectedVersion :: !Int64
  , body :: !Text
  }

data ValidatedPostPatch = ValidatedPostPatch
  { slug :: !PostSlug
  , title :: !PostTitle
  , subtitle :: !(Patch PostSubtitle)
  , embargoDate :: !(Patch Day)
  , status :: !PostStatus
  , wordBudget :: !WordBudget
  , expectedVersion :: !ExpectedVersion
  , body :: !Text
  }

mkPostSlug :: Text -> Either Text PostSlug
mkPostSlug = Right . PostSlug

mkPostTitle :: Text -> Either Text PostTitle
mkPostTitle = Right . PostTitle

mkPostSubtitle :: Text -> Either Text PostSubtitle
mkPostSubtitle = Right . PostSubtitle

mkWordBudget :: Int64 -> Either Text WordBudget
mkWordBudget = Right . WordBudget

mkExpectedVersion :: Int64 -> Either Text ExpectedVersion
mkExpectedVersion = Right . ExpectedVersion

formatSlugError
  , formatTitleError
  , formatSubtitleError
  , formatWordBudgetError
  , formatVersionError ::
    Text -> Text
formatSlugError = id
formatTitleError = id
formatSubtitleError = id
formatWordBudgetError = id
formatVersionError = id

-- @SNIPPET_BODY@
