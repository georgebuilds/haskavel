module Haskavel.Validation (
  -- * Accumulated field errors
  FieldErrors (..),
  emptyFieldErrors,
  singletonFieldError,
  isEmptyFieldErrors,
  mergeFieldErrors,
  firstFieldErrors,
  allFieldErrors,

  -- * Non-monadic applicative Validation
  Validation (..),
  validationToEither,
  eitherToValidation,
  mapValidationError,
  andThen,
  fromEitherField,
  failField,

  -- * Standard field validators
  field,
  requireNonBlank,
  minLength,
  maxLength,
  matchesPattern,
  validSlug,
  validEmail,
  positiveInt64,
  inBounds,
  validatePatch,
  validateAll,

  -- * Database DbConstraintError -> FieldErrors translation
  ConstraintKind (..),
  ConstraintRule (..),
  dbConstraintKind,
  extractConstraintName,
  uniqueConstraintRule,
  foreignKeyConstraintRule,
  checkConstraintRule,
  notNullConstraintRule,
  mapConstraintToFieldErrors,
) where

import Data.Char (isAsciiLower, isControl, isDigit, isSpace)
import Data.Int (Int64)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Haskavel.Contract (Patch (..))
import Haskavel.Data.Tx (DbConstraintError (..))

{- | Multi-error map keyed by wire field name (for example "title", "slug", "email").
Preserves insertion order of error messages within each field and merges via Semigroup.
-}
newtype FieldErrors = FieldErrors {unFieldErrors :: Map Text [Text]}
  deriving stock (Eq, Show)

instance Semigroup FieldErrors where
  FieldErrors a <> FieldErrors b =
    FieldErrors (Map.unionWith appendUnique a b)
    where
      appendUnique xs ys = xs <> filter (`notElem` xs) ys

instance Monoid FieldErrors where
  mempty = emptyFieldErrors

emptyFieldErrors :: FieldErrors
emptyFieldErrors = FieldErrors Map.empty

singletonFieldError :: Text -> Text -> FieldErrors
singletonFieldError fieldName msg = FieldErrors (Map.singleton fieldName [msg])

isEmptyFieldErrors :: FieldErrors -> Bool
isEmptyFieldErrors (FieldErrors m) = Map.null m || all null (Map.elems m)

mergeFieldErrors :: [FieldErrors] -> FieldErrors
mergeFieldErrors = mconcat

{- | Projects the first error message per field for Inertia props.errors
and HTML companion inline error banners.
-}
firstFieldErrors :: FieldErrors -> Map Text Text
firstFieldErrors (FieldErrors m) =
  Map.mapMaybe listToMaybe m

allFieldErrors :: FieldErrors -> Map Text [Text]
allFieldErrors (FieldErrors m) =
  Map.filter (not . null) m

{- | Applicative validation functor that accumulates errors using Semigroup e.
Intentionally does NOT define a Monad instance so callers cannot accidentally
short-circuit independent field checks with do-notation.
-}
data Validation e a
  = VFailure !e
  | VSuccess !a
  deriving stock (Eq, Show, Functor)

instance Semigroup e => Applicative (Validation e) where
  pure = VSuccess
  VFailure e1 <*> VFailure e2 = VFailure (e1 <> e2)
  VFailure e1 <*> VSuccess _ = VFailure e1
  VSuccess _ <*> VFailure e2 = VFailure e2
  VSuccess f <*> VSuccess x = VSuccess (f x)

validationToEither :: Validation e a -> Either e a
validationToEither (VFailure e) = Left e
validationToEither (VSuccess a) = Right a

eitherToValidation :: Either e a -> Validation e a
eitherToValidation (Left e) = VFailure e
eitherToValidation (Right a) = VSuccess a

mapValidationError :: (e1 -> e2) -> Validation e1 a -> Validation e2 a
mapValidationError f (VFailure e) = VFailure (f e)
mapValidationError _ (VSuccess a) = VSuccess a

{- | Explicit sequential combinator for dependent checks that only make sense
after an earlier value parses cleanly (for example cross-field date rules).
-}
andThen :: Validation e a -> (a -> Validation e b) -> Validation e b
andThen (VFailure e) _ = VFailure e
andThen (VSuccess a) k = k a

fromEitherField :: Text -> (err -> Text) -> Either err a -> Validation FieldErrors a
fromEitherField fieldName renderErr res =
  case res of
    Left err -> VFailure (singletonFieldError fieldName (renderErr err))
    Right val -> VSuccess val

failField :: Text -> Text -> Validation FieldErrors a
failField fieldName msg = VFailure (singletonFieldError fieldName msg)

field :: Text -> (a -> Either Text b) -> a -> Validation FieldErrors b
field fieldName check raw = fromEitherField fieldName id (check raw)

{- | Runs multiple independent checks against the same input value and accumulates
every failing message on the same field key instead of stopping at the first rule.
-}
validateAll :: [a -> Validation FieldErrors b] -> a -> Validation FieldErrors a
validateAll checks input =
  input <$ traverse (\chk -> chk input) checks

requireNonBlank :: Text -> Text -> Validation FieldErrors Text
requireNonBlank fieldName raw =
  let trimmed = T.strip raw
   in if T.null trimmed
        then failField fieldName "This field is required."
        else VSuccess trimmed

minLength :: Text -> Int -> Text -> Validation FieldErrors Text
minLength fieldName minLen raw =
  if T.length raw < minLen
    then
      failField
        fieldName
        ("Must be at least " <> T.pack (show minLen) <> " characters.")
    else VSuccess raw

maxLength :: Text -> Int -> Text -> Validation FieldErrors Text
maxLength fieldName maxLen raw =
  if T.length raw > maxLen
    then
      failField
        fieldName
        ("Must be at most " <> T.pack (show maxLen) <> " characters.")
    else VSuccess raw

matchesPattern :: Text -> Text -> (Text -> Bool) -> Text -> Validation FieldErrors Text
matchesPattern fieldName errMsg predicate raw =
  if predicate raw
    then VSuccess raw
    else failField fieldName errMsg

{- | Validates normalized lowercase ASCII URL slugs (3..120 chars, [a-z0-9-],
no leading/trailing hyphen, no consecutive hyphens).
-}
validSlug :: Text -> Text -> Validation FieldErrors Text
validSlug fieldName raw =
  let normalized = T.toLower (T.strip raw)
      allowedChar c = isAsciiLower c || isDigit c || c == '-'
      edgesOk =
        not (T.isPrefixOf "-" normalized)
          && not (T.isSuffixOf "-" normalized)
          && not ("--" `T.isInfixOf` normalized)
   in normalized
        <$ ( minLength fieldName 3 normalized
               *> maxLength fieldName 120 normalized
               *> matchesPattern
                 fieldName
                 "May only contain lowercase letters, digits, and single hyphens."
                 (\t -> T.all allowedChar t && edgesOk)
                 normalized
           )

{- | Validates normalized RFC-5321-compatible email syntax (trimmed, lowercased,
single '@', local part 1..64 chars, dotted domain with non-empty labels, <= 254 chars).
-}
validEmail :: Text -> Text -> Validation FieldErrors Text
validEmail fieldName raw =
  let normalized = T.toLower (T.strip raw)
   in if T.null normalized
        then failField fieldName "Email address is required."
        else
          if T.length normalized > 254
            then failField fieldName "Email address must be at most 254 characters."
            else
              if T.any (\c -> isSpace c || isControl c) normalized
                then failField fieldName "Enter a valid email address."
                else case T.splitOn "@" normalized of
                  [localPart, domainPart]
                    | not (T.null localPart)
                    , T.length localPart <= 64
                    , validDomain domainPart ->
                        VSuccess normalized
                  _ -> failField fieldName "Enter a valid email address."
  where
    validDomain d =
      let labels = T.splitOn "." d
       in length labels >= 2
            && all (\lbl -> not (T.null lbl) && T.length lbl <= 63 && validDomainLabel lbl) labels
    validDomainLabel lbl =
      not (T.isPrefixOf "-" lbl)
        && not (T.isSuffixOf "-" lbl)
        && T.all (\c -> isAsciiLower c || isDigit c || c == '-') lbl

positiveInt64 :: Text -> Int64 -> Validation FieldErrors Int64
positiveInt64 fieldName n =
  if n > 0
    then VSuccess n
    else failField fieldName "Must be greater than 0."

inBounds :: (Ord a, Show a) => Text -> a -> a -> a -> Validation FieldErrors a
inBounds fieldName lo hi val =
  if val >= lo && val <= hi
    then VSuccess val
    else
      failField
        fieldName
        ("Must be between " <> T.pack (show lo) <> " and " <> T.pack (show hi) <> ".")

-- | Validates Patch values while preserving Keep and Clear without running Set validators.
validatePatch ::
  Text ->
  (a -> Validation FieldErrors b) ->
  Patch a ->
  Validation FieldErrors (Patch b)
validatePatch _ _ Keep = VSuccess Keep
validatePatch _ _ Clear = VSuccess Clear
validatePatch _ check (Set rawVal) = Set <$> check rawVal

-- * Database constraint error translation

data ConstraintKind
  = ConstraintUnique
  | ConstraintForeignKey
  | ConstraintCheck
  | ConstraintNotNull
  deriving stock (Eq, Ord, Show)

data ConstraintRule = ConstraintRule
  { ruleKind :: !ConstraintKind
  , ruleConstraintName :: !Text
  , ruleFieldName :: !Text
  , ruleMessage :: !Text
  }
  deriving stock (Eq, Show)

dbConstraintKind :: DbConstraintError -> ConstraintKind
dbConstraintKind (UniqueConstraintViolation _ _) = ConstraintUnique
dbConstraintKind (ForeignKeyViolation _ _) = ConstraintForeignKey
dbConstraintKind (CheckConstraintViolation _ _) = ConstraintCheck
dbConstraintKind (NotNullViolation _ _) = ConstraintNotNull

{- | Deterministically extracts the PostgreSQL or SQLite constraint or column name from
DbConstraintError primary message and detail fallback without modifying Stage 1's
DbConstraintError constructor arity.

PostgreSQL formats:
  23505: duplicate key value violates unique constraint "uq_post_record_slug"
  23503: insert or update on table "..." violates foreign key constraint "post_record_author_id_fkey"
  23514: new row for relation "..." violates check constraint "post_record_version_check"
  23502: null value in column "slug" of relation "post_record" violates not-null constraint

SQLite formats (from Haskavel.Data.Tx.classifySqliteError):
  UNIQUE:   "UNIQUE constraint failed: post_record.slug" (detail "post_record.slug")
  NOT NULL: "NOT NULL constraint failed: post_record.slug" (detail "post_record.slug")
  CHECK:    "CHECK constraint failed: version >= 1"
-}
extractConstraintName :: DbConstraintError -> Maybe Text
extractConstraintName err =
  case err of
    UniqueConstraintViolation msg detail ->
      let msgTxt = TE.decodeUtf8Lenient msg
          detailTxt = TE.decodeUtf8Lenient detail
       in extractQuotedAfter "unique constraint \"" msgTxt
            `orElse` extractKeyColumn detailTxt
            `orElse` extractSqliteTarget "UNIQUE constraint failed: " msgTxt detailTxt
    ForeignKeyViolation msg _ ->
      extractQuotedAfter "foreign key constraint \"" (TE.decodeUtf8Lenient msg)
    CheckConstraintViolation msg _ ->
      let msgTxt = TE.decodeUtf8Lenient msg
       in extractQuotedAfter "check constraint \"" msgTxt
            `orElse` extractSqlitePrefix "CHECK constraint failed: " msgTxt
    NotNullViolation msg detail ->
      let msgTxt = TE.decodeUtf8Lenient msg
          detailTxt = TE.decodeUtf8Lenient detail
       in extractQuotedAfter "null value in column \"" msgTxt
            `orElse` extractSqliteTarget "NOT NULL constraint failed: " msgTxt detailTxt
  where
    orElse (Just x) _ = Just x
    orElse Nothing y = y

    extractQuotedAfter marker txt =
      case T.breakOn marker txt of
        (_, rest)
          | not (T.null rest) ->
              let after = T.drop (T.length marker) rest
                  name = T.takeWhile (/= '"') after
               in if T.null name then Nothing else Just name
        _ -> Nothing

    extractKeyColumn detailTxt =
      case T.breakOn "Key (" detailTxt of
        (_, rest)
          | not (T.null rest) ->
              let col = T.takeWhile (/= ')') (T.drop 5 rest)
               in if T.null col then Nothing else Just col
        _ -> Nothing

    extractSqlitePrefix prefix txt =
      case T.stripPrefix prefix (T.strip txt) of
        Just raw ->
          let trimmed = T.strip raw
           in if T.null trimmed then Nothing else Just trimmed
        Nothing -> Nothing

    extractSqliteTarget prefix msgTxt detailTxt =
      extractSqlitePrefix prefix msgTxt
        `orElse` let trimmedDetail = T.strip detailTxt
                  in if T.null trimmedDetail || "Key (" `T.isInfixOf` trimmedDetail
                       then Nothing
                       else Just trimmedDetail

uniqueConstraintRule :: Text -> Text -> Text -> ConstraintRule
uniqueConstraintRule = ConstraintRule ConstraintUnique

foreignKeyConstraintRule :: Text -> Text -> Text -> ConstraintRule
foreignKeyConstraintRule = ConstraintRule ConstraintForeignKey

checkConstraintRule :: Text -> Text -> Text -> ConstraintRule
checkConstraintRule = ConstraintRule ConstraintCheck

notNullConstraintRule :: Text -> Text -> Text -> ConstraintRule
notNullConstraintRule = ConstraintRule ConstraintNotNull

{- | Translates a database DbConstraintError into user-safe FieldErrors when a
matching ConstraintRule is registered. Returns Nothing for unmatched constraints
so callers do not leak raw SQL error messages to end users.
-}
mapConstraintToFieldErrors :: [ConstraintRule] -> DbConstraintError -> Maybe FieldErrors
mapConstraintToFieldErrors rules err = do
  cName <- extractConstraintName err
  let kind = dbConstraintKind err
  rule <- findRule kind cName rules
  pure (singletonFieldError rule.ruleFieldName rule.ruleMessage)
  where
    findRule _ _ [] = Nothing
    findRule kind cName (r : rs)
      | r.ruleKind == kind && r.ruleConstraintName == cName = Just r
      | otherwise = findRule kind cName rs
