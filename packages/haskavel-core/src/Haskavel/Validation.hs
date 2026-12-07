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

import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Haskavel.Contract.Validation (
  FieldErrors (..),
  Validation (..),
  allFieldErrors,
  andThen,
  eitherToValidation,
  emptyFieldErrors,
  failField,
  field,
  firstFieldErrors,
  fromEitherField,
  inBounds,
  isEmptyFieldErrors,
  mapValidationError,
  matchesPattern,
  maxLength,
  mergeFieldErrors,
  minLength,
  positiveInt64,
  requireNonBlank,
  singletonFieldError,
  validEmail,
  validSlug,
  validateAll,
  validatePatch,
  validationToEither,
 )
import Haskavel.Data.Tx (DbConstraintError (..))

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
