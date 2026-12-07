module Haskavel.ValidationSpec (spec) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Haskavel.Contract (Patch (..))
import Haskavel.Data.Tx (DbConstraintError (..))
import Haskavel.Validation (
  ConstraintKind (..),
  Validation (..),
  allFieldErrors,
  andThen,
  checkConstraintRule,
  dbConstraintKind,
  eitherToValidation,
  emptyFieldErrors,
  extractConstraintName,
  failField,
  field,
  firstFieldErrors,
  foreignKeyConstraintRule,
  fromEitherField,
  inBounds,
  isEmptyFieldErrors,
  mapConstraintToFieldErrors,
  mapValidationError,
  matchesPattern,
  maxLength,
  mergeFieldErrors,
  minLength,
  notNullConstraintRule,
  positiveInt64,
  requireNonBlank,
  singletonFieldError,
  uniqueConstraintRule,
  validEmail,
  validSlug,
  validateAll,
  validatePatch,
  validationToEither,
 )
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "Haskavel.Validation" $ do
  describe "FieldErrors accumulation and projection" $ do
    it "merges errors across fields and preserves insertion order without duplicates" $ do
      let e1 = singletonFieldError "title" "Title is required."
          e2 = singletonFieldError "slug" "Slug is too short."
          e3 = singletonFieldError "title" "Title must be at least 3 characters."
          eDup = singletonFieldError "title" "Title is required."
          merged = mergeFieldErrors [e1, e2, e3, eDup]
      isEmptyFieldErrors emptyFieldErrors `shouldBe` True
      isEmptyFieldErrors merged `shouldBe` False
      allFieldErrors merged
        `shouldBe` Map.fromList
          [ ("slug", ["Slug is too short."])
          , ("title", ["Title is required.", "Title must be at least 3 characters."])
          ]
      firstFieldErrors merged
        `shouldBe` Map.fromList
          [ ("slug", "Slug is too short.")
          , ("title", "Title is required.")
          ]

  describe "Applicative Validation accumulation and explicit andThen" $ do
    it "accumulates independent failures across multiple fields in one pass" $ do
      let checkForm rawSlug rawTitle rawBudget rawEmail =
            (,,,)
              <$> validSlug "slug" rawSlug
              <*> requireNonBlank "title" rawTitle
              <*> inBounds "wordBudget" (1 :: Int) 100000 rawBudget
              <*> validEmail "email" rawEmail
          res = checkForm "-BAD--" "   " 0 "not-an-email"
      case res of
        VSuccess _ -> fail "Expected VFailure"
        VFailure fe -> do
          Map.keysSet (allFieldErrors fe)
            `shouldBe` Map.keysSet
              ( Map.fromList
                  [ ("slug", () :: ())
                  , ("title", ())
                  , ("wordBudget", ())
                  , ("email", ())
                  ]
              )
          length (Map.findWithDefault [] "slug" (allFieldErrors fe)) `shouldSatisfy` (>= 1)
          firstFieldErrors fe `shouldSatisfy` Map.member "title"
          firstFieldErrors fe `shouldSatisfy` Map.member "wordBudget"
          firstFieldErrors fe `shouldSatisfy` Map.member "email"

    it "accumulates multiple failures on the same field via validateAll" $ do
      let res =
            validateAll
              [ minLength "code" 8
              , matchesPattern "code" "Must contain a hyphen." (T.isInfixOf "-")
              , maxLength "code" 2
              ]
              "abc"
      case res of
        VSuccess _ -> fail "Expected VFailure"
        VFailure fe ->
          allFieldErrors fe
            `shouldBe` Map.fromList
              [
                ( "code"
                ,
                  [ "Must be at least 8 characters."
                  , "Must contain a hyphen."
                  , "Must be at most 2 characters."
                  ]
                )
              ]

    it "runs dependent checks only after the prerequisite succeeds via andThen" $ do
      let parsePositive =
            positiveInt64 "count"
          dependentCheck n =
            if even n
              then VSuccess n
              else failField "count" "Must be even."
      andThen (parsePositive (-2)) dependentCheck
        `shouldBe` VFailure (singletonFieldError "count" "Must be greater than 0.")
      andThen (parsePositive 3) dependentCheck
        `shouldBe` VFailure (singletonFieldError "count" "Must be even.")
      andThen (parsePositive 4) dependentCheck `shouldBe` VSuccess 4

    it "supports conversion helpers and validatePatch for Keep, Clear, and Set" $ do
      validationToEither (VSuccess (42 :: Int) :: Validation Text Int) `shouldBe` Right 42
      eitherToValidation (Left ("err" :: Text) :: Either Text Int) `shouldBe` VFailure "err"
      mapValidationError T.toUpper (VFailure ("bad" :: Text) :: Validation Text Int)
        `shouldBe` VFailure "BAD"
      field "name" (\t -> if T.null t then Left "empty" else Right t) ""
        `shouldBe` VFailure (singletonFieldError "name" "empty")
      fromEitherField "slug" id (Left ("bad slug" :: Text) :: Either Text Text)
        `shouldBe` VFailure (singletonFieldError "slug" "bad slug")

      validatePatch "subtitle" (requireNonBlank "subtitle") (Keep :: Patch Text) `shouldBe` VSuccess Keep
      validatePatch "subtitle" (requireNonBlank "subtitle") (Clear :: Patch Text)
        `shouldBe` VSuccess Clear
      validatePatch "subtitle" (requireNonBlank "subtitle") (Set "  Hello  ")
        `shouldBe` VSuccess (Set "Hello")
      validatePatch "subtitle" (requireNonBlank "subtitle") (Set "   ")
        `shouldBe` VFailure (singletonFieldError "subtitle" "This field is required.")

    it "normalizes validSlug and validEmail inputs and rejects edge cases" $ do
      validSlug "slug" "  My-Post-2026  " `shouldBe` VSuccess "my-post-2026"
      validSlug "slug" "ab" `shouldSatisfy` isFailure
      validSlug "slug" "bad--slug" `shouldSatisfy` isFailure
      validSlug "slug" "-leading" `shouldSatisfy` isFailure
      validSlug "slug" "trailing-" `shouldSatisfy` isFailure

      validEmail "email" "  Ada.Lovelace@Example.TEST " `shouldBe` VSuccess "ada.lovelace@example.test"
      validEmail "email" "   " `shouldSatisfy` isFailure
      validEmail "email" "missing-at.example.test" `shouldSatisfy` isFailure
      validEmail "email" "user@localhost" `shouldSatisfy` isFailure
      validEmail "email" "user@-bad.test" `shouldSatisfy` isFailure
      validEmail "email" "a<b@example.test" `shouldSatisfy` isFailure
      validEmail "email" "a>b@example.test" `shouldSatisfy` isFailure
      validEmail "email" ".leading@example.test" `shouldSatisfy` isFailure
      validEmail "email" "double..dot@example.test" `shouldSatisfy` isFailure
      validEmail "email" ("a@" <> T.replicate 255 "b" <> ".test") `shouldSatisfy` isFailure

  describe "PostgreSQL and SQLite DbConstraintError translation" $ do
    let slugPgRule =
          uniqueConstraintRule
            "uq_post_record_slug"
            "slug"
            "This slug is already in use."
        slugSqliteRule =
          uniqueConstraintRule
            "post_record.slug"
            "slug"
            "This slug is already in use."
        emailPgRule =
          uniqueConstraintRule
            "account_record_email_key"
            "email"
            "An account with this email address already exists."
        emailSqliteRule =
          uniqueConstraintRule
            "account_record.email"
            "email"
            "An account with this email address already exists."
        authorFkRule =
          foreignKeyConstraintRule
            "post_record_author_id_fkey"
            "authorId"
            "Selected author does not exist."
        versionCheckRule =
          checkConstraintRule
            "post_record_version_check"
            "expectedVersion"
            "Version must be at least 1."
        slugNotNullRule =
          notNullConstraintRule
            "slug"
            "slug"
            "Slug is required."
        slugSqliteNotNullRule =
          notNullConstraintRule
            "post_record.slug"
            "slug"
            "Slug is required."
        allRules =
          [ slugPgRule
          , slugSqliteRule
          , emailPgRule
          , emailSqliteRule
          , authorFkRule
          , versionCheckRule
          , slugNotNullRule
          , slugSqliteNotNullRule
          ]

    it "extracts and maps PostgreSQL 23505, 23503, 23514, and 23502 safely" $ do
      let pg23505Slug =
            UniqueConstraintViolation
              "duplicate key value violates unique constraint \"uq_post_record_slug\""
              "Key (slug)=(launch-day) already exists."
          pg23505Email =
            UniqueConstraintViolation
              "duplicate key value violates unique constraint \"account_record_email_key\""
              "Key (email)=(ada@example.test) already exists."
          pg23505DetailFallback =
            UniqueConstraintViolation
              "duplicate key value violates unique index"
              "Key (slug)=(launch-day) already exists."
          pg23503 =
            ForeignKeyViolation
              "insert or update on table \"post_record\" violates foreign key constraint \"post_record_author_id_fkey\""
              "Key (author_id)=(999) is not present in table \"account_record\"."
          pg23514 =
            CheckConstraintViolation
              "new row for relation \"post_record\" violates check constraint \"post_record_version_check\""
              "Failing row contains (...)."
          pg23502 =
            NotNullViolation
              "null value in column \"slug\" of relation \"post_record\" violates not-null constraint"
              "Failing row contains (...)."

      dbConstraintKind pg23505Slug `shouldBe` ConstraintUnique
      dbConstraintKind pg23503 `shouldBe` ConstraintForeignKey
      dbConstraintKind pg23514 `shouldBe` ConstraintCheck
      dbConstraintKind pg23502 `shouldBe` ConstraintNotNull

      extractConstraintName pg23505Slug `shouldBe` Just "uq_post_record_slug"
      extractConstraintName pg23505Email `shouldBe` Just "account_record_email_key"
      extractConstraintName pg23505DetailFallback `shouldBe` Just "slug"
      extractConstraintName pg23503 `shouldBe` Just "post_record_author_id_fkey"
      extractConstraintName pg23514 `shouldBe` Just "post_record_version_check"
      extractConstraintName pg23502 `shouldBe` Just "slug"

      mapConstraintToFieldErrors allRules pg23505Slug
        `shouldBe` Just (singletonFieldError "slug" "This slug is already in use.")
      mapConstraintToFieldErrors allRules pg23505Email
        `shouldBe` Just (singletonFieldError "email" "An account with this email address already exists.")
      mapConstraintToFieldErrors allRules pg23503
        `shouldBe` Just (singletonFieldError "authorId" "Selected author does not exist.")
      mapConstraintToFieldErrors allRules pg23514
        `shouldBe` Just (singletonFieldError "expectedVersion" "Version must be at least 1.")
      mapConstraintToFieldErrors allRules pg23502
        `shouldBe` Just (singletonFieldError "slug" "Slug is required.")

    it "extracts and maps SQLite UNIQUE and NOT NULL constraint errors safely" $ do
      let sqUniqueSlug =
            UniqueConstraintViolation
              "UNIQUE constraint failed: post_record.slug"
              "post_record.slug"
          sqUniqueEmail =
            UniqueConstraintViolation
              "UNIQUE constraint failed: account_record.email"
              "account_record.email"
          sqNotNullSlug =
            NotNullViolation
              "NOT NULL constraint failed: post_record.slug"
              "post_record.slug"
          sqCheck =
            CheckConstraintViolation
              "CHECK constraint failed: version >= 1"
              ""

      extractConstraintName sqUniqueSlug `shouldBe` Just "post_record.slug"
      extractConstraintName sqUniqueEmail `shouldBe` Just "account_record.email"
      extractConstraintName sqNotNullSlug `shouldBe` Just "post_record.slug"
      extractConstraintName sqCheck `shouldBe` Just "version >= 1"

      mapConstraintToFieldErrors allRules sqUniqueSlug
        `shouldBe` Just (singletonFieldError "slug" "This slug is already in use.")
      mapConstraintToFieldErrors allRules sqUniqueEmail
        `shouldBe` Just (singletonFieldError "email" "An account with this email address already exists.")
      mapConstraintToFieldErrors allRules sqNotNullSlug
        `shouldBe` Just (singletonFieldError "slug" "Slug is required.")

    it "returns Nothing for unmatched constraints without leaking raw SQL text" $ do
      let unknownErr =
            UniqueConstraintViolation
              "duplicate key value violates unique constraint \"internal_secret_idx\""
              "Key (secret_token)=(abc123) already exists."
      mapConstraintToFieldErrors allRules unknownErr `shouldBe` Nothing
  where
    isFailure (VFailure _) = True
    isFailure (VSuccess _) = False
