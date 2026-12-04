module Unit.Domain.PostsSpec (spec) where

import Data.Text qualified as T
import Data.Time (UTCTime (..), fromGregorian, secondsToDiffTime)
import Domain.Posts
  ( DomainPost (..)
  , PostId (..)
  , PostStatus (..)
  , PublishError (..)
  , TitleError (..)
  , UserId (..)
  , maxPostTitleLength
  , mkPostTitle
  , publishPost
  , unPostTitle
  )
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.QuickCheck (NonEmptyList (..), elements, forAll, listOf1, property)

spec :: Spec
spec =
  describe "Domain.Posts" $ do
    it "rejects blank and whitespace-only titles" $ do
      mkPostTitle "" `shouldBe` Left TitleBlank
      mkPostTitle "   \t\n " `shouldBe` Left TitleBlank

    it "rejects titles exceeding maxPostTitleLength" $ do
      let overlong = T.replicate (maxPostTitleLength + 1) "a"
      mkPostTitle overlong `shouldBe` Left (TitleTooLong (maxPostTitleLength + 1))

    it "trims surrounding whitespace and preserves valid titles (QuickCheck)" $
      property $
        forAll (listOf1 (elements ['a' .. 'z'])) $ \chars ->
          let core = T.take 60 (T.pack chars)
              padded = "  " <> core <> "  "
           in fmap unPostTitle (mkPostTitle padded) == Right core

    it "transitions a non-empty draft to Published and blocks double publish" $ do
      validTitle <- either (fail . show) pure (mkPostTitle "Gate 5 Verification")
      let ts = UTCTime (fromGregorian 2026 12 3) (secondsToDiffTime 43200)
          draft =
            DomainPost
              { postId = PostId 10
              , authorId = UserId 1
              , title = validTitle
              , subtitle = Nothing
              , body = "Verified body content."
              , status = Draft
              }
      case publishPost (UserId 2) ts draft of
        Left err -> fail ("Expected publish success, got: " <> show err)
        Right published -> do
          published.status `shouldBe` Published ts (UserId 2)
          publishPost (UserId 3) ts published `shouldBe` Left (AlreadyPublished ts)

    it "rejects publishing a draft with blank body" $ do
      validTitle <- either (fail . show) pure (mkPostTitle "Blank Body Draft")
      let ts = UTCTime (fromGregorian 2026 12 3) (secondsToDiffTime 43200)
          emptyDraft =
            DomainPost
              { postId = PostId 11
              , authorId = UserId 1
              , title = validTitle
              , subtitle = Nothing
              , body = "   \n\t  "
              , status = Draft
              }
      publishPost (UserId 2) ts emptyDraft `shouldBe` Left EmptyBodyCannotPublish
  where
    _unusedNonEmpty :: NonEmptyList Char -> [Char]
    _unusedNonEmpty (NonEmpty xs) = xs
