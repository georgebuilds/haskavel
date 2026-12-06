module Haskavel.Test.Mail (
  withScopedMailFake,
  findMailSentTo,
  assertNoMailSent,
  assertMailCount,
  assertMailSentTo,
  assertMailFrom,
  assertMailSubject,
  assertMailSubjectContains,
  assertMailHtmlContains,
  assertMailHtmlNotContains,
  assertMailTextContains,
  assertMailTextNotContains,
  assertMailIdempotencyKey,
  assertCapturedMailMatches,
) where

import Control.Exception (bracket_)
import Control.Monad (unless, when)
import Data.ByteString.Lazy qualified as LBS
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import GHC.Stack (HasCallStack)
import Haskavel.Services (MailMessage (..))
import Haskavel.Test.Fakes (CapturingMailer, clearCapturedMail, readCapturedMail)
import Test.Hspec (Expectation, expectationFailure, shouldBe)

{- | Clears CapturingMailer before entering the scoped test action and clears
again on exit so sibling assertions remain isolated.
-}
withScopedMailFake :: CapturingMailer -> IO a -> IO a
withScopedMailFake cm = bracket_ (clearCapturedMail cm) (clearCapturedMail cm)

findMailSentTo :: Text -> CapturingMailer -> IO [MailMessage]
findMailSentTo recipient cm = do
  msgs <- readCapturedMail cm
  pure (filter (\m -> recipient `elem` m.mailTo) msgs)

summarizeMessages :: [MailMessage] -> String
summarizeMessages [] = "(none)"
summarizeMessages msgs =
  T.unpack
    ( T.intercalate
        "; "
        [ "to=" <> T.intercalate "," m.mailTo <> " subject=" <> T.pack (show m.mailSubject)
        | m <- msgs
        ]
    )

assertNoMailSent :: HasCallStack => CapturingMailer -> Expectation
assertNoMailSent cm = do
  msgs <- readCapturedMail cm
  unless (null msgs) $
    expectationFailure
      ( "Expected no emails to be sent, but captured "
          <> show (length msgs)
          <> ": "
          <> summarizeMessages msgs
      )

assertMailCount :: HasCallStack => Int -> CapturingMailer -> Expectation
assertMailCount expected cm = do
  msgs <- readCapturedMail cm
  when (length msgs /= expected) $
    expectationFailure
      ( "Expected "
          <> show expected
          <> " captured email(s), but got "
          <> show (length msgs)
          <> ": "
          <> summarizeMessages msgs
      )

assertMailSentTo :: HasCallStack => Text -> CapturingMailer -> IO MailMessage
assertMailSentTo recipient cm = do
  allMsgs <- readCapturedMail cm
  case filter (\m -> recipient `elem` m.mailTo) allMsgs of
    (m : _) -> pure m
    [] -> do
      let errMsg =
            "Expected an email sent to "
              <> show recipient
              <> ", but captured "
              <> show (length allMsgs)
              <> " message(s): "
              <> summarizeMessages allMsgs
      expectationFailure errMsg
      fail errMsg

assertMailFrom :: HasCallStack => Text -> MailMessage -> Expectation
assertMailFrom expected msg =
  case msg.mailFrom of
    Just actual | actual == expected -> pure ()
    other ->
      expectationFailure
        ( "Expected mailFrom "
            <> show (Just expected)
            <> ", but got "
            <> show other
        )

assertMailSubject :: HasCallStack => Text -> MailMessage -> Expectation
assertMailSubject expected msg = msg.mailSubject `shouldBe` expected

assertMailSubjectContains :: HasCallStack => Text -> MailMessage -> Expectation
assertMailSubjectContains needle msg =
  unless (needle `T.isInfixOf` msg.mailSubject) $
    expectationFailure
      ( "Expected mail subject to contain "
          <> show needle
          <> ", but got: "
          <> show msg.mailSubject
      )

decodeHtmlBody :: MailMessage -> Text
decodeHtmlBody = TE.decodeUtf8Lenient . LBS.toStrict . (.mailHtmlBody)

assertMailHtmlContains :: HasCallStack => Text -> MailMessage -> Expectation
assertMailHtmlContains needle msg = do
  let htmlTxt = decodeHtmlBody msg
  unless (needle `T.isInfixOf` htmlTxt) $
    expectationFailure
      ( "Expected HTML mail body to contain "
          <> show needle
          <> ", but it was absent.\nHTML body:\n"
          <> T.unpack htmlTxt
      )

assertMailHtmlNotContains :: HasCallStack => Text -> MailMessage -> Expectation
assertMailHtmlNotContains needle msg = do
  let htmlTxt = decodeHtmlBody msg
  when (needle `T.isInfixOf` htmlTxt) $
    expectationFailure
      ( "Expected HTML mail body NOT to contain "
          <> show needle
          <> ", but it was present.\nHTML body:\n"
          <> T.unpack htmlTxt
      )

assertMailTextContains :: HasCallStack => Text -> MailMessage -> Expectation
assertMailTextContains needle msg =
  unless (needle `T.isInfixOf` msg.mailTextBody) $
    expectationFailure
      ( "Expected plain-text mail body to contain "
          <> show needle
          <> ", but it was absent.\nText body:\n"
          <> T.unpack msg.mailTextBody
      )

assertMailTextNotContains :: HasCallStack => Text -> MailMessage -> Expectation
assertMailTextNotContains needle msg =
  when (needle `T.isInfixOf` msg.mailTextBody) $
    expectationFailure
      ( "Expected plain-text mail body NOT to contain "
          <> show needle
          <> ", but it was present.\nText body:\n"
          <> T.unpack msg.mailTextBody
      )

assertMailIdempotencyKey :: HasCallStack => Text -> MailMessage -> Expectation
assertMailIdempotencyKey expected msg =
  case msg.mailIdempotencyKey of
    Just actual | actual == expected -> pure ()
    other ->
      expectationFailure
        ( "Expected mailIdempotencyKey "
            <> show (Just expected)
            <> ", but got "
            <> show other
        )

assertCapturedMailMatches ::
  HasCallStack => Text -> (MailMessage -> Bool) -> CapturingMailer -> IO MailMessage
assertCapturedMailMatches description predicate cm = do
  allMsgs <- readCapturedMail cm
  case filter predicate allMsgs of
    (m : _) -> pure m
    [] -> do
      let errMsg =
            "Expected captured email matching ("
              <> T.unpack description
              <> "), but none of "
              <> show (length allMsgs)
              <> " message(s) matched: "
              <> summarizeMessages allMsgs
      expectationFailure errMsg
      fail errMsg
