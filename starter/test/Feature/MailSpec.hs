{-# LANGUAGE LambdaCase #-}

module Feature.MailSpec (spec) where

import Application (mkStarterWaiApp)
import Control.Exception (SomeAsyncException, SomeException, fromException, throwIO, try)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime (..), fromGregorian, secondsToDiffTime)
import Database.Persist.Sql (Single (..), SqlPersistT, rawExecute, rawSql)
import Domain.Accounts (mkDisplayName, mkEmailAddress)
import Domain.Posts (PostId (..))
import Haskavel.Auth.Password (emptyPasswordHash)
import Haskavel.Config (AppEnvMode (..), CoreConfig (..), MailConfig (..), MailDriverMode (..))
import Haskavel.Core.App (AppEnv (..), runAppM)
import Haskavel.Data (TxM, runSql, transaction_)
import Haskavel.Mail (
  CapturedMailMeta (..),
  MailError (..),
  MailMessage (..),
  Mailable (..),
  Mailer (..),
  enqueueMailTx,
  enqueueMailableTx,
  fileCaptureMailer,
  listCapturedMail,
  mailUrlRenderer,
  mkMailAddress,
  mkMailRenderContext,
  relayQueuedMailOnce,
  renderMailableChecked,
  runTxWithPostCommitMail,
  sendMailAfterCommit,
  sendMailableM,
 )
import Haskavel.Test (
  TestDbEnv (..),
  TestHandles (..),
  assertCapturedMailMatches,
  assertMailCount,
  assertMailFrom,
  assertMailHtmlContains,
  assertMailHtmlNotContains,
  assertMailIdempotencyKey,
  assertMailSentTo,
  assertMailSubject,
  assertMailSubjectContains,
  assertMailTextContains,
  assertMailTextNotContains,
  assertNoMailSent,
  defaultSqliteTestConfig,
  findMailSentTo,
  mkTestAppEnv,
  withIsolatedTestDb,
  withScopedMailFake,
  withSqliteTestDb,
 )
import Mail.Layout (MailRoute (..), starterMailRoutePath)
import Mail.PostPublished (PostPublishedMail (..))
import Mail.ResetPassword (ResetPasswordMail (..))
import Mail.VerifyEmail (VerifyEmailMail (..))
import Mail.Welcome (WelcomeMail (..))
import Models.Accounts (insertAccountTx)
import Network.HTTP.Types (methodGet, status200, status404)
import Network.Wai qualified as Wai
import Network.Wai.Test (
  SRequest (..),
  SResponse (..),
  defaultRequest,
  runSession,
  setPath,
  srequest,
 )
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)

sampleTime :: UTCTime
sampleTime = UTCTime (fromGregorian 2026 12 4) (secondsToDiffTime (18 * 3600))

sendGet :: Wai.Application -> ByteString -> IO SResponse
sendGet app path =
  runSession
    ( srequest
        SRequest
          { simpleRequest = (setPath defaultRequest path) {Wai.requestMethod = methodGet}
          , simpleRequestBody = ""
          }
    )
    app

expectFailureContaining :: Text -> IO a -> IO ()
expectFailureContaining needle action = do
  res <- try @SomeException action
  case res of
    Right _ -> expectationFailure ("Expected Hspec assertion failure containing " <> show needle)
    Left ex
      | Just (_ :: SomeAsyncException) <- fromException ex -> throwIO ex
      | otherwise ->
          T.pack (show ex) `shouldSatisfy` T.isInfixOf needle

runTransactionalMailDrills :: TestDbEnv -> IO ()
runTransactionalMailDrills tenv = do
  let env = tenv.appEnv
      cm = tenv.testHandles.capturingMailer
  ctx <- either (fail . show) pure (mkMailRenderContext env.config)
  aliceMail <- either (fail . show) pure (mkMailAddress "alice@example.test")
  bobMail <- either (fail . show) pure (mkMailAddress "bob@example.test")
  carolMail <- either (fail . show) pure (mkMailAddress "carol@example.test")
  aliceEmail <- either (fail . show) pure (mkEmailAddress "alice@example.test")
  aliceName <- either (fail . show) pure (mkDisplayName "Alice Author")
  bobEmail <- either (fail . show) pure (mkEmailAddress "bob@example.test")
  bobName <- either (fail . show) pure (mkDisplayName "Bob Rollback")

  -- MTX-01: enqueueMailableTx commits domain write + job_queue row atomically on Right
  let verifyMailable =
        VerifyEmailMail
          { recipientAddress = aliceMail
          , recipientName = "Alice Author"
          , verificationToken = "tok-mtx-01"
          , expiresAt = sampleTime
          , tokenId = "mtx-01-key"
          }
  enq1 <-
    runAppM env . transaction_ $ do
      _ <- insertAccountTx aliceEmail aliceName emptyPasswordHash sampleTime
      enqueueMailableTx ctx verifyMailable
  jobId1 <- either (fail . show) pure enq1

  queueRows1 <-
    runAppM env . transaction_ . runSql $
      ( rawSql
          "SELECT queue_name, job_type, payload_version, status, idempotency_key FROM job_queue"
          [] ::
          SqlPersistT IO [(Single Text, Single Text, Single Int, Single Text, Single (Maybe Text))]
      )
  queueRows1
    `shouldBe` [
                 ( Single "mail"
                 , Single "mail.send"
                 , Single 1
                 , Single "queued"
                 , Single (Just "auth.verify-email:mtx-01-key")
                 )
               ]

  -- MTX-03: duplicate enqueueMailTx with matching idempotency_key deduplicates cleanly
  enqDup <-
    runAppM env . transaction_ $
      enqueueMailTx (renderMailable ctx verifyMailable)
  jobIdDup <- either (fail . show) pure enqDup
  jobIdDup `shouldBe` jobId1
  [Single cntAfterDup] <-
    runAppM env . transaction_ . runSql $
      (rawSql "SELECT count(*) FROM job_queue" [] :: SqlPersistT IO [Single Int])
  cntAfterDup `shouldBe` 1

  -- MTX-02: Left domain error rolls back both domain write and job_queue row
  let rollbackMailable =
        WelcomeMail
          { recipientAddress = bobMail
          , recipientName = "Bob Rollback"
          , accountId = 777
          }
  leftRes <-
    runAppM env . sendMailAfterCommit $ do
      _ <- insertAccountTx bobEmail bobName emptyPasswordHash sampleTime
      _ <- enqueueMailableTx ctx rollbackMailable
      pure (Left ("domain-rejected" :: Text) :: Either Text ((), [MailMessage]))
  leftRes `shouldBe` Left "domain-rejected"

  -- MTX-02: synchronous exception inside TxM also rolls back both writes
  exRes <-
    try @SomeException . runAppM env . transaction_ $ do
      _ <- insertAccountTx bobEmail bobName emptyPasswordHash sampleTime
      _ <- enqueueMailableTx ctx rollbackMailable
      _ <- (error "boom-inside-tx" :: TxM ())
      pure ()
  exRes `shouldSatisfy` \case Left _ -> True; Right _ -> False

  [Single bobCount] <-
    runAppM env . transaction_ . runSql $
      ( rawSql "SELECT count(*) FROM account_record WHERE email = 'bob@example.test'" [] ::
          SqlPersistT IO [Single Int]
      )
  bobCount `shouldBe` 0
  [Single cntAfterRollbacks] <-
    runAppM env . transaction_ . runSql $
      (rawSql "SELECT count(*) FROM job_queue" [] :: SqlPersistT IO [Single Int])
  cntAfterRollbacks `shouldBe` 1

  -- MTX-05: relayQueuedMailOnce claims, delivers via CapturingMailer outside TxM, and marks completed
  withScopedMailFake cm $ do
    relayed <- runAppM env relayQueuedMailOnce
    relayed `shouldBe` Right (Just jobId1)
    assertMailCount 1 cm
    delivered <- assertMailSentTo "alice@example.test" cm
    assertMailSubject "Verify your email address" delivered
    assertMailHtmlContains "/verify-email/tok-mtx-01" delivered
    assertMailIdempotencyKey "auth.verify-email:mtx-01-key" delivered

    [Single statusAfterRelay] <-
      runAppM env . transaction_ . runSql $
        ( rawSql
            "SELECT status FROM job_queue WHERE idempotency_key = 'auth.verify-email:mtx-01-key'"
            [] ::
            SqlPersistT IO [Single Text]
        )
    statusAfterRelay `shouldBe` "completed"

    -- Second relay when queue is empty returns Right Nothing
    runAppM env relayQueuedMailOnce >>= (`shouldBe` Right Nothing)

  -- MTX-05 failure path: failing Mailer transitions job_queue row to retry with attempts=1 and last_error
  let failingMailable =
        ResetPasswordMail
          { recipientAddress = carolMail
          , recipientName = "Carol Retry"
          , resetToken = "reset-retry-1"
          , expiresAt = sampleTime
          , requestId = "mtx-05-retry"
          }
  _ <- runAppM env . transaction_ $ enqueueMailableTx ctx failingMailable
  let failingEnv =
        env
          { mailer =
              Mailer
                { sendMail = \_ -> ioError (userError "simulated-transport-down")
                }
          }
  failRelay <- runAppM failingEnv relayQueuedMailOnce
  failRelay `shouldSatisfy` \case Left (MailCaptureIoError _) -> True; _ -> False

  retryRows <-
    runAppM env . transaction_ . runSql $
      ( rawSql
          "SELECT status, attempts, last_error IS NOT NULL FROM job_queue WHERE idempotency_key = 'auth.reset-password:mtx-05-retry'"
          [] ::
          SqlPersistT IO [(Single Text, Single Int, Single Bool)]
      )
  retryRows `shouldBe` [(Single "retry", Single 1, Single True)]

  -- M-06: failure applied exponential backoff to run_at so immediate retry does not tight-loop
  runAppM env relayQueuedMailOnce >>= (`shouldBe` Right Nothing)

  -- M-06: crashed 'locked' mail job with expired lease_expires_at is reclaimed and delivered
  let expiredLeaseMailable =
        WelcomeMail
          { recipientAddress = carolMail
          , recipientName = "Carol Reclaim"
          , accountId = 777
          }
  reclaimJobRes <-
    runAppM env . transaction_ $ do
      enqRes <- enqueueMailableTx ctx expiredLeaseMailable
      case enqRes of
        Left err -> pure (Left err)
        Right jid -> do
          runSql $
            rawExecute
              "UPDATE job_queue SET status = 'locked', locked_by = 'crashed-relay', lease_expires_at = '2020-01-01T00:00:00Z' WHERE idempotency_key = 'auth.welcome:777'"
              []
          pure (Right jid)
  reclaimJobId <- either (fail . show) pure reclaimJobRes
  withScopedMailFake cm $ do
    reclaimed <- runAppM env relayQueuedMailOnce
    reclaimed `shouldBe` Right (Just reclaimJobId)
    assertMailCount 1 cm

  -- MTX-04: sendMailAfterCommit and runTxWithPostCommitMail dispatch on Right and suppress on Left/exception
  withScopedMailFake cm $ do
    let welcomeCarol =
          WelcomeMail
            { recipientAddress = carolMail
            , recipientName = "Carol PostCommit"
            , accountId = 888
            }
    -- Left -> 0 emails
    rLeft <-
      runAppM env . runTxWithPostCommitMail ctx $
        pure (Left ("abort" :: Text) :: Either Text ((), [WelcomeMail]))
    rLeft `shouldBe` Left "abort"
    assertNoMailSent cm

    -- Exception -> 0 emails
    rEx <-
      try @SomeException . runAppM env . runTxWithPostCommitMail ctx $ do
        _ <- (error "boom-post-commit" :: TxM ())
        pure (Right ((), [welcomeCarol]) :: Either Text ((), [WelcomeMail]))
    rEx `shouldSatisfy` \case Left _ -> True; Right _ -> False
    assertNoMailSent cm

    -- Right -> dispatches cleanly after commit
    rRight <-
      runAppM env . runTxWithPostCommitMail ctx $
        pure (Right ("ok" :: Text, [welcomeCarol]) :: Either Text (Text, [WelcomeMail]))
    rRight `shouldBe` Right "ok"
    assertMailCount 1 cm
    msg <- assertMailSentTo "carol@example.test" cm
    assertMailIdempotencyKey "auth.welcome:888" msg

spec :: Spec
spec = do
  describe "Feature.MailSpec (ML-01..ML-04, MXSS-01..MXSS-04, MD-03, MT-01..MT-03)" $ do
    it "ML-01..ML-04: renders all four starter mailables over appBaseUrl without hard-coded localhost" $ do
      (baseEnv, _) <- mkTestAppEnv
      let editorialCfg =
            baseEnv.config
              { appName = "Editorial Desk"
              , appBaseUrl = "https://editorial.example.com"
              , mail =
                  baseEnv.config.mail
                    { mailFromAddress = "hello@editorial.example.com"
                    , mailFromName = "Editorial Desk"
                    }
              }
      ctx <- either (fail . show) pure (mkMailRenderContext editorialCfg)
      alice <- either (fail . show) pure (mkMailAddress "alice@example.test")

      -- ML-01: WelcomeMail
      welcomeMsg <-
        either (fail . show) pure $
          renderMailableChecked
            ctx
            WelcomeMail
              { recipientAddress = alice
              , recipientName = "Alice Writer"
              , accountId = 42
              }
      assertMailSubject "Welcome to Editorial Desk" welcomeMsg
      assertMailFrom "\"Editorial Desk\" <hello@editorial.example.com>" welcomeMsg
      assertMailIdempotencyKey "auth.welcome:42" welcomeMsg
      assertMailHtmlContains "https://editorial.example.com/posts" welcomeMsg
      assertMailHtmlNotContains "localhost" welcomeMsg
      assertMailHtmlNotContains "127.0.0.1" welcomeMsg
      assertMailTextContains "https://editorial.example.com/posts" welcomeMsg
      assertMailTextNotContains "localhost" welcomeMsg

      -- ML-02: VerifyEmailMail
      verifyMsg <-
        either (fail . show) pure $
          renderMailableChecked
            ctx
            VerifyEmailMail
              { recipientAddress = alice
              , recipientName = "Alice Writer"
              , verificationToken = "verify-token-abc"
              , expiresAt = sampleTime
              , tokenId = "tok-42"
              }
      assertMailSubject "Verify your email address" verifyMsg
      assertMailIdempotencyKey "auth.verify-email:tok-42" verifyMsg
      assertMailHtmlContains "https://editorial.example.com/verify-email/verify-token-abc" verifyMsg
      assertMailHtmlContains "2026-12-04T18:00:00Z" verifyMsg
      assertMailTextContains "https://editorial.example.com/verify-email/verify-token-abc" verifyMsg
      assertMailTextContains "2026-12-04T18:00:00Z" verifyMsg

      -- ML-03: ResetPasswordMail
      resetMsg <-
        either (fail . show) pure $
          renderMailableChecked
            ctx
            ResetPasswordMail
              { recipientAddress = alice
              , recipientName = "Alice Writer"
              , resetToken = "reset-token-xyz"
              , expiresAt = sampleTime
              , requestId = "req-99"
              }
      assertMailSubject "Reset your password" resetMsg
      assertMailIdempotencyKey "auth.reset-password:req-99" resetMsg
      assertMailHtmlContains "https://editorial.example.com/reset-password/reset-token-xyz" resetMsg
      assertMailHtmlContains "ignore this email" resetMsg
      assertMailTextContains "https://editorial.example.com/reset-password/reset-token-xyz" resetMsg
      assertMailTextContains "ignore this email" resetMsg

      -- ML-04: PostPublishedMail (with and without subtitle)
      pubWithSub <-
        either (fail . show) pure $
          renderMailableChecked
            ctx
            PostPublishedMail
              { recipientAddress = alice
              , recipientName = "Alice Writer"
              , postId = PostId 9007199254740993
              , postTitle = "Shipping Typed Mail"
              , postSubtitle = Just "Zero Yesod, atomic local capture"
              , publishedAt = sampleTime
              , idempotencyKey = "post.published:9007199254740993:42"
              }
      assertMailSubject "Published: Shipping Typed Mail" pubWithSub
      assertMailIdempotencyKey "post.published:9007199254740993:42" pubWithSub
      assertMailHtmlContains "Zero Yesod, atomic local capture" pubWithSub
      assertMailHtmlContains "https://editorial.example.com/posts/9007199254740993/edit" pubWithSub
      assertMailTextContains "Subtitle: Zero Yesod, atomic local capture" pubWithSub
      assertMailTextContains "https://editorial.example.com/posts/9007199254740993/edit" pubWithSub

      pubNoSub <-
        either (fail . show) pure $
          renderMailableChecked
            ctx
            PostPublishedMail
              { recipientAddress = alice
              , recipientName = "Alice Writer"
              , postId = PostId 12
              , postTitle = "No Subtitle Story"
              , postSubtitle = Nothing
              , publishedAt = sampleTime
              , idempotencyKey = "post.published:12:42"
              }
      assertMailTextNotContains "Subtitle:" pubNoSub
      assertMailHtmlContains "https://editorial.example.com/posts/12/edit" pubNoSub

    it "MXSS-01..MXSS-04: auto-escapes hostile HTML payloads in starter mailables and query params" $ do
      (baseEnv, _) <- mkTestAppEnv
      ctx <-
        either (fail . show) pure $
          mkMailRenderContext baseEnv.config {appBaseUrl = "https://editorial.example.com"}
      alice <- either (fail . show) pure (mkMailAddress "alice@example.test")

      -- MXSS-01 & MXSS-03 in PostPublishedMail
      pubXss <-
        either (fail . show) pure $
          renderMailableChecked
            ctx
            PostPublishedMail
              { recipientAddress = alice
              , recipientName = "<script>alert(1)</script>"
              , postId = PostId 7
              , postTitle = "Title \" onclick=\"alert(2)"
              , postSubtitle = Just "</style><img src=x onerror=alert(3)>"
              , publishedAt = sampleTime
              , idempotencyKey = "post.published:7:xss"
              }
      assertMailHtmlContains "&lt;script&gt;alert(1)&lt;/script&gt;" pubXss
      assertMailHtmlNotContains "<script>alert(1)</script>" pubXss
      assertMailTextContains "<script>alert(1)</script>" pubXss
      assertMailHtmlContains "&quot; onclick=&quot;alert(2)" pubXss
      assertMailHtmlContains "&lt;/style&gt;&lt;img src=x onerror=alert(3)&gt;" pubXss
      assertMailHtmlNotContains "<img src=x onerror=alert(3)>" pubXss

      -- MXSS-04: query param percent-encoding on starterMailRoutePath
      let urlRender = mailUrlRenderer ctx starterMailRoutePath
          renderedUrl = urlRender MailRoutePostsIndex [("token", "a&b=\"1\"<tag>")]
      renderedUrl
        `shouldBe` "https://editorial.example.com/posts?token=a%26b%3D%221%22%3Ctag%3E"

    it "MD-03: mounts /_dev/mail in Development on starter WAI app and returns 404 in Production" $ do
      withSystemTempDirectory "lh-starter-devmail" $ \tmpDir -> do
        let captureDir = tmpDir </> "mail-capture"
        (baseEnv, _) <- mkTestAppEnv
        devMailer <- fileCaptureMailer baseEnv.clock baseEnv.logger captureDir
        ctx <- either (fail . show) pure (mkMailRenderContext baseEnv.config)
        alice <- either (fail . show) pure (mkMailAddress "alice@example.test")
        devMailer.sendMail
          ( renderMailable
              ctx
              WelcomeMail {recipientAddress = alice, recipientName = "Dev User", accountId = 1}
          )
        [meta] <- listCapturedMail captureDir

        -- Development starter WAI app serves /_dev/mail with sandboxed iframe & CSP
        let devEnv =
              baseEnv
                { config =
                    baseEnv.config
                      { appEnv = Development
                      , mail =
                          baseEnv.config.mail
                            { mailDriver = MailCaptureDir captureDir
                            , mailCaptureDir = captureDir
                            }
                      }
                }
        devApp <- mkStarterWaiApp devEnv
        rDevIndex <- sendGet devApp "/_dev/mail"
        simpleStatus rDevIndex `shouldBe` status200
        rDevHtml <- sendGet devApp ("/_dev/mail/" <> TE.encodeUtf8 meta.captureId <> "/html")
        simpleStatus rDevHtml `shouldBe` status200
        lookup "Content-Security-Policy" (simpleHeaders rDevHtml)
          `shouldSatisfy` maybe False ("sandbox" `BS.isInfixOf`)
        lookup "X-Frame-Options" (simpleHeaders rDevHtml) `shouldBe` Just "SAMEORIGIN"
        rDevTrav <- sendGet devApp "/_dev/mail/../.env"
        simpleStatus rDevTrav `shouldBe` status404

        -- Production starter WAI app leaves /_dev/mail completely unmounted (404)
        let prodEnv =
              baseEnv
                { config =
                    baseEnv.config
                      { appEnv = Production
                      , mail =
                          baseEnv.config.mail
                            { mailDriver = MailLog
                            , mailFromAddress = "noreply@editorial.example.com"
                            , mailCaptureDir = captureDir
                            }
                      }
                }
        prodApp <- mkStarterWaiApp prodEnv
        rProd <- sendGet prodApp "/_dev/mail"
        simpleStatus rProd `shouldBe` status404
        rProdDetail <- sendGet prodApp ("/_dev/mail/" <> TE.encodeUtf8 meta.captureId)
        simpleStatus rProdDetail `shouldBe` status404

    it "MT-01..MT-03: exercises Haskavel.Test.Mail scoped positive and negative assertions" $ do
      (env, handles) <- mkTestAppEnv
      let cm = handles.capturingMailer
      ctx <- either (fail . show) pure (mkMailRenderContext env.config)
      alice <- either (fail . show) pure (mkMailAddress "alice@example.test")

      -- MT-01: scoped isolation clears before and after block
      withScopedMailFake cm $ do
        assertNoMailSent cm
        runAppM env $
          sendMailableM
            ctx
            WelcomeMail {recipientAddress = alice, recipientName = "Alice", accountId = 5}
        assertMailCount 1 cm
        -- MT-02: positive assertions
        found <- findMailSentTo "alice@example.test" cm
        length found `shouldBe` 1
        msg <- assertMailSentTo "alice@example.test" cm
        assertMailFrom "\"Haskavel Test\" <noreply@example.test>" msg
        assertMailSubject "Welcome to Haskavel Test" msg
        assertMailSubjectContains "Welcome" msg
        assertMailHtmlContains "Hello Alice," msg
        assertMailHtmlNotContains "<script>" msg
        assertMailTextContains "Hello Alice," msg
        assertMailTextNotContains "<script>" msg
        assertMailIdempotencyKey "auth.welcome:5" msg
        _ <-
          assertCapturedMailMatches "welcome key" (\m -> m.mailIdempotencyKey == Just "auth.welcome:5") cm

        -- MT-03: negative assertions produce clear diagnostics
        expectFailureContaining "nobody@example.test" (assertMailSentTo "nobody@example.test" cm)
        expectFailureContaining "Wrong Subject" (assertMailSubject "Wrong Subject" msg)
        expectFailureContaining "missing-html-needle" (assertMailHtmlContains "missing-html-needle" msg)
        expectFailureContaining "missing-text-needle" (assertMailTextContains "missing-text-needle" msg)
        expectFailureContaining "Expected no emails" (assertNoMailSent cm)

      -- Cleared automatically upon exiting withScopedMailFake
      assertNoMailSent cm

  describe "Feature.MailSpec SQLite (MTX-01..MTX-05)" $ do
    it
      "MTX-01..MTX-05: verifies durable enqueue, rollback, dedup, post-commit, and out-of-tx relay on SQLite 3"
      $ do
        cfg <- defaultSqliteTestConfig
        withSqliteTestDb cfg runTransactionalMailDrills

  describe "Feature.MailSpec Postgres (MTX-01..MTX-05)" $ do
    it
      "MTX-01..MTX-05: verifies durable enqueue, rollback, dedup, post-commit, and out-of-tx relay on PostgreSQL 16"
      $ withIsolatedTestDb 4 runTransactionalMailDrills
