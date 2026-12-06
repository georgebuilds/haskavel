module AppMonadSpec (spec) where

import Control.Concurrent.Async (AsyncCancelled (..))
import Control.Exception (throwIO, try)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (ask)
import Data.Aeson (Value (..))
import Data.Aeson.KeyMap qualified as KM
import Data.Map.Strict qualified as Map
import Data.Time (UTCTime (..), fromGregorian, secondsToDiffTime)
import Haskavel.Config (CoreConfig (..))
import Haskavel.Core.App (
  AppEnv (..),
  AppHttpError (..),
  AppM,
  RequestContext (..),
  WebM,
  askAppEnv,
  askConfig,
  askRequestContext,
  flashError,
  flashErrors,
  flashNotice,
  flashOldInput,
  flashSuccess,
  hoistAppMToHandler,
  hoistWebMToHandler,
  liftApp,
  runAppM,
  runWebM,
 )
import Haskavel.Services (
  Clock (..),
  LogEntry (..),
  LogLevel (..),
  MailMessage (..),
  Mailer (..),
  Storage (..),
  StorageError (..),
  logWithClock,
  mkObjectKey,
  unObjectKey,
 )
import Haskavel.Test (
  TestHandles (..),
  advanceFakeClock,
  clearCapturedLogs,
  clearCapturedMail,
  mkTestAppEnv,
  mkTestRequestContext,
  readCapturedLogs,
  readCapturedMail,
  readStoredObjects,
 )
import Haskavel.Web.Session (FlashBag (..), emptyFlashBag, popFlashBag)
import Servant.Server (ServerError (..), runHandler)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "Haskavel.Core.App & Haskavel.Test (A-01..A-03, A-05)" $ do
  it "A-01: substitutes Clock, Logger, Mailer, and Storage via Haskavel.Test fakes in AppM" $ do
    (env, handles) <- mkTestAppEnv
    let appAction :: AppM (UTCTime, UTCTime)
        appAction = do
          e <- ask
          t0 <- liftIO e.clock.nowUtc
          liftIO (advanceFakeClock handles.fakeClock 90)
          t1 <- liftIO e.clock.nowUtc
          liftIO (logWithClock e.clock e.logger LogInfo (Just "req-1") "post.created" Map.empty)
          liftIO $
            e.mailer.sendMail
              MailMessage
                { mailTo = ["ada@example.com"]
                , mailFrom = Just "noreply@example.com"
                , mailSubject = "Post Created"
                , mailHtmlBody = "<p>Published</p>"
                , mailTextBody = "Published"
                , mailIdempotencyKey = Just "post-1"
                }
          case mkObjectKey "uploads/2026/post-1.txt" of
            Left err -> liftIO (fail ("Unexpected ObjectKey error: " <> show err))
            Right key -> do
              putRes <- liftIO (e.storage.storagePut key "hello world")
              liftIO (putRes `shouldBe` Right ())
              getRes <- liftIO (e.storage.storageGet key)
              liftIO (getRes `shouldBe` Right "hello world")
          pure (t0, t1)

    (t0, t1) <- runAppM env appAction
    t0 `shouldBe` UTCTime (fromGregorian 2026 12 4) (secondsToDiffTime 0)
    t1 `shouldBe` UTCTime (fromGregorian 2026 12 4) (secondsToDiffTime 90)

    logs <- readCapturedLogs handles.capturingLogger
    map (.logMessage) logs `shouldBe` ["post.created"]
    map (.logTimestamp) logs `shouldBe` [t1]
    clearCapturedLogs handles.capturingLogger
    readCapturedLogs handles.capturingLogger >>= (`shouldBe` [])

    mails <- readCapturedMail handles.capturingMailer
    map (.mailSubject) mails `shouldBe` ["Post Created"]
    clearCapturedMail handles.capturingMailer
    readCapturedMail handles.capturingMailer >>= (`shouldBe` [])

    stored <- readStoredObjects handles.inMemoryStorage
    Map.size stored `shouldBe` 1

  it
    "A-02: WebM accesses RequestContext, lifts AppM, writes flash bags, and popFlashBag clears after one read"
    $ do
      (env, _handles) <- mkTestAppEnv
      reqCtx <- mkTestRequestContext env
      let webAction :: WebM (String, String)
          webAction = do
            ctx <- askRequestContext
            cfg <- liftApp askConfig
            appEnv <- askAppEnv
            flashErrors (Map.singleton "title" "Title is required")
            flashNotice "Please review the form"
            flashError "Validation failed"
            flashOldInput
              ( Map.fromList
                  [ ("title", "Draft")
                  , ("password", "secret-should-be-stripped")
                  , ("api_key", "key-should-be-stripped")
                  ]
              )
            pure (show ctx.requestId, show (cfg.appName, appEnv.assetVersion))
      _ <- runWebM env reqCtx webAction
      (bag1, csrf1) <- popFlashBag reqCtx.sessionHandle
      csrf1 `shouldBe` reqCtx.csrfToken
      bag1.pendingErrors `shouldBe` KM.singleton "title" (String "Title is required")
      bag1.flashNotice `shouldBe` Just "Please review the form"
      bag1.flashError `shouldBe` Just "Validation failed"
      bag1.oldInput `shouldBe` Map.singleton "title" "Draft"

      -- Second read returns empty FlashBag
      (bag2, _) <- popFlashBag reqCtx.sessionHandle
      bag2 `shouldBe` emptyFlashBag

      -- flashSuccess sets success message and clears pending errors
      runWebM env reqCtx (flashSuccess "Saved!")
      (bag3, _) <- popFlashBag reqCtx.sessionHandle
      bag3.flashSuccess `shouldBe` Just "Saved!"

  it
    "A-03: hoistAppMToHandler and hoistWebMToHandler map AppHttpError and let AsyncCancelled propagate"
    $ do
      (env, _handles) <- mkTestAppEnv
      reqCtx <- mkTestRequestContext env

      let expectStatus :: Int -> AppHttpError -> IO ()
          expectStatus expectedCode err = do
            resApp <- runHandler (hoistAppMToHandler env (liftIO (throwIO err) :: AppM ()))
            case resApp of
              Right () -> expectationFailure ("Expected ServerError " <> show expectedCode)
              Left srvErr -> errHTTPCode srvErr `shouldBe` expectedCode

            resWeb <- runHandler (hoistWebMToHandler env reqCtx (liftIO (throwIO err) :: WebM ()))
            case resWeb of
              Right () -> expectationFailure ("Expected ServerError " <> show expectedCode)
              Left srvErr -> errHTTPCode srvErr `shouldBe` expectedCode

      expectStatus 404 (NotFoundError "Missing post")
      expectStatus 422 (ValidationError (Map.singleton "title" "Required"))
      expectStatus 401 (UnauthorizedError "Sign in required")
      expectStatus 403 (ForbiddenError "Insufficient permissions")
      expectStatus 409 (ConflictError "Already exists")
      expectStatus 504 (RequestTimeoutError 30)
      expectStatus 413 (PayloadTooLargeError 1048576)

      -- AsyncCancelled must NOT be swallowed by hoistAppMToHandler or hoistWebMToHandler
      appAsyncRes <-
        try @AsyncCancelled $
          runHandler (hoistAppMToHandler env (liftIO (throwIO AsyncCancelled) :: AppM ()))
      appAsyncRes `shouldSatisfy` either (const True) (const False)

      webAsyncRes <-
        try @AsyncCancelled $
          runHandler (hoistWebMToHandler env reqCtx (liftIO (throwIO AsyncCancelled) :: WebM ()))
      webAsyncRes `shouldSatisfy` either (const True) (const False)

  it "A-05: ObjectKey rejects path traversal, absolute paths, empty strings, and NUL bytes" $ do
    (unObjectKey <$> mkObjectKey "uploads/2026/post-1.png") `shouldBe` Right "uploads/2026/post-1.png"
    mkObjectKey "../secret" `shouldSatisfy` isInvalidObjectKey
    mkObjectKey "/etc/passwd" `shouldSatisfy` isInvalidObjectKey
    mkObjectKey "" `shouldSatisfy` isInvalidObjectKey
    mkObjectKey "   " `shouldSatisfy` isInvalidObjectKey
    mkObjectKey "uploads/evil\0.png" `shouldSatisfy` isInvalidObjectKey
  where
    isInvalidObjectKey (Left (InvalidObjectKey _)) = True
    isInvalidObjectKey _ = False
