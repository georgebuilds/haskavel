module Feature.OperationalChaosSpec (spec) where

import Control.Concurrent (
  newEmptyMVar,
  putMVar,
  takeMVar,
  threadDelay,
 )
import Control.Concurrent.Async (Async, async, cancel, concurrently, wait)
import Control.Concurrent.STM (atomically, modifyTVar', newTVarIO, readTVarIO)
import Control.Exception (IOException, bracket, finally, try)
import Control.Monad (forM, forM_, void)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (Value (..), eitherDecodeStrict, encode, object, (.=))
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy qualified as LBS
import Data.Char (isHexDigit, isLower, toLower)
import Data.Int (Int64)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Pool (withResource)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime (..), diffUTCTime, fromGregorian, getCurrentTime, secondsToDiffTime)
import Database.Persist (insert)
import Database.Persist.Sql (fromSqlKey)
import Database.PostgreSQL.Simple (Only (..))
import Database.PostgreSQL.Simple qualified as PG
import Haskavel.Auth.Password (PasswordHasher (..))
import Haskavel.Config.Secret (exposeDatabaseUrl)
import Haskavel.Core.App (AppEnv (..))
import Haskavel.Data.Migrations (MigrationConfig (..), withMigrationConnection)
import Haskavel.Data.Tx (extractSimpleConn, runSql, runTxPool)
import Haskavel.Jobs (
  EnqueueOptions (..),
  JobEnvelope (..),
  JobId (..),
  JobStatus (..),
  completeJobPg,
  defaultEnqueueOptions,
  enqueueRawJobTx,
  parseJobIdInt64,
  renewJobLeasePg,
 )
import Haskavel.Schedule (
  CronExpr,
  OverlapPolicy (..),
  ScheduleExecutionMode (..),
  ScheduleRunOutcome (..),
  ScheduleRunStatus (..),
  ScheduleTickSummary (..),
  ScheduledTask (..),
  emptyScheduleRegistry,
  parseCronExpr,
  registerScheduledTask,
  runDueTasksOnce,
  schedulerOverlapLockClassId,
 )
import Haskavel.Test (
  TestDbConfig (..),
  TestDbEnv (..),
  TestHandles (..),
  advanceFakeClock,
  assertJobStatus,
  defaultTestDbConfig,
  fetchJobEnvelope,
  setFakeClockTime,
  withEmptyTestSchema,
  withIsolatedDbTest,
 )
import Models.Accounts (AccountRecord (..), AccountRecordId)
import Models.Publishing (PostRecord (..), PostRecordId)
import Network.Socket (
  AddrInfo (..),
  AddrInfoFlag (AI_PASSIVE),
  SocketOption (ReuseAddr),
  SocketType (Stream),
  bind,
  close,
  connect,
  defaultHints,
  getAddrInfo,
  openSocket,
  setSocketOption,
  socketPort,
 )
import Network.Socket.ByteString (recv, sendAll)
import Numeric (readHex)
import Support.MigrationHarness (
  CliResult (..),
  advisoryLockCount,
  canonicalMigrationFiles,
  jsonArray,
  jsonInt,
  jsonText,
  queryScalarInt,
  runProcessCapture,
  runStarterCli,
  schemaArgs,
  stdoutJson,
  tableExists,
  withMigrationsCopy,
 )
import System.Directory (doesFileExist, findExecutable, getCurrentDirectory, removeFile)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Signals (sigKILL, sigTERM, signalProcess)
import System.Process (
  CreateProcess (..),
  ProcessHandle,
  StdStream (..),
  createProcess,
  getPid,
  getProcessExitCode,
  proc,
  terminateProcess,
  waitForProcess,
 )
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)
import Text.Read (readMaybe)

data RawHttpResponse = RawHttpResponse
  { rawStatus :: !Int
  , rawHeaders :: ![(ByteString, ByteString)]
  , rawBody :: !ByteString
  }
  deriving stock (Eq, Show)

data SpawnedProc = SpawnedProc
  { spHandle :: !ProcessHandle
  , spStdout :: !(Async ByteString)
  , spStderr :: !(Async ByteString)
  }

requireBin :: String -> IO FilePath
requireBin name = do
  mPath <- findExecutable name
  case mPath of
    Just p -> pure p
    Nothing -> fail ("Executable not found on PATH: " <> name)

s3DriverStubEnv :: [(String, String)]
s3DriverStubEnv =
  [ ("S3_ENDPOINT", "http://127.0.0.1:9000")
  , ("S3_REGION", "us-east-1")
  , ("S3_BUCKET", "haskavel-dev")
  , ("S3_ACCESS_KEY_ID", "minioadmin")
  , ("S3_SECRET_ACCESS_KEY", "minioadmin")
  ]

dbEnvFor :: TestDbEnv -> [(String, String)]
dbEnvFor tenv =
  [ ("APP_ENV", "test")
  , ("DATABASE_URL", T.unpack (TE.decodeUtf8Lenient (exposeDatabaseUrl tenv.scopedUrl)))
  ]
    <> s3DriverStubEnv

spawnSubprocess :: FilePath -> [String] -> [(String, String)] -> IO SpawnedProc
spawnSubprocess bin args overrides = do
  here <- getCurrentDirectory
  baseEnv <- getEnvironment
  let dropped = ["HASKAVEL_ENV_FILE"] <> map fst overrides
      childEnv = overrides <> [kv | kv@(k, _) <- baseEnv, k `notElem` dropped]
  (_, mOut, mErr, ph) <-
    createProcess
      (proc bin args)
        { env = Just childEnv
        , cwd = Just here
        , std_in = NoStream
        , std_out = CreatePipe
        , std_err = CreatePipe
        }
  case (mOut, mErr) of
    (Just hOut, Just hErr) -> do
      outA <- async (BS.hGetContents hOut)
      errA <- async (BS.hGetContents hErr)
      pure SpawnedProc {spHandle = ph, spStdout = outA, spStderr = errA}
    _ -> do
      terminateProcess ph
      _ <- waitForProcess ph
      fail ("Missing pipes for spawned process: " <> bin)

collectSubprocess :: SpawnedProc -> IO CliResult
collectSubprocess sp = do
  rc <- waitForProcess sp.spHandle
  (outB, errB) <- concurrently (wait sp.spStdout) (wait sp.spStderr)
  pure CliResult {exitCode = rc, stdoutBytes = outB, stderrBytes = errB}

cleanupSubprocess :: SpawnedProc -> IO ()
cleanupSubprocess sp = do
  mRc <- getProcessExitCode sp.spHandle
  case mRc of
    Just _ -> pure ()
    Nothing -> do
      mPid <- getPid sp.spHandle
      forM_ mPid (signalProcess sigTERM)
      threadDelay 100_000
      mRc2 <- getProcessExitCode sp.spHandle
      case mRc2 of
        Just _ -> pure ()
        Nothing -> do
          forM_ mPid (signalProcess sigKILL)
          void (waitForProcess sp.spHandle)
  cancel sp.spStdout
  cancel sp.spStderr

findFreePort :: IO Int
findFreePort = do
  let hints = defaultHints {addrFlags = [AI_PASSIVE], addrSocketType = Stream}
  addrs <- getAddrInfo (Just hints) (Just "127.0.0.1") (Just "0")
  case addrs of
    [] -> fail "Unable to resolve 127.0.0.1"
    (addr : _) ->
      bracket (openSocket addr) close $ \sock -> do
        setSocketOption sock ReuseAddr 1
        bind sock (addrAddress addr)
        fromIntegral <$> socketPort sock

httpRequestRaw ::
  Int ->
  ByteString ->
  ByteString ->
  [(ByteString, ByteString)] ->
  ByteString ->
  IO (Either IOException RawHttpResponse)
httpRequestRaw port method path hdrs body =
  try @IOException $ do
    let hints = defaultHints {addrSocketType = Stream}
    addrs <- getAddrInfo (Just hints) (Just "127.0.0.1") (Just (show port))
    case addrs of
      [] -> fail "Unable to resolve 127.0.0.1"
      (addr : _) ->
        bracket (openSocket addr) close $ \sock -> do
          connect sock (addrAddress addr)
          let hasContentLen = any (\(k, _) -> lowerBS k == "content-length") hdrs
              baseHdrs =
                [ ("Host", "127.0.0.1:" <> BS8.pack (show port))
                , ("Connection", "close")
                ]
                  <> [("Content-Length", BS8.pack (show (BS.length body))) | not hasContentLen && not (BS.null body)]
                  <> hdrs
              headerBlock =
                BS.concat [k <> ": " <> v <> "\r\n" | (k, v) <- baseHdrs]
              wireReq =
                method <> " " <> path <> " HTTP/1.1\r\n" <> headerBlock <> "\r\n" <> body
          sendAll sock wireReq
          rawBytes <- readAll sock
          parseRawHttpResponse rawBytes
  where
    readAll sock = go []
      where
        go acc = do
          chunk <- recv sock 4096
          if BS.null chunk
            then pure (BS.concat (reverse acc))
            else go (chunk : acc)

lowerBS :: ByteString -> ByteString
lowerBS = BS8.map toLower

parseRawHttpResponse :: ByteString -> IO RawHttpResponse
parseRawHttpResponse raw =
  case BS.breakSubstring "\r\n\r\n" raw of
    (headPart, rest)
      | BS.null rest ->
          fail ("Malformed HTTP response (missing header terminator): " <> show (BS.take 200 raw))
      | otherwise -> do
          let bodyRaw = BS.drop 4 rest
              headerLines = splitCrlf headPart
          case headerLines of
            [] -> fail "Empty HTTP response status line"
            (statusLine : hdrLines) -> do
              let parts = BS8.words statusLine
                  code =
                    case parts of
                      (_ : codeBs : _) -> fromMaybe 0 (readMaybe @Int (BS8.unpack codeBs))
                      _ -> 0
                  parsedHdrs = mapMaybe parseHeaderLine hdrLines
                  isChunked =
                    any
                      (\(k, v) -> lowerBS k == "transfer-encoding" && "chunked" `BS.isInfixOf` lowerBS v)
                      parsedHdrs
                  decodedBody = if isChunked then decodeChunkedBody bodyRaw else bodyRaw
              pure RawHttpResponse {rawStatus = code, rawHeaders = parsedHdrs, rawBody = decodedBody}
  where
    splitCrlf bs =
      case BS.breakSubstring "\r\n" bs of
        (line, remBs)
          | BS.null remBs -> [line | not (BS.null line)]
          | otherwise -> line : splitCrlf (BS.drop 2 remBs)

    parseHeaderLine line =
      case BS8.break (== ':') line of
        (k, v)
          | BS.null v -> Nothing
          | otherwise -> Just (BS8.strip k, BS8.strip (BS.drop 1 v))

decodeChunkedBody :: ByteString -> ByteString
decodeChunkedBody = go []
  where
    go acc bs =
      case BS.breakSubstring "\r\n" bs of
        (lenHex, rest)
          | BS.null rest -> BS.concat (reverse acc)
          | otherwise ->
              let cleanHex = BS8.unpack (BS8.takeWhile (/= ';') (BS8.strip lenHex))
               in case readHex cleanHex of
                    [(0, _)] -> BS.concat (reverse acc)
                    [(n, _)] ->
                      let payloadAndRest = BS.drop 2 rest
                          chunk = BS.take n payloadAndRest
                          afterChunk = BS.drop (n + 2) payloadAndRest
                       in go (chunk : acc) afterChunk
                    _ -> BS.concat (reverse acc)

lookupHeaderCI :: ByteString -> [(ByteString, ByteString)] -> Maybe ByteString
lookupHeaderCI target =
  let needle = lowerBS target
   in foldr (\(k, v) acc -> if lowerBS k == needle then Just v else acc) Nothing

extractSetCookies :: [(ByteString, ByteString)] -> [(ByteString, ByteString)]
extractSetCookies hdrs =
  [ (BS8.strip k, BS8.strip (BS.drop 1 v))
  | (hk, hv) <- hdrs
  , lowerBS hk == "set-cookie"
  , let firstPair = BS8.takeWhile (/= ';') hv
  , let (k, v) = BS8.break (== '=') firstPair
  , not (BS.null v)
  ]

mergeCookies ::
  [(ByteString, ByteString)] -> [(ByteString, ByteString)] -> [(ByteString, ByteString)]
mergeCookies old new =
  let newKeys = map fst new
   in filter (\(k, _) -> k `notElem` newKeys) old <> new

cookieHeaderValue :: [(ByteString, ByteString)] -> ByteString
cookieHeaderValue pairs = BS.intercalate "; " [k <> "=" <> v | (k, v) <- pairs]

waitForHttp200 :: Int -> ByteString -> Int -> IO ()
waitForHttp200 port path maxWaitMs = go 0
  where
    stepMs = 50
    go elapsed
      | elapsed >= maxWaitMs =
          fail ("Timed out waiting for HTTP 200 on port " <> show port <> " " <> BS8.unpack path)
      | otherwise = do
          res <- httpRequestRaw port "GET" path [] ""
          case res of
            Right r | r.rawStatus == 200 -> pure ()
            _ -> do
              threadDelay (stepMs * 1000)
              go (elapsed + stepMs)

waitForFile :: FilePath -> Int -> IO Bool
waitForFile fp maxWaitMs = go 0
  where
    stepMs = 25
    go elapsed
      | elapsed >= maxWaitMs = pure False
      | otherwise = do
          exists <- doesFileExist fp
          if exists
            then pure True
            else do
              threadDelay (stepMs * 1000)
              go (elapsed + stepMs)

waitUntil :: Int -> IO Bool -> IO Bool
waitUntil maxWaitMs predAct = go 0
  where
    stepMs = 50
    go elapsed
      | elapsed >= maxWaitMs = pure False
      | otherwise = do
          ok <- predAct
          if ok
            then pure True
            else do
              threadDelay (stepMs * 1000)
              go (elapsed + stepMs)

parseJsonLines :: ByteString -> [Value]
parseJsonLines raw =
  [ val
  | line <- BS8.lines raw
  , let trimmed = BS8.strip line
  , not (BS.null trimmed)
  , Right val <- [eitherDecodeStrict trimmed]
  ]

mustCron :: Text -> IO CronExpr
mustCron raw =
  case parseCronExpr raw of
    Right c -> pure c
    Left err -> fail ("Invalid cron expr: " <> show err)

mkUtc :: Integer -> Int -> Int -> Int -> Int -> Int -> UTCTime
mkUtc y m d hh mm ss =
  UTCTime (fromGregorian y m d) (secondsToDiffTime (fromIntegral (hh * 3600 + mm * 60 + ss)))

seedEditorAndDraftPost ::
  TestDbEnv ->
  Text ->
  Text ->
  Text ->
  IO (AccountRecordId, PostRecordId)
seedEditorAndDraftPost tenv email password slug = do
  let t0 = UTCTime (fromGregorian 2026 12 5) (secondsToDiffTime 100)
  pwdHash <- tenv.appEnv.passwordHasher.hashPassword password >>= either (fail . show) pure
  res <- runTxPool tenv.dbPool $ do
    acctKey <-
      runSql $
        insert
          AccountRecord
            { accountRecordEmail = email
            , accountRecordDisplayName = "Chaos Editor"
            , accountRecordRoleTag = "editor"
            , accountRecordPasswordHash = pwdHash
            , accountRecordEmailVerifiedAt = Just t0
            , accountRecordUpdatedAt = t0
            , accountRecordCreatedAt = t0
            }
    postKey <-
      runSql $
        insert
          PostRecord
            { postRecordAuthorId = acctKey
            , postRecordSlug = slug
            , postRecordTitle = "Chaos Drill Draft Post"
            , postRecordSubtitle = Just "Operational Chaos"
            , postRecordEditorId = Nothing
            , postRecordBody = "Verified draft post body ready for publishing."
            , postRecordStatusTag = "Draft"
            , postRecordScheduledFor = Nothing
            , postRecordPublishedAt = Nothing
            , postRecordReviewerId = Nothing
            , postRecordEmbargoDate = Nothing
            , postRecordWordBudget = 1200
            , postRecordVersion = 1
            , postRecordUpdatedAt = t0
            }
    pure (Right (acctKey, postKey) :: Either Text (AccountRecordId, PostRecordId))
  either (fail . T.unpack) pure res

loginViaApi :: Int -> Text -> Text -> IO [(ByteString, ByteString)]
loginViaApi port email password = do
  rGet <- httpRequestRaw port "GET" "/login" [] "" >>= either (fail . show) pure
  rGet.rawStatus `shouldBe` 200
  let cookies0 = extractSetCookies rGet.rawHeaders
      xsrf0 = fromMaybe "" (lookup "XSRF-TOKEN" cookies0)
      origin = "http://127.0.0.1:" <> BS8.pack (show port)
      loginBody = LBS.toStrict (encode (object ["email" .= email, "password" .= password]))
  rLogin <-
    httpRequestRaw
      port
      "POST"
      "/api/auth/login"
      [ ("Content-Type", "application/json")
      , ("Accept", "application/json")
      , ("Origin", origin)
      , ("Cookie", cookieHeaderValue cookies0)
      , ("X-XSRF-TOKEN", xsrf0)
      ]
      loginBody
      >>= either (fail . show) pure
  rLogin.rawStatus `shouldBe` 200
  pure (mergeCookies cookies0 (extractSetCookies rLogin.rawHeaders))

spec :: Spec
spec = describe "Postgres Feature.OperationalChaosSpec (CH-01..CH-07)" $ do
  it
    "CH-01: concurrent deployers serialize on lock 1819436652 and failing migration rolls back cleanly with 0 drift"
    $ do
      cfg <- defaultTestDbConfig
      withEmptyTestSchema cfg $ \baseMigCfg _ ->
        withMigrationsCopy canonicalMigrationFiles $ \dir -> do
          let migArgs = ["migrate", "--json"] <> schemaArgs baseMigCfg (Just dir)
          (rA, rB) <- concurrently (runStarterCli baseMigCfg migArgs) (runStarterCli baseMigCfg migArgs)
          rA.exitCode `shouldBe` ExitSuccess
          rB.exitCode `shouldBe` ExitSuccess
          jA <- stdoutJson rA
          jB <- stdoutJson rB
          let appliedA = fromMaybe (-1) (jsonInt ["appliedCount"] jA)
              appliedB = fromMaybe (-1) (jsonInt ["appliedCount"] jB)
              expectedCount = length canonicalMigrationFiles
          appliedA + appliedB `shouldBe` expectedCount
          (appliedA == expectedCount || appliedB == expectedCount) `shouldBe` True
          histCnt <- queryScalarInt baseMigCfg "SELECT count(*)::int FROM schema_migrations"
          histCnt `shouldBe` expectedCount
          advisoryLockCount baseMigCfg >>= (`shouldBe` 0)

          -- Inject a deliberately failing transactional migration that attempts DDL before erroring
          let badMigPath = dir </> "9999_ch01_failing_drill.sql"
          writeFile
            badMigPath
            "CREATE TABLE ch01_partial_canary (id INT NOT NULL);\nSELECT 1 / 0;\n"
          rFail <- runStarterCli baseMigCfg migArgs
          rFail.exitCode `shouldSatisfy` (/= ExitSuccess)
          tableExists baseMigCfg "ch01_partial_canary" >>= (`shouldBe` False)
          queryScalarInt baseMigCfg "SELECT count(*)::int FROM schema_migrations"
            >>= (`shouldBe` expectedCount)
          advisoryLockCount baseMigCfg >>= (`shouldBe` 0)

          -- Remove broken migration, re-run migrate, and verify zero schema drift
          removeFile badMigPath
          rRecover <- runStarterCli baseMigCfg migArgs
          rRecover.exitCode `shouldBe` ExitSuccess
          jRecover <- stdoutJson rRecover
          jsonInt ["appliedCount"] jRecover `shouldBe` Just 0

          rDrift <-
            runStarterCli
              baseMigCfg
              (["migrate:check-drift", "--json"] <> schemaArgs baseMigCfg Nothing)
          rDrift.exitCode `shouldBe` ExitSuccess
          jDrift <- stdoutJson rDrift
          jsonArray ["findings"] jDrift `shouldBe` []

  it
    "CH-02: 24 jobs across competing workers survive mid-job SIGKILL with lease takeover, fencing, and 0 lost jobs"
    $ do
      baseCfg <- defaultTestDbConfig
      let cfg = baseCfg {maxConnections = 10}
      withIsolatedDbTest cfg $ \tenv ->
        withSystemTempDirectory "haskavel-ch02" $ \tmpDir -> do
          let readyPath = tmpDir </> "worker-a.ready"
              firstPayload =
                object
                  [ "attempt1SleepMs" .= (6000 :: Int)
                  , "readyFile" .= readyPath
                  , "sleepMs" .= (20 :: Int)
                  ]
          jid1 <-
            runTxPool
              tenv.dbPool
              ( enqueueRawJobTx
                  "default"
                  "test.sleep_drill"
                  1
                  firstPayload
                  (defaultEnqueueOptions {enqMaxAttempts = Just 3})
                  3
                  30
              )
              >>= either (fail . show) pure

          cliBin <- requireBin "starter-cli"
          bracket
            ( spawnSubprocess
                cliBin
                [ "queue:work"
                , "--queue"
                , "default"
                , "--concurrency"
                , "1"
                , "--lease-seconds"
                , "2"
                , "--poll-ms"
                , "50"
                ]
                (dbEnvFor tenv)
            )
            cleanupSubprocess
            $ \workerA -> do
              startedA <- waitForFile readyPath 10000
              startedA `shouldBe` True

              -- Capture Worker A's locked_by identity before SIGKILL for fencing proof
              mBeforeKill <- fetchJobEnvelope tenv.dbPool jid1
              fmap (.jobEnvStatus) mBeforeKill `shouldBe` Just JobLocked
              killedWorkerId <-
                case mBeforeKill >>= (.jobEnvLockedBy) of
                  Just wid -> pure wid
                  Nothing -> fail "Expected locked_by on claimed job before SIGKILL"

              -- Enqueue 23 additional sibling jobs (24 total) and start competing Worker B
              forM_ ([2 .. 24] :: [Int]) $ \_ -> do
                let sibPayload = object ["sleepMs" .= (15 :: Int)]
                void $
                  runTxPool
                    tenv.dbPool
                    (enqueueRawJobTx "default" "test.sleep_drill" 1 sibPayload defaultEnqueueOptions 3 30)
                    >>= either (fail . show) pure

              bracket
                ( spawnSubprocess
                    cliBin
                    [ "queue:work"
                    , "--queue"
                    , "default"
                    , "--concurrency"
                    , "4"
                    , "--lease-seconds"
                    , "5"
                    , "--poll-ms"
                    , "50"
                    , "--json"
                    ]
                    (dbEnvFor tenv)
                )
                cleanupSubprocess
                $ \workerB -> do
                  -- Kill Worker A mid-job with real OS SIGKILL
                  mPidA <- getPid workerA.spHandle
                  pidA <- maybe (fail "Missing Worker A PID") pure mPidA
                  signalProcess sigKILL pidA
                  void (collectSubprocess workerA)

                  -- Wait until Worker B completes all 24 jobs (including reclaiming Job #1 after 2s lease expiry)
                  allDone <-
                    waitUntil 12000 $
                      withResource tenv.dbPool $ \backend -> do
                        conn <- extractSimpleConn backend
                        [Only cnt] <-
                          PG.query_ conn "SELECT count(*)::int FROM job_queue WHERE status = 'completed'" :: IO [Only Int]
                        pure (cnt == 24)
                  allDone `shouldBe` True

                  -- Gracefully stop Worker B
                  mPidB <- getPid workerB.spHandle
                  pidB <- maybe (fail "Missing Worker B PID") pure mPidB
                  signalProcess sigTERM pidB
                  resB <- collectSubprocess workerB
                  resB.exitCode `shouldBe` ExitSuccess

                  -- Verify exact 24/24 completed, 0 failed/locked/queued, and killed Worker A is fenced out
                  (completedCnt, nonCompletedCnt) <-
                    withResource tenv.dbPool $ \backend -> do
                      conn <- extractSimpleConn backend
                      [Only c1] <-
                        PG.query_ conn "SELECT count(*)::int FROM job_queue WHERE status = 'completed'" :: IO [Only Int]
                      [Only c2] <-
                        PG.query_ conn "SELECT count(*)::int FROM job_queue WHERE status <> 'completed'" :: IO [Only Int]
                      pure (c1, c2)
                  completedCnt `shouldBe` 24
                  nonCompletedCnt `shouldBe` 0

                  mDone1 <- fetchJobEnvelope tenv.dbPool jid1
                  fmap (.jobEnvStatus) mDone1 `shouldBe` Just JobCompleted
                  fmap (.jobEnvAttempts) mDone1 `shouldBe` Just 2
                  renewJobLeasePg tenv.dbPool jid1 killedWorkerId 60 >>= (`shouldBe` False)
                  completeJobPg tenv.dbPool jid1 killedWorkerId >>= (`shouldBe` False)

  it
    "CH-03: poison job quarantines to failed without starving siblings, lists in queue:failed, and recovers via queue:retry"
    $ do
      cfg <- defaultTestDbConfig
      withIsolatedDbTest cfg $ \tenv ->
        withSystemTempDirectory "haskavel-ch03" $ \tmpDir -> do
          let faultFile = tmpDir </> "fault.active"
          writeFile faultFile "down"
          let poisonPayload = object ["sleepMs" .= (10 :: Int), "failIfFile" .= faultFile]
              healthyPayload = object ["sleepMs" .= (10 :: Int)]
          poisonJid <-
            runTxPool
              tenv.dbPool
              ( enqueueRawJobTx
                  "default"
                  "test.sleep_drill"
                  1
                  poisonPayload
                  (defaultEnqueueOptions {enqMaxAttempts = Just 2})
                  2
                  30
              )
              >>= either (fail . show) pure
          siblingJids <-
            forM ([1 .. 3] :: [Int]) $ \_ ->
              runTxPool
                tenv.dbPool
                (enqueueRawJobTx "default" "test.sleep_drill" 1 healthyPayload defaultEnqueueOptions 3 30)
                >>= either (fail . show) pure

          cliBin <- requireBin "starter-cli"
          here <- getCurrentDirectory
          let runCli args = runProcessCapture cliBin args (dbEnvFor tenv) (Just here)

          -- Pass 1: healthy siblings complete while poison job enters retry
          r1 <- runCli ["queue:work", "--queue", "default", "--once", "--json"]
          r1.exitCode `shouldBe` ExitSuccess
          j1 <- stdoutJson r1
          jsonInt ["succeeded"] j1 `shouldBe` Just 3
          jsonInt ["retried"] j1 `shouldBe` Just 1
          forM_ siblingJids $ \sjid -> assertJobStatus tenv.dbPool sjid JobCompleted
          assertJobStatus tenv.dbPool poisonJid JobRetry

          -- Make retry due immediately and exhaust max_attempts -> quarantined as failed
          poisonRowId <- either (fail . show) pure (parseJobIdInt64 poisonJid)
          withResource tenv.dbPool $ \backend -> do
            conn <- extractSimpleConn backend
            void $
              PG.execute
                conn
                "UPDATE job_queue SET run_at = now() - interval '5 seconds' WHERE id = ?"
                (Only poisonRowId)

          r2 <- runCli ["queue:work", "--queue", "default", "--once", "--json"]
          r2.exitCode `shouldBe` ExitSuccess
          j2 <- stdoutJson r2
          jsonInt ["failed"] j2 `shouldBe` Just 1
          assertJobStatus tenv.dbPool poisonJid JobFailed

          -- Inspect with queue:failed --json
          rFailed <- runCli ["queue:failed", "--queue", "default", "--json"]
          rFailed.exitCode `shouldBe` ExitSuccess
          jFailed <- stdoutJson rFailed
          case jsonArray ["failedJobs"] jFailed of
            [entry] -> do
              jsonText ["id"] entry `shouldBe` Just poisonJid.unJobId
              jsonText ["lastError", "kind"] entry `shouldBe` Just "transient"
            other -> expectationFailure ("Expected 1 failed job in queue:failed, got: " <> show other)

          -- Fix fault condition, run queue:retry <id> --json, and complete cleanly
          removeFile faultFile
          rRetry <- runCli ["queue:retry", T.unpack poisonJid.unJobId, "--json"]
          rRetry.exitCode `shouldBe` ExitSuccess
          jRetry <- stdoutJson rRetry
          jsonInt ["retriedCount"] jRetry `shouldBe` Just 1

          r3 <- runCli ["queue:work", "--queue", "default", "--once", "--json"]
          r3.exitCode `shouldBe` ExitSuccess
          j3 <- stdoutJson r3
          jsonInt ["succeeded"] j3 `shouldBe` Just 1
          assertJobStatus tenv.dbPool poisonJid JobCompleted

  it
    "CH-04: dual scheduler leadership (1819436653), SkipIfRunning overlap lock (1819436654), and crash takeover"
    $ do
      baseCfg <- defaultTestDbConfig
      let cfg = baseCfg {maxConnections = 10}
      withIsolatedDbTest cfg $ \tenv -> do
        setFakeClockTime tenv.testHandles.fakeClock (mkUtc 2026 12 5 14 0 5)
        execCountVar <- newTVarIO (0 :: Int)
        everyMin <- mustCron "* * * * *"
        let task =
              ScheduledTask
                { taskName = "chaos.ch04.leader"
                , taskDescription = "Dual scheduler leadership and overlap drill"
                , taskCron = everyMin
                , taskOverlapPolicy = SkipIfRunning
                , taskLeaseSeconds = 60
                , taskAction = \_ -> liftIO $ do
                    threadDelay 120_000
                    atomically (modifyTVar' execCountVar (+ 1))
                }
        reg <- either (fail . show) pure (registerScheduledTask task emptyScheduleRegistry)

        -- 1. Two concurrent scheduler evaluators on the exact same due tick -> count 1
        (sA, sB) <-
          concurrently
            (runDueTasksOnce tenv.appEnv ScheduleDistributedPostgres reg)
            (runDueTasksOnce tenv.appEnv ScheduleDistributedPostgres reg)
        readTVarIO execCountVar >>= (`shouldBe` 1)
        (sA.tickAcquiredLeadership || sB.tickAcquiredLeadership) `shouldBe` True
        rows1 <-
          withResource tenv.dbPool $ \backend -> do
            conn <- extractSimpleConn backend
            PG.query
              conn
              "SELECT status FROM scheduled_task_run WHERE task_name = ?"
              (Only ("chaos.ch04.leader" :: Text)) ::
              IO [Only Text]
        rows1 `shouldBe` [Only "succeeded"]

        -- 2. Active SkipIfRunning holder on 1819436654 causes next minute tick to record RunSkippedOverlap
        enteredVar <- newEmptyMVar
        releaseVar <- newEmptyMVar
        holderAsync <- async $
          withResource tenv.dbPool $ \backend -> do
            conn <- extractSimpleConn backend
            [Only locked] <-
              PG.query
                conn
                "SELECT pg_try_advisory_lock(?::int4, hashtext(?::text))"
                (schedulerOverlapLockClassId, "chaos.ch04.leader" :: Text) ::
                IO [Only Bool]
            locked `shouldBe` True
            void $
              PG.execute
                conn
                "INSERT INTO scheduled_task_run (task_name, scheduled_for, status, worker_node, correlation_id, started_at, lease_expires_at) \
                \VALUES (?, ?, 'running', 'sched-a', 'ch04_overlap_1', ?, ?)"
                ( "chaos.ch04.leader" :: Text
                , mkUtc 2026 12 5 14 1 0
                , mkUtc 2026 12 5 14 1 0
                , mkUtc 2026 12 5 14 5 0
                )
            putMVar enteredVar ()
            takeMVar releaseVar
            void $
              PG.execute
                conn
                "UPDATE scheduled_task_run SET status = 'succeeded', finished_at = ? WHERE correlation_id = 'ch04_overlap_1'"
                (Only (mkUtc 2026 12 5 14 2 30))
            _ <-
              PG.query
                conn
                "SELECT pg_advisory_unlock(?::int4, hashtext(?::text))"
                (schedulerOverlapLockClassId, "chaos.ch04.leader" :: Text) ::
                IO [Only Bool]
            pure ()
        takeMVar enteredVar
        advanceFakeClock tenv.testHandles.fakeClock 120
        overlapTick <- runDueTasksOnce tenv.appEnv ScheduleDistributedPostgres reg
        map (.outcomeStatus) overlapTick.tickOutcomes `shouldBe` [RunSkippedOverlap]
        putMVar releaseVar ()
        wait holderAsync

        -- 3. Simulated crashed holder with expired lease -> transitions to timed_out and takes over
        let tCrash = mkUtc 2026 12 5 14 10 0
            tExp = mkUtc 2026 12 5 14 11 0
            tTakeover = mkUtc 2026 12 5 14 12 0
        setFakeClockTime tenv.testHandles.fakeClock tTakeover
        withResource tenv.dbPool $ \backend -> do
          conn <- extractSimpleConn backend
          void $
            PG.execute
              conn
              "INSERT INTO scheduled_task_run (task_name, scheduled_for, status, worker_node, correlation_id, started_at, lease_expires_at) \
              \VALUES (?, ?, 'running', 'crashed-sched', 'ch04_crashed', ?, ?)"
              ("chaos.ch04.leader" :: Text, tCrash, tCrash, tExp)
        takeoverTick <- runDueTasksOnce tenv.appEnv ScheduleDistributedPostgres reg
        map (.outcomeStatus) takeoverTick.tickOutcomes `shouldBe` [RunSucceeded]
        readTVarIO execCountVar >>= (`shouldBe` 2)
        crashedStatus <-
          withResource tenv.dbPool $ \backend -> do
            conn <- extractSimpleConn backend
            PG.query
              conn
              "SELECT status FROM scheduled_task_run WHERE correlation_id = 'ch04_crashed'"
              () ::
              IO [Only Text]
        crashedStatus `shouldBe` [Only "timed_out"]

  it "CH-05: two independent live application subprocesses share one PostgreSQL 16 rate-limit ceiling" $ do
    baseCfg <- defaultTestDbConfig
    let cfg = baseCfg {maxConnections = 10}
    withIsolatedDbTest cfg $ \tenv -> do
      appBin <- requireBin "application"
      portA <- findFreePort
      portB <- findFreePort
      let sharedLimit = 6
          envForPort p =
            dbEnvFor tenv
              <> [ ("HTTP_HOST", "127.0.0.1")
                 , ("PORT", show p)
                 , ("APP_BASE_URL", "http://127.0.0.1:" <> show p)
                 , ("RATE_LIMIT_DRIVER", "postgres")
                 , ("RATE_LIMIT_API_MAX_REQUESTS", show sharedLimit)
                 , ("RATE_LIMIT_API_WINDOW_SECONDS", "60")
                 , ("LOG_LEVEL", "warn")
                 ]
      bracket (spawnSubprocess appBin [] (envForPort portA)) cleanupSubprocess $ \webA ->
        bracket (spawnSubprocess appBin [] (envForPort portB)) cleanupSubprocess $ \webB -> do
          waitForHttp200 portA "/healthz" 10000
          waitForHttp200 portB "/healthz" 10000

          -- Send 10 requests round-robin across portA and portB -> exact 6x 200 then 4x 429 + Retry-After
          responses <-
            forM ([1 .. 10] :: [Int]) $ \idx -> do
              let targetPort = if odd idx then portA else portB
              httpRequestRaw targetPort "GET" "/api/health" [] "" >>= either (fail . show) pure
          map (.rawStatus) (take sharedLimit responses) `shouldBe` replicate sharedLimit 200
          forM_ (drop sharedLimit responses) $ \resp -> do
            resp.rawStatus `shouldBe` 429
            lookupHeaderCI "retry-after" resp.rawHeaders `shouldSatisfy` maybe False (not . BS.null)

          -- Health and readiness probes stay exempt on BOTH instances even after rate limit exhaustion
          forM_ [portA, portB] $ \p -> do
            hz <- httpRequestRaw p "GET" "/healthz" [] "" >>= either (fail . show) pure
            hz.rawStatus `shouldBe` 200
            rz <- httpRequestRaw p "GET" "/readyz" [] "" >>= either (fail . show) pure
            rz.rawStatus `shouldBe` 200

          -- Clean SIGTERM shutdown of both web replicas
          forM_ [webA, webB] $ \sp -> do
            mPid <- getPid sp.spHandle
            forM_ mPid (signalProcess sigTERM)
            res <- collectSubprocess sp
            res.exitCode `shouldBe` ExitSuccess

  it
    "CH-06: SIGTERM flips /readyz to 503 draining within 500ms while /healthz stays 200 and in-flight HTTP + job drain cleanly"
    $ do
      baseCfg <- defaultTestDbConfig
      let cfg = baseCfg {maxConnections = 10}
      withIsolatedDbTest cfg $ \tenv ->
        withSystemTempDirectory "haskavel-ch06" $ \tmpDir -> do
          let email = "ch06-editor@example.test"
              password = "CorrectHorseBattery99!"
          (_, postKey) <- seedEditorAndDraftPost tenv email password "ch06-drain-post"
          let postIdInt = fromSqlKey postKey

          -- Enqueue a slow worker job to verify active worker drain concurrently with HTTP drain
          let workerReadyFile = tmpDir </> "ch06-worker.ready"
              workerPayload = object ["readyFile" .= workerReadyFile, "sleepMs" .= (700 :: Int)]
          workerJid <-
            runTxPool
              tenv.dbPool
              (enqueueRawJobTx "default" "test.sleep_drill" 1 workerPayload defaultEnqueueOptions 3 30)
              >>= either (fail . show) pure

          appBin <- requireBin "application"
          cliBin <- requireBin "starter-cli"
          port <- findFreePort
          let webEnv =
                dbEnvFor tenv
                  <> [ ("HTTP_HOST", "127.0.0.1")
                     , ("PORT", show port)
                     , ("APP_BASE_URL", "http://127.0.0.1:" <> show port)
                     , ("SHUTDOWN_READINESS_GRACE_MS", "1500")
                     , ("SHUTDOWN_TIMEOUT_SECONDS", "15")
                     , ("LOG_LEVEL", "info")
                     ]
          bracket (spawnSubprocess appBin [] webEnv) cleanupSubprocess $ \webProc ->
            bracket
              ( spawnSubprocess
                  cliBin
                  [ "queue:work"
                  , "--queue"
                  , "default"
                  , "--concurrency"
                  , "1"
                  , "--drain-seconds"
                  , "15"
                  , "--poll-ms"
                  , "50"
                  , "--json"
                  ]
                  (dbEnvFor tenv)
              )
              cleanupSubprocess
              $ \workerProc -> do
                waitForHttp200 port "/readyz" 10000
                workerClaimed <- waitForFile workerReadyFile 10000
                workerClaimed `shouldBe` True

                cookies <- loginViaApi port email password
                let xsrf = fromMaybe "" (lookup "XSRF-TOKEN" cookies)
                    origin = "http://127.0.0.1:" <> BS8.pack (show port)

                -- Hold a PostgreSQL row lock on the target post so our in-flight HTTP request blocks inside Warp
                lockAcquired <- newEmptyMVar
                releaseLock <- newEmptyMVar
                lockAsync <- async $
                  withMigrationConnection tenv.migrationCfg $ \conn -> do
                    void (PG.execute_ conn "BEGIN")
                    void $
                      ( PG.query conn "SELECT id FROM post_record WHERE id = ? FOR UPDATE" (Only postIdInt) ::
                          IO [Only Int64]
                      )
                    putMVar lockAcquired ()
                    takeMVar releaseLock
                    void (PG.execute_ conn "COMMIT")
                takeMVar lockAcquired

                inFlightAsync <-
                  async $
                    httpRequestRaw
                      port
                      "POST"
                      ("/api/posts/" <> BS8.pack (show postIdInt) <> "/publish")
                      [ ("Accept", "application/json")
                      , ("Origin", origin)
                      , ("Cookie", cookieHeaderValue cookies)
                      , ("X-XSRF-TOKEN", xsrf)
                      ]
                      ""

                -- Wait until the in-flight HTTP request is actively waiting on the PG row lock
                inFlightObserved <-
                  waitUntil 5000 $
                    withResource tenv.dbPool $ \backend -> do
                      conn <- extractSimpleConn backend
                      [Only cnt] <-
                        PG.query_
                          conn
                          "SELECT count(*)::int FROM pg_stat_activity WHERE wait_event_type = 'Lock' AND state = 'active'" ::
                          IO [Only Int]
                      pure (cnt >= 1)
                inFlightObserved `shouldBe` True

                -- Deliver real OS SIGTERM to BOTH web and worker simultaneously
                tSig <- getCurrentTime
                mWebPid <- getPid webProc.spHandle
                mWorkerPid <- getPid workerProc.spHandle
                webPid <- maybe (fail "Missing web PID") pure mWebPid
                workerPid <- maybe (fail "Missing worker PID") pure mWorkerPid
                signalProcess sigTERM webPid
                signalProcess sigTERM workerPid

                -- Poll /readyz until it flips to 503 draining and assert flip latency < 500ms
                let pollReadyz503 = do
                      r <- httpRequestRaw port "GET" "/readyz" [] ""
                      case r of
                        Right resp | resp.rawStatus == 503 -> pure resp
                        _ -> do
                          threadDelay 20_000
                          pollReadyz503
                rzDrain <-
                  pollReadyz503 `finally` pure ()
                tFlipped <- getCurrentTime
                let flipMs = realToFrac (diffUTCTime tFlipped tSig) * 1000 :: Double
                flipMs `shouldSatisfy` (< 500.0)
                rzDrain.rawStatus `shouldBe` 503
                case eitherDecodeStrict @Value rzDrain.rawBody of
                  Right val -> jsonText ["status"] val `shouldBe` Just "draining"
                  Left err -> expectationFailure ("Invalid /readyz draining JSON: " <> err)

                -- /healthz stays 200 during the readiness grace window while new non-health requests get 503
                hzDuring <- httpRequestRaw port "GET" "/healthz" [] "" >>= either (fail . show) pure
                hzDuring.rawStatus `shouldBe` 200
                apiDuring <- httpRequestRaw port "GET" "/api/health" [] "" >>= either (fail . show) pure
                apiDuring.rawStatus `shouldBe` 503

                -- Release PostgreSQL lock so in-flight HTTP request completes with 200
                putMVar releaseLock ()
                wait lockAsync
                inFlightRes <- wait inFlightAsync >>= either (fail . show) pure
                inFlightRes.rawStatus `shouldBe` 200

                -- Both web and worker exit 0 with active job completed
                webRes <- collectSubprocess webProc
                workerRes <- collectSubprocess workerProc
                webRes.exitCode `shouldBe` ExitSuccess
                workerRes.exitCode `shouldBe` ExitSuccess
                workerJson <- stdoutJson workerRes
                jsonInt ["succeeded"] workerJson `shouldBe` Just 1
                assertJobStatus tenv.dbPool workerJid JobCompleted

  it
    "CH-07: correlates X-Request-Id and traceId across HTTP, job_queue, and worker JSON logs, and redacts Production 500"
    $ do
      baseCfg <- defaultTestDbConfig
      let cfg = baseCfg {maxConnections = 10}
      -- Part A: Cross-boundary correlation (HTTP -> job_queue -> worker JSON logs)
      withIsolatedDbTest cfg $ \tenv -> do
        let email = "ch07-editor@example.test"
            password = "CorrectHorseBattery99!"
        (_, postKey) <- seedEditorAndDraftPost tenv email password "ch07-corr-post"
        let postIdInt = fromSqlKey postKey

        appBin <- requireBin "application"
        cliBin <- requireBin "starter-cli"
        port <- findFreePort
        let webEnv =
              dbEnvFor tenv
                <> [ ("HTTP_HOST", "127.0.0.1")
                   , ("PORT", show port)
                   , ("APP_BASE_URL", "http://127.0.0.1:" <> show port)
                   , ("OBS_REQUEST_LOGS", "true")
                   , ("OBS_TRACING_ENABLED", "true")
                   , ("LOG_LEVEL", "info")
                   ]
        webStderr <-
          bracket (spawnSubprocess appBin [] webEnv) cleanupSubprocess $ \webProc -> do
            waitForHttp200 port "/readyz" 10000
            cookies <- loginViaApi port email password
            let xsrf = fromMaybe "" (lookup "XSRF-TOKEN" cookies)
                origin = "http://127.0.0.1:" <> BS8.pack (show port)
                reqId = "drill-req-001"
                traceIdVal = "4bf92f3577b34da6a3ce929d0e0e4736"
                traceParent = "00-" <> traceIdVal <> "-00f067aa0ba902b7-01"
            pubResp <-
              httpRequestRaw
                port
                "POST"
                ("/api/posts/" <> BS8.pack (show postIdInt) <> "/publish")
                [ ("Accept", "application/json")
                , ("Origin", origin)
                , ("Cookie", cookieHeaderValue cookies)
                , ("X-XSRF-TOKEN", xsrf)
                , ("X-Request-Id", TE.encodeUtf8 reqId)
                , ("traceparent", TE.encodeUtf8 traceParent)
                ]
                ""
                >>= either (fail . show) pure
            pubResp.rawStatus `shouldBe` 200
            lookupHeaderCI "x-request-id" pubResp.rawHeaders `shouldBe` Just "drill-req-001"

            mPid <- getPid webProc.spHandle
            forM_ mPid (signalProcess sigTERM)
            res <- collectSubprocess webProc
            res.exitCode `shouldBe` ExitSuccess
            pure res.stderrBytes

        -- Verify job_queue.correlation_id in PostgreSQL
        queuedRows <-
          withResource tenv.dbPool $ \backend -> do
            conn <- extractSimpleConn backend
            PG.query_
              conn
              "SELECT id, correlation_id FROM job_queue WHERE job_type = 'starter.notify_post_published'" ::
              IO [(Int64, Maybe Text)]
        notifyJobIdTxt <-
          case queuedRows of
            [(jidInt, Just "drill-req-001")] -> pure (T.pack (show jidInt))
            other -> fail ("Expected 1 notify job with correlation_id=drill-req-001, got: " <> show other)

        -- Run real starter-cli worker subprocess and capture its JSON stderr logs
        here <- getCurrentDirectory
        workerRes <-
          runProcessCapture
            cliBin
            ["queue:work", "--queue", "default,mail", "--once", "--json"]
            (dbEnvFor tenv <> [("LOG_LEVEL", "info"), ("OBS_TRACING_ENABLED", "true")])
            (Just here)
        workerRes.exitCode `shouldBe` ExitSuccess

        let httpLogs = parseJsonLines webStderr
            workerLogs = parseJsonLines workerRes.stderrBytes
            hasMatchingHttpLog =
              any
                ( \v ->
                    jsonText ["message"] v == Just "http.request.completed"
                      && jsonText ["requestId"] v == Just "drill-req-001"
                      && jsonText ["traceId"] v == Just "4bf92f3577b34da6a3ce929d0e0e4736"
                )
                httpLogs
            hasMatchingWorkerLog =
              any
                ( \v ->
                    jsonText ["message"] v == Just "job.completed"
                      && jsonText ["requestId"] v == Just "drill-req-001"
                      && jsonText ["traceId"] v == Just "4bf92f3577b34da6a3ce929d0e0e4736"
                      && jsonText ["jobId"] v == Just notifyJobIdTxt
                )
                workerLogs
        hasMatchingHttpLog `shouldBe` True
        hasMatchingWorkerLog `shouldBe` True

      -- Part B: Production 500 redaction with live application subprocess against unmigrated schema
      withEmptyTestSchema cfg $ \emptyMigCfg _ ->
        withSystemTempDirectory "haskavel-ch07-prod" $ \tmpDir -> do
          let manifestPath = tmpDir </> "manifest.json"
          writeFile manifestPath "{\"resources/js/app.ts\":{\"file\":\"assets/app.js\",\"isEntry\":true}}"
          appBin <- requireBin "application"
          port <- findFreePort
          let prodSecret = "prod-drill-unique-session-secret-with-64-hex-chars-a1b2c3d4e5f60718"
              prodEnv =
                [ ("APP_ENV", "production")
                , ("APP_NAME", "Haskavel")
                , ("APP_BASE_URL", "http://127.0.0.1:" <> show port)
                , ("APP_ALLOW_INSECURE_BASE_URL", "true")
                , ("HTTP_HOST", "127.0.0.1")
                , ("PORT", show port)
                , ("DATABASE_URL", T.unpack (TE.decodeUtf8Lenient (exposeDatabaseUrl emptyMigCfg.databaseUrl)))
                , ("SESSION_DRIVER", "postgres")
                , ("SESSION_SECRET", prodSecret)
                , ("CACHE_DRIVER", "postgres")
                , ("RATE_LIMIT_DRIVER", "postgres")
                , ("MAIL_DRIVER", "log")
                , ("MAIL_FROM_ADDRESS", "noreply@haskavel.local")
                , ("OBS_EXPOSE_DEBUG_ERRORS", "false")
                , ("VITE_MANIFEST_PATH", manifestPath)
                , ("VITE_BUILD_DIR", tmpDir)
                , ("LOG_LEVEL", "info")
                ]
          (errRef, prodStderr) <-
            bracket (spawnSubprocess appBin [] prodEnv) cleanupSubprocess $ \prodProc -> do
              waitForHttp200 port "/healthz" 10000
              resp500 <-
                httpRequestRaw
                  port
                  "GET"
                  "/api/health"
                  [ ("Accept", "application/json")
                  , ("X-Request-Id", "drill-err-500")
                  ]
                  ""
                  >>= either (fail . show) pure
              resp500.rawStatus `shouldBe` 500
              lookupHeaderCI "x-request-id" resp500.rawHeaders `shouldBe` Just "drill-err-500"
              lookupHeaderCI "cache-control" resp500.rawHeaders `shouldBe` Just "no-store"
              refTxt <-
                case lookupHeaderCI "x-error-reference" resp500.rawHeaders of
                  Just bs -> pure (TE.decodeUtf8Lenient bs)
                  Nothing -> fail "Expected X-Error-Reference header on Production 500"
              T.isPrefixOf "err_" refTxt `shouldBe` True
              T.length (T.drop 4 refTxt) `shouldBe` 16
              T.drop 4 refTxt `shouldSatisfy` T.all (\c -> isHexDigit c && (isLower c || (c >= '0' && c <= '9')))

              bodyVal <-
                either
                  (\e -> fail ("Invalid 500 JSON body: " <> e))
                  pure
                  (eitherDecodeStrict @Value resp500.rawBody)
              jsonText ["errorReference"] bodyVal `shouldBe` Just refTxt
              jsonText ["requestId"] bodyVal `shouldBe` Just "drill-err-500"
              case bodyVal of
                Object obj -> KM.member "debug" obj `shouldBe` False
                _ -> expectationFailure "Expected JSON object body on 500"

              let bodyTxt = TE.decodeUtf8Lenient resp500.rawBody
              bodyTxt `shouldSatisfy` (not . T.isInfixOf "rate_limit_bucket")
              bodyTxt `shouldSatisfy` (not . T.isInfixOf "SqlError")
              bodyTxt `shouldSatisfy` (not . T.isInfixOf (T.pack prodSecret))

              mPid <- getPid prodProc.spHandle
              forM_ mPid (signalProcess sigTERM)
              res <- collectSubprocess prodProc
              res.exitCode `shouldBe` ExitSuccess
              pure (refTxt, res.stderrBytes)

          let prodLogs = parseJsonLines prodStderr
              hasMatchingErrLog =
                any
                  ( \v ->
                      jsonText ["level"] v == Just "error"
                        && jsonText ["message"] v == Just "http.request.unhandled_exception"
                        && jsonText ["requestId"] v == Just "drill-err-500"
                        && jsonText ["fields", "errorReference"] v == Just errRef
                  )
                  prodLogs
          hasMatchingErrLog `shouldBe` True
          TE.decodeUtf8Lenient prodStderr `shouldSatisfy` (not . T.isInfixOf (T.pack prodSecret))
