module Feature.AttachmentUploadSpec (spec) where

import Actions.Attachments (
  AttachmentActionError (..),
  attachFileToPost,
 )
import Application (mkStarterWaiApp, starterExtensions)
import Config (
  StarterConfig (..),
  StorageConfig (..),
  decodeStarterConfig,
 )
import Data.Aeson (Value (..), eitherDecode)
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.Char (isHexDigit)
import Data.IORef (atomicModifyIORef', newIORef)
import Data.Int (Int64)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime (..), fromGregorian, secondsToDiffTime)
import Database.Persist (Entity (..), insert, selectList)
import Database.Persist.Sql (fromSqlKey, toSqlKey)
import Domain.Posts (PostId (..), UserId (..))
import Haskavel.Auth (Principal (..))
import Haskavel.Auth.Password (emptyPasswordHash)
import Haskavel.Config (ConfigSource (..), ConfigSourceKind (SourceProcessEnv))
import Haskavel.Core.App (AppEnv (..), runAppM)
import Haskavel.Data (runSql, transaction)
import Haskavel.Inertia (hXInertia)
import Haskavel.Services (StorageError (..))
import Haskavel.Storage.Upload (defaultAttachmentUploadPolicy)
import Haskavel.Test (
  TestDbEnv (..),
  TestHandles (..),
  actingAsPrincipal,
  assertMaxQueries,
  assertNoSecretInResponse,
  defaultSqliteTestConfig,
  encodeUrlEncodedPairs,
  extractCookiePair,
  failNextStoragePut,
  readStorageOpCounts,
  readStoredObjects,
  withCsrfHeader,
  withInertiaHeaders,
  withIsolatedTestDb,
  withSqliteTestDb,
 )
import Haskavel.Views (hHxRequest)
import Haskavel.Web.Security (defaultSecretAuditConfig)
import Http.Requests.Attachment (AttachmentId (..))
import Models.Accounts (AccountRecord (..), accountRecordToPrincipal)
import Models.Attachments (
  PostAttachmentRecord (..),
  listAttachmentsForPost,
  loadAttachmentsForPosts,
 )
import Models.Publishing (PostRecord (..))
import Network.HTTP.Types (
  Header,
  hContentLength,
  hContentType,
  hCookie,
  hLocation,
  methodDelete,
  methodGet,
  methodPost,
  methodPut,
  status200,
  status303,
  status403,
  status404,
  status413,
  status422,
  statusCode,
 )
import Network.Wai qualified as Wai
import Network.Wai.Test (
  SRequest (..),
  SResponse (..),
  defaultRequest,
  request,
  runSession,
  setPath,
  srequest,
 )
import Routes.Web (PostsWebRoutes (..), WebRoutes (..), webLinks)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)

sampleTime :: UTCTime
sampleTime = UTCTime (fromGregorian 2026 12 5) (secondsToDiffTime 3600)

validPng :: ByteString
validPng = BS.pack [0x89, 0x50, 0x4E, 0x47, 0x0D, 0x0A, 0x1A, 0x0A, 0x00, 0x00, 0x00, 0x0D] <> "png-data-ok"

validJpeg :: ByteString
validJpeg = BS.pack [0xFF, 0xD8, 0xFF, 0xE0, 0x00, 0x10, 0x4A, 0x46, 0x49, 0x46] <> "jpeg-data-ok"

validWebp :: ByteString
validWebp = "RIFF\x24\x00\x00\x00WEBPVP8 webp-data"

validPdf :: ByteString
validPdf = "%PDF-1.7\n1 0 obj\n<<>>\nendobj\n"

validTxt :: ByteString
validTxt = TE.encodeUtf8 "Hello UTF-8 café notes!\nLine 2."

buildMpBody ::
  ByteString -> [(ByteString, Maybe (ByteString, ByteString), ByteString)] -> LazyByteString
buildMpBody boundary parts =
  LBS.fromStrict $
    BS.concat (map renderPart parts) <> "--" <> boundary <> "--\r\n"
  where
    renderPart (name, mFile, content) =
      "--"
        <> boundary
        <> "\r\n"
        <> case mFile of
          Nothing ->
            "Content-Disposition: form-data; name=\"" <> name <> "\"\r\n\r\n" <> content <> "\r\n"
          Just (fname, mime) ->
            "Content-Disposition: form-data; name=\""
              <> name
              <> "\"; filename=\""
              <> fname
              <> "\"\r\nContent-Type: "
              <> mime
              <> "\r\n\r\n"
              <> content
              <> "\r\n"

sendReq :: Wai.Application -> ByteString -> ByteString -> [Header] -> LazyByteString -> IO SResponse
sendReq app method path hdrs body =
  runSession
    ( srequest
        SRequest
          { simpleRequest =
              (setPath defaultRequest path)
                { Wai.requestMethod = method
                , Wai.requestHeaders = hdrs
                }
          , simpleRequestBody = body
          }
    )
    app

initGuestCookies :: Wai.Application -> IO (ByteString, ByteString)
initGuestCookies app = do
  r <- sendReq app methodGet "/login" [] ""
  case extractCookiePair (simpleHeaders r) of
    (Just c, Just x) -> pure (c, x)
    _ -> fail "Expected guest session cookies from /login"

data SeededActors = SeededActors
  { authorId :: !Int64
  , authorPrincipal :: !Principal
  , otherPrincipal :: !Principal
  , postAId :: !PostId
  , postBId :: !PostId
  }

seedActorsAndPosts :: AppEnv -> IO SeededActors
seedActorsAndPosts env = do
  res <- runAppM env . transaction $ do
    let mkAcct email name role =
          AccountRecord
            { accountRecordEmail = email
            , accountRecordDisplayName = name
            , accountRecordRoleTag = role
            , accountRecordPasswordHash = emptyPasswordHash
            , accountRecordEmailVerifiedAt = Just sampleTime
            , accountRecordCreatedAt = sampleTime
            , accountRecordUpdatedAt = sampleTime
            }
    authorKey <- runSql (insert (mkAcct "attach-author@example.test" "Attach Author" "author"))
    otherKey <- runSql (insert (mkAcct "attach-other@example.test" "Other Member" "author"))
    let mkPost aKey slug title =
          PostRecord
            { postRecordAuthorId = aKey
            , postRecordSlug = slug
            , postRecordTitle = title
            , postRecordSubtitle = Just "Attachment draft"
            , postRecordEditorId = Nothing
            , postRecordBody = "Draft body copy."
            , postRecordStatusTag = "Draft"
            , postRecordScheduledFor = Nothing
            , postRecordPublishedAt = Nothing
            , postRecordReviewerId = Nothing
            , postRecordEmbargoDate = Nothing
            , postRecordWordBudget = 1200
            , postRecordVersion = 1
            , postRecordUpdatedAt = sampleTime
            }
    postAKey <- runSql (insert (mkPost authorKey "attachment-post-a" "Attachment Post A"))
    postBKey <- runSql (insert (mkPost authorKey "attachment-post-b" "Attachment Post B"))
    let authorRec = mkAcct "attach-author@example.test" "Attach Author" "author"
        otherRec = mkAcct "attach-other@example.test" "Other Member" "author"
    pure $
      Right @Text
        SeededActors
          { authorId = fromSqlKey authorKey
          , authorPrincipal = accountRecordToPrincipal authorKey authorRec Nothing
          , otherPrincipal = accountRecordToPrincipal otherKey otherRec Nothing
          , postAId = PostId (fromSqlKey postAKey)
          , postBId = PostId (fromSqlKey postBKey)
          }
  either (fail . T.unpack) pure res

listAllAttachmentRows :: AppEnv -> IO [Entity PostAttachmentRecord]
listAllAttachmentRows env = do
  res <- runAppM env . transaction $ Right @Text <$> runSql (selectList [] [])
  either (fail . T.unpack) pure res

lookupEditErrors :: Wai.Application -> ByteString -> PostId -> IO (KM.KeyMap Value)
lookupEditErrors app cookie pid = do
  r <-
    sendReq
      app
      methodGet
      ("/posts/" <> BS8.pack (show pid.unPostId) <> "/edit")
      (withInertiaHeaders Nothing [(hCookie, cookie)])
      ""
  simpleStatus r `shouldBe` status200
  case eitherDecode @Value (simpleBody r) of
    Right (Object root)
      | Just (Object props) <- KM.lookup "props" root
      , Just (Object errs) <- KM.lookup "errors" props ->
          pure errs
    other -> fail ("Expected Inertia edit props/errors object, got: " <> show other)

attachmentBackendSuite :: ((TestDbEnv -> IO ()) -> IO ()) -> Spec
attachmentBackendSuite withDb = do
  it
    "UP-01 & UP-07: uploads PNG, JPEG, WebP, PDF, and UTF-8 text via Inertia and HTML with CSPRNG keys and sanitized filenames"
    $ withDb
    $ \tenv -> do
      seeded <- seedActorsAndPosts tenv.appEnv
      (env1, authorCookie, authorCsrf) <- actingAsPrincipal seeded.authorPrincipal tenv.appEnv
      app <- mkStarterWaiApp env1

      let boundary = "----Up01Boundary"
          uploadInertia fname mime bytes =
            sendReq
              app
              methodPost
              ("/posts/" <> BS8.pack (show seeded.postAId.unPostId) <> "/attachments")
              ( withCsrfHeader
                  (TE.encodeUtf8 authorCsrf)
                  [ (hCookie, authorCookie)
                  , (hXInertia, "true")
                  , (hContentType, "multipart/form-data; boundary=" <> boundary)
                  ]
              )
              (buildMpBody boundary [("attachment", Just (fname, mime), bytes)])

      -- Test all 5 allowed MIME types (including traversal + NUL filename for UP-07)
      let samples :: [(ByteString, ByteString, ByteString)]
          samples =
            [ ("../../etc/passwd\0.png", "image/png", validPng)
            , ("photo.jpg", "image/jpeg", validJpeg)
            , ("banner.webp", "image/webp", validWebp)
            , ("brief.pdf", "application/pdf", validPdf)
            , ("notes.txt", "text/plain", validTxt)
            ]
      mapM_
        ( \(fname, mime, bytes) -> do
            r <- uploadInertia fname mime bytes
            simpleStatus r `shouldBe` status303
            lookup hLocation (simpleHeaders r)
              `shouldBe` Just ("/posts/" <> BS8.pack (show seeded.postAId.unPostId) <> "/edit")
        )
        samples

      -- Also upload via Server HTML companion form (_token first) and HTMX fragment
      let htmlBoundary = "----Up01HtmlBoundary"
      rHtml <-
        sendReq
          app
          methodPost
          ("/html/posts/" <> BS8.pack (show seeded.postAId.unPostId) <> "/attachments")
          [ (hCookie, authorCookie)
          , (hContentType, "multipart/form-data; boundary=" <> htmlBoundary)
          ]
          ( buildMpBody
              htmlBoundary
              [ ("_token", Nothing, TE.encodeUtf8 authorCsrf)
              , ("attachment", Just ("companion.png", "image/png"), validPng)
              ]
          )
      simpleStatus rHtml `shouldBe` status303
      lookup hLocation (simpleHeaders rHtml)
        `shouldBe` Just ("/html/posts/" <> BS8.pack (show seeded.postAId.unPostId) <> "/edit")

      rHtmx <-
        sendReq
          app
          methodPost
          ("/html/posts/" <> BS8.pack (show seeded.postAId.unPostId) <> "/attachments")
          [ (hCookie, authorCookie)
          , (hHxRequest, "true")
          , (hContentType, "multipart/form-data; boundary=" <> htmlBoundary)
          ]
          ( buildMpBody
              htmlBoundary
              [ ("_token", Nothing, TE.encodeUtf8 authorCsrf)
              , ("attachment", Just ("htmx-doc.pdf", "application/pdf"), validPdf)
              ]
          )
      simpleStatus rHtmx `shouldBe` status200
      LBS.toStrict (simpleBody rHtmx) `shouldSatisfy` BS.isInfixOf "htmx-doc.pdf"

      rows <- listAllAttachmentRows env1
      length rows `shouldBe` 7
      stored <- readStoredObjects tenv.testHandles.inMemoryStorage
      Map.size stored `shouldBe` 7

      -- Verify CSPRNG key structure and UP-07 filename sanitization
      let expectedPrefix = "attachments/" <> T.pack (show seeded.postAId.unPostId) <> "/"
      mapM_
        ( \(Entity _ rec) -> do
            rec.postAttachmentRecordObjectKey `shouldSatisfy` T.isPrefixOf expectedPrefix
            let suffix = T.drop (T.length expectedPrefix) rec.postAttachmentRecordObjectKey
                hexPart = T.takeWhile (/= '.') suffix
            T.length hexPart `shouldBe` 32
            T.all isHexDigit hexPart `shouldBe` True
            T.length rec.postAttachmentRecordSha256Hex `shouldBe` 64
        )
        rows
      any (\(Entity _ r) -> r.postAttachmentRecordOriginalFilename == "passwd.png") rows
        `shouldBe` True

  it
    "UP-02 & UP-03: rejects >5 MiB file on errors.attachment and >10 MiB envelope (Content-Length & chunked) with 413 while non-upload routes keep 1 MiB"
    $ withDb
    $ \tenv -> do
      seeded <- seedActorsAndPosts tenv.appEnv
      (env1, authorCookie, authorCsrf) <- actingAsPrincipal seeded.authorPrincipal tenv.appEnv
      app <- mkStarterWaiApp env1

      let boundary = "----Up02Boundary"
          sixMiBPng = validPng <> BS.replicate (6 * 1024 * 1024) 0x42
          overFileBody = buildMpBody boundary [("attachment", Just ("huge.png", "image/png"), sixMiBPng)]

      -- UP-02 Inertia (> 5 MiB inside 10 MiB envelope) -> 303 + errors.attachment
      rBig <-
        sendReq
          app
          methodPost
          ("/posts/" <> BS8.pack (show seeded.postAId.unPostId) <> "/attachments")
          ( withCsrfHeader
              (TE.encodeUtf8 authorCsrf)
              [ (hCookie, authorCookie)
              , (hXInertia, "true")
              , (hContentType, "multipart/form-data; boundary=" <> boundary)
              ]
          )
          overFileBody
      simpleStatus rBig `shouldBe` status303
      errs <- lookupEditErrors app authorCookie seeded.postAId
      KM.member "attachment" errs `shouldBe` True

      -- UP-02 HTMX -> 422 bare fragment with role="alert"
      let overHtmxBody =
            buildMpBody
              boundary
              [ ("_token", Nothing, TE.encodeUtf8 authorCsrf)
              , ("attachment", Just ("huge.png", "image/png"), sixMiBPng)
              ]
      rBigHtmx <-
        sendReq
          app
          methodPost
          ("/html/posts/" <> BS8.pack (show seeded.postAId.unPostId) <> "/attachments")
          [ (hCookie, authorCookie)
          , (hHxRequest, "true")
          , (hContentType, "multipart/form-data; boundary=" <> boundary)
          ]
          overHtmxBody
      simpleStatus rBigHtmx `shouldBe` status422
      LBS.toStrict (simpleBody rBigHtmx) `shouldSatisfy` BS.isInfixOf "role=\"alert\""

      listAllAttachmentRows env1 >>= (`shouldBe` [])
      readStoredObjects tenv.testHandles.inMemoryStorage >>= (`shouldBe` Map.empty)

      -- UP-03 Content-Length > 10 MiB -> 413
      r413Fixed <-
        sendReq
          app
          methodPost
          ("/posts/" <> BS8.pack (show seeded.postAId.unPostId) <> "/attachments")
          ( withCsrfHeader
              (TE.encodeUtf8 authorCsrf)
              [ (hCookie, authorCookie)
              , (hContentLength, "11534336")
              , (hContentType, "multipart/form-data; boundary=" <> boundary)
              ]
          )
          ""
      simpleStatus r413Fixed `shouldBe` status413

      -- UP-03 Chunked > 10 MiB on upload route without buffering -> 413
      -- Stream an 11 MiB chunked multipart upload so guardedChunk trips BodyTooLargeException -> 413.
      let partHeader =
            "--"
              <> boundary
              <> "\r\nContent-Disposition: form-data; name=\"padding\"; filename=\"pad.bin\"\r\nContent-Type: application/octet-stream\r\n\r\n"
          oneMiBChunk = BS.replicate (1024 * 1024) 0x58
          closingBoundary = "\r\n--" <> boundary <> "--\r\n"
      chunksRef <- newIORef (partHeader : replicate 11 oneMiBChunk <> [closingBoundary])
      let nextChunk =
            atomicModifyIORef' chunksRef $ \xs ->
              case xs of
                [] -> ([], BS.empty)
                (c : cs) -> (cs, c)
          chunkedUploadReq =
            Wai.setRequestBodyChunks nextChunk $
              (setPath defaultRequest ("/posts/" <> BS8.pack (show seeded.postAId.unPostId) <> "/attachments"))
                { Wai.requestMethod = methodPost
                , Wai.requestBodyLength = Wai.ChunkedBody
                , Wai.requestHeaders =
                    withCsrfHeader
                      (TE.encodeUtf8 authorCsrf)
                      [ (hCookie, authorCookie)
                      , (hContentType, "multipart/form-data; boundary=" <> boundary)
                      ]
                }
      r413Chunked <- runSession (request chunkedUploadReq) app
      simpleStatus r413Chunked `shouldBe` status413

      -- UP-03 Non-upload JSON route still enforces 1 MiB limit -> 413
      r413Json <-
        sendReq
          app
          methodPut
          ("/posts/" <> BS8.pack (show seeded.postAId.unPostId))
          ( withCsrfHeader
              (TE.encodeUtf8 authorCsrf)
              [ (hCookie, authorCookie)
              , (hContentLength, "2097152")
              , (hContentType, "application/json")
              ]
          )
          ""
      simpleStatus r413Json `shouldBe` status413

  it
    "UP-04, UP-05 & UP-06: rejects disallowed MIMEs, spoofed magic bytes, empty/missing files, and multi-file submissions with 0 stored objects and 0 DB rows"
    $ withDb
    $ \tenv -> do
      seeded <- seedActorsAndPosts tenv.appEnv
      (env1, authorCookie, authorCsrf) <- actingAsPrincipal seeded.authorPrincipal tenv.appEnv
      app <- mkStarterWaiApp env1

      let boundary = "----Up0406Boundary"
          postMp parts =
            sendReq
              app
              methodPost
              ("/posts/" <> BS8.pack (show seeded.postAId.unPostId) <> "/attachments")
              ( withCsrfHeader
                  (TE.encodeUtf8 authorCsrf)
                  [ (hCookie, authorCookie)
                  , (hXInertia, "true")
                  , (hContentType, "multipart/form-data; boundary=" <> boundary)
                  ]
              )
              (buildMpBody boundary parts)

      -- UP-04 Disallowed MIME types
      let disallowed =
            [ ("evil.exe", "application/x-msdownload", "MZ\x90\x00exe")
            , ("xss.html", "text/html", "<html><script>alert(1)</script></html>")
            , ("vec.svg", "image/svg+xml", "<svg onload=alert(1)></svg>")
            ]
      mapM_
        ( \(fn, mime, payload) -> do
            r <- postMp [("attachment", Just (fn, mime), payload)]
            simpleStatus r `shouldBe` status303
            errs <- lookupEditErrors app authorCookie seeded.postAId
            KM.member "attachment" errs `shouldBe` True
        )
        disallowed

      -- UP-05 Spoofed magic bytes
      let spoofed =
            [ ("fake.png", "image/png", "MZ\x90\x00pe-binary")
            , ("xss.png", "image/png", "<html><script>alert(1)</script></html>")
            , ("xss.txt", "text/plain", "<html><script>alert(1)</script></html>")
            , ("pe.txt", "text/plain", "MZ\x90\x00pe-binary")
            ]
      mapM_
        ( \(fn, mime, payload) -> do
            r <- postMp [("attachment", Just (fn, mime), payload)]
            simpleStatus r `shouldBe` status303
            errs <- lookupEditErrors app authorCookie seeded.postAId
            KM.member "attachment" errs `shouldBe` True
        )
        spoofed

      -- UP-06 Missing file part & empty 0-byte file
      rMissing <- postMp [("note", Nothing, "no file here")]
      simpleStatus rMissing `shouldBe` status303
      errsMissing <- lookupEditErrors app authorCookie seeded.postAId
      KM.member "attachment" errsMissing `shouldBe` True

      rEmpty <- postMp [("attachment", Just ("empty.txt", "text/plain"), BS.empty)]
      simpleStatus rEmpty `shouldBe` status303
      errsEmpty <- lookupEditErrors app authorCookie seeded.postAId
      KM.member "attachment" errsEmpty `shouldBe` True

      -- Before multi-file, confirm 0 storage puts occurred for all MIME/spoof/missing/empty rejections
      (putsBeforeMulti, _, _) <- readStorageOpCounts tenv.testHandles.inMemoryStorage
      putsBeforeMulti `shouldBe` 0

      -- UP-06 Multi-file (> maxFilesPerRequest = 1)
      rMulti <-
        postMp
          [ ("attachment", Just ("a.png", "image/png"), validPng)
          , ("attachment", Just ("b.png", "image/png"), validPng)
          ]
      simpleStatus rMulti `shouldBe` status303
      errsMulti <- lookupEditErrors app authorCookie seeded.postAId
      KM.member "attachment" errsMulti `shouldBe` True

      listAllAttachmentRows env1 >>= (`shouldBe` [])
      readStoredObjects tenv.testHandles.inMemoryStorage >>= (`shouldBe` Map.empty)

  it
    "UP-08 & UP-09: blocks guests, unauthorized members before storage write, and invalid CSRF with 419 and 0 stored objects"
    $ withDb
    $ \tenv -> do
      seeded <- seedActorsAndPosts tenv.appEnv
      (env1, authorCookie, _authorCsrf) <- actingAsPrincipal seeded.authorPrincipal tenv.appEnv
      (env2, otherCookie, otherCsrf) <- actingAsPrincipal seeded.otherPrincipal env1
      app <- mkStarterWaiApp env2
      (guestC, guestX) <- initGuestCookies app

      let boundary = "----Up0809Boundary"
          mpValid = buildMpBody boundary [("attachment", Just ("a.png", "image/png"), validPng)]

      -- UP-08 Guest with valid guest CSRF -> 303 redirect to /login
      rGuest <-
        sendReq
          app
          methodPost
          ("/posts/" <> BS8.pack (show seeded.postAId.unPostId) <> "/attachments")
          ( withCsrfHeader
              guestX
              [ (hCookie, guestC)
              , (hXInertia, "true")
              , (hContentType, "multipart/form-data; boundary=" <> boundary)
              ]
          )
          mpValid
      simpleStatus rGuest `shouldBe` status303
      lookup hLocation (simpleHeaders rGuest) `shouldBe` Just "/login"

      -- UP-08 Unauthorized member -> 403 Forbidden BEFORE touching storage (puts == 0)
      rOther <-
        sendReq
          app
          methodPost
          ("/posts/" <> BS8.pack (show seeded.postAId.unPostId) <> "/attachments")
          ( withCsrfHeader
              (TE.encodeUtf8 otherCsrf)
              [ (hCookie, otherCookie)
              , (hXInertia, "true")
              , (hContentType, "multipart/form-data; boundary=" <> boundary)
              ]
          )
          mpValid
      simpleStatus rOther `shouldBe` status403

      -- UP-09 Inertia bad/missing CSRF -> 419 Page Expired
      rBadInertiaCsrf <-
        sendReq
          app
          methodPost
          ("/posts/" <> BS8.pack (show seeded.postAId.unPostId) <> "/attachments")
          [ (hCookie, authorCookie)
          , (hXInertia, "true")
          , ("X-XSRF-TOKEN", "forged-token")
          , (hContentType, "multipart/form-data; boundary=" <> boundary)
          ]
          mpValid
      statusCode (simpleStatus rBadInertiaCsrf) `shouldBe` 419

      -- UP-09 HTML multipart bad _token -> 419 Page Expired
      rBadHtmlCsrf <-
        sendReq
          app
          methodPost
          ("/html/posts/" <> BS8.pack (show seeded.postAId.unPostId) <> "/attachments")
          [ (hCookie, authorCookie)
          , (hContentType, "multipart/form-data; boundary=" <> boundary)
          ]
          ( buildMpBody
              boundary
              [ ("_token", Nothing, "wrong-csrf")
              , ("attachment", Just ("a.png", "image/png"), validPng)
              ]
          )
      statusCode (simpleStatus rBadHtmlCsrf) `shouldBe` 419

      (putsSoFar, _, _) <- readStorageOpCounts tenv.testHandles.inMemoryStorage
      putsSoFar `shouldBe` 0

      -- UP-09 Action-level CSRF failure after streaming triggers compensating storageDelete
      let rawMpBytes = LBS.toStrict mpValid
      sentRef <- newIORef False
      let oneChunk =
            atomicModifyIORef' sentRef (\done -> if done then (True, BS.empty) else (True, rawMpBytes))
          directReq =
            Wai.setRequestBodyChunks oneChunk $
              defaultRequest
                { Wai.requestMethod = methodPost
                , Wai.requestHeaders = [(hContentType, "multipart/form-data; boundary=" <> boundary)]
                , Wai.requestBodyLength = Wai.ChunkedBody
                }
      actRes <-
        runAppM env2 $
          attachFileToPost
            seeded.authorPrincipal
            (UserId seeded.authorId)
            seeded.postAId
            defaultAttachmentUploadPolicy
            webLinks.posts.attachmentsDownload
            (\_ -> pure False)
            directReq
      actRes `shouldBe` Left AttachmentCsrfInvalid
      (_, deletesAfterCsrf, _) <- readStorageOpCounts tenv.testHandles.inMemoryStorage
      deletesAfterCsrf `shouldSatisfy` (>= 1)
      readStoredObjects tenv.testHandles.inMemoryStorage >>= (`shouldBe` Map.empty)
      listAllAttachmentRows env2 >>= (`shouldBe` [])

  it
    "UP-10 & UP-11: failNextStoragePut leaves 0 DB rows, and DB insert failure runs compensating storageDelete leaving 0 orphan objects"
    $ withDb
    $ \tenv -> do
      seeded <- seedActorsAndPosts tenv.appEnv
      (env1, authorCookie, authorCsrf) <- actingAsPrincipal seeded.authorPrincipal tenv.appEnv
      app <- mkStarterWaiApp env1

      let boundary = "----Up1011Boundary"
          mpValid = buildMpBody boundary [("attachment", Just ("fail.png", "image/png"), validPng)]

      -- UP-10 Inject storage failure
      failNextStoragePut tenv.testHandles.inMemoryStorage (StorageBackendError "simulated disk full")
      rPutFail <-
        sendReq
          app
          methodPost
          ("/posts/" <> BS8.pack (show seeded.postAId.unPostId) <> "/attachments")
          ( withCsrfHeader
              (TE.encodeUtf8 authorCsrf)
              [ (hCookie, authorCookie)
              , (hXInertia, "true")
              , (hContentType, "multipart/form-data; boundary=" <> boundary)
              ]
          )
          mpValid
      simpleStatus rPutFail `shouldBe` status303
      errs <- lookupEditErrors app authorCookie seeded.postAId
      KM.member "attachment" errs `shouldBe` True
      listAllAttachmentRows env1 >>= (`shouldBe` [])
      readStoredObjects tenv.testHandles.inMemoryStorage >>= (`shouldBe` Map.empty)

      -- UP-11 Force DB FK failure after storagePutStream succeeds (uploaderId = 999999 does not exist)
      let rawMpBytes = LBS.toStrict mpValid
      sentRef <- newIORef False
      let oneChunk =
            atomicModifyIORef' sentRef (\done -> if done then (True, BS.empty) else (True, rawMpBytes))
          directReq =
            Wai.setRequestBodyChunks oneChunk $
              defaultRequest
                { Wai.requestMethod = methodPost
                , Wai.requestHeaders = [(hContentType, "multipart/form-data; boundary=" <> boundary)]
                , Wai.requestBodyLength = Wai.ChunkedBody
                }
      dbFailRes <-
        runAppM env1 $
          attachFileToPost
            seeded.authorPrincipal
            (UserId 999999)
            seeded.postAId
            defaultAttachmentUploadPolicy
            webLinks.posts.attachmentsDownload
            (\_ -> pure True)
            directReq
      case dbFailRes of
        Left (AttachmentPersistenceFailed _) -> pure ()
        other -> expectationFailure ("Expected AttachmentPersistenceFailed, got: " <> show other)

      (_, deletesAfterDbFail, _) <- readStorageOpCounts tenv.testHandles.inMemoryStorage
      deletesAfterDbFail `shouldSatisfy` (>= 1)
      readStoredObjects tenv.testHandles.inMemoryStorage >>= (`shouldBe` Map.empty)
      listAllAttachmentRows env1 >>= (`shouldBe` [])

  it
    "UP-12, DL-01..DL-05: verifies prop redaction, authorized streaming download headers, guest/member denial, cross-post IDOR 404, delete cleanup, and zero-N+1 batch loading"
    $ withDb
    $ \tenv -> do
      seeded <- seedActorsAndPosts tenv.appEnv
      (env1, authorCookie, authorCsrf) <- actingAsPrincipal seeded.authorPrincipal tenv.appEnv
      (env2, otherCookie, _) <- actingAsPrincipal seeded.otherPrincipal env1
      app <- mkStarterWaiApp env2
      let auditCfg = defaultSecretAuditConfig env2.config

      -- Upload a 10 KiB PNG to postA and a PDF to postB
      let boundary = "----DlBoundary"
          bigValidPng = validPng <> BS.replicate 10000 0x2A
      rUpA <-
        sendReq
          app
          methodPost
          ("/posts/" <> BS8.pack (show seeded.postAId.unPostId) <> "/attachments")
          ( withCsrfHeader
              (TE.encodeUtf8 authorCsrf)
              [ (hCookie, authorCookie)
              , (hXInertia, "true")
              , (hContentType, "multipart/form-data; boundary=" <> boundary)
              ]
          )
          ( buildMpBody
              boundary
              [("attachment", Just (TE.encodeUtf8 "diagram café.png", "image/png"), bigValidPng)]
          )
      simpleStatus rUpA `shouldBe` status303

      rUpB <-
        sendReq
          app
          methodPost
          ("/posts/" <> BS8.pack (show seeded.postBId.unPostId) <> "/attachments")
          ( withCsrfHeader
              (TE.encodeUtf8 authorCsrf)
              [ (hCookie, authorCookie)
              , (hXInertia, "true")
              , (hContentType, "multipart/form-data; boundary=" <> boundary)
              ]
          )
          (buildMpBody boundary [("attachment", Just ("post-b.pdf", "application/pdf"), validPdf)])
      simpleStatus rUpB `shouldBe` status303

      attARows <-
        either (fail . T.unpack) pure
          =<< runAppM env2 (transaction (Right @Text <$> listAttachmentsForPost seeded.postAId))
      attBRows <-
        either (fail . T.unpack) pure
          =<< runAppM env2 (transaction (Right @Text <$> listAttachmentsForPost seeded.postBId))
      (attAKey, attARec) <- case attARows of
        [Entity k r] -> pure (k, r)
        other -> fail ("Expected 1 attachment on postA, got " <> show (length other))
      attBKey <- case attBRows of
        [Entity k _] -> pure k
        other -> fail ("Expected 1 attachment on postB, got " <> show (length other))
      let attAId = AttachmentId (fromSqlKey attAKey)
          attBId = AttachmentId (fromSqlKey attBKey)
          dlUrlA = webLinks.posts.attachmentsDownload seeded.postAId attAId

      -- UP-12 Prop redaction across Inertia JSON, Inertia initial HTML, and Server HTML edit responses
      let editInertiaPath = "/posts/" <> BS8.pack (show seeded.postAId.unPostId) <> "/edit"
          editHtmlPath = "/html/posts/" <> BS8.pack (show seeded.postAId.unPostId) <> "/edit"
      rEditJson <-
        sendReq app methodGet editInertiaPath (withInertiaHeaders Nothing [(hCookie, authorCookie)]) ""
      rEditInitial <- sendReq app methodGet editInertiaPath [(hCookie, authorCookie)] ""
      rEditHtml <- sendReq app methodGet editHtmlPath [(hCookie, authorCookie)] ""

      mapM_
        ( \resp -> do
            simpleStatus resp `shouldBe` status200
            assertNoSecretInResponse auditCfg resp
            let bodyTxt = TE.decodeUtf8Lenient (LBS.toStrict (simpleBody resp))
            bodyTxt `shouldSatisfy` T.isInfixOf "diagram café.png"
            bodyTxt `shouldSatisfy` T.isInfixOf dlUrlA
            bodyTxt `shouldSatisfy` (not . T.isInfixOf "objectKey")
            bodyTxt `shouldSatisfy` (not . T.isInfixOf attARec.postAttachmentRecordObjectKey)
            bodyTxt `shouldSatisfy` (not . T.isInfixOf "storage/app")
            bodyTxt `shouldSatisfy` (not . T.isInfixOf ".tmp")
            bodyTxt `shouldSatisfy` (not . T.isInfixOf "minioadmin")
        )
        [rEditJson, rEditInitial, rEditHtml]

      -- DL-01 Authorized streaming download
      rDlOk <- sendReq app methodGet (TE.encodeUtf8 dlUrlA) [(hCookie, authorCookie)] ""
      simpleStatus rDlOk `shouldBe` status200
      LBS.toStrict (simpleBody rDlOk) `shouldBe` bigValidPng
      lookup hContentType (simpleHeaders rDlOk) `shouldBe` Just "image/png"
      lookup hContentLength (simpleHeaders rDlOk)
        `shouldBe` Just (BS8.pack (show (BS.length bigValidPng)))
      lookup "X-Content-Type-Options" (simpleHeaders rDlOk) `shouldBe` Just "nosniff"
      lookup "Cache-Control" (simpleHeaders rDlOk) `shouldBe` Just "private, no-store"
      case lookup "Content-Disposition" (simpleHeaders rDlOk) of
        Just cd -> do
          cd `shouldSatisfy` BS.isPrefixOf "attachment; filename=\""
          cd `shouldSatisfy` BS.isInfixOf "filename*=UTF-8''"
        Nothing -> expectationFailure "Missing Content-Disposition header on download"

      -- DL-02 Unauthenticated guest -> 303 redirect to /login with empty body
      rDlGuest <- sendReq app methodGet (TE.encodeUtf8 dlUrlA) [] ""
      simpleStatus rDlGuest `shouldBe` status303
      lookup hLocation (simpleHeaders rDlGuest) `shouldBe` Just "/login"
      simpleBody rDlGuest `shouldBe` ""

      -- DL-02 Unauthorized member on private draft -> 403 Forbidden with zero file bytes
      rDlOther <- sendReq app methodGet (TE.encodeUtf8 dlUrlA) [(hCookie, otherCookie)] ""
      simpleStatus rDlOther `shouldBe` status403
      LBS.toStrict (simpleBody rDlOther) `shouldSatisfy` (not . BS.isInfixOf bigValidPng)

      -- DL-03 Cross-post IDOR (postA URL requesting attachment from postB) -> 404 Not Found
      let idorUrl = webLinks.posts.attachmentsDownload seeded.postAId attBId
      rIdor <- sendReq app methodGet (TE.encodeUtf8 idorUrl) [(hCookie, authorCookie)] ""
      simpleStatus rIdor `shouldBe` status404

      -- DL-05 Batch loading query count via loadAttachmentsForPosts (zero N+1)
      batchRes <-
        assertMaxQueries tenv.queryCounter 2 $
          runAppM env2 . transaction $
            Right @Text
              <$> loadAttachmentsForPosts
                [toSqlKey seeded.postAId.unPostId, toSqlKey seeded.postBId.unPostId]
      case batchRes of
        Left err -> expectationFailure (T.unpack err)
        Right m -> do
          length (Map.findWithDefault [] (toSqlKey seeded.postAId.unPostId) m) `shouldBe` 1
          length (Map.findWithDefault [] (toSqlKey seeded.postBId.unPostId) m) `shouldBe` 1

      -- DL-04 Authorized delete via Inertia removes DB row and storage object; subsequent download -> 404
      let delUrlA = webLinks.posts.attachmentsDestroy seeded.postAId attAId
      rDelA <-
        sendReq
          app
          methodDelete
          (TE.encodeUtf8 delUrlA)
          (withCsrfHeader (TE.encodeUtf8 authorCsrf) [(hCookie, authorCookie), (hXInertia, "true")])
          ""
      simpleStatus rDelA `shouldBe` status303
      rDlAfterDel <- sendReq app methodGet (TE.encodeUtf8 dlUrlA) [(hCookie, authorCookie)] ""
      simpleStatus rDlAfterDel `shouldBe` status404

      -- DL-04 Authorized delete via HTML companion form removes postB attachment too
      let htmlDelUrlB =
            "/html/posts/"
              <> BS8.pack (show seeded.postBId.unPostId)
              <> "/attachments/"
              <> BS8.pack (show attBId.unAttachmentId)
              <> "/delete"
      rHtmlDelB <-
        sendReq
          app
          methodPost
          htmlDelUrlB
          [ (hCookie, authorCookie)
          , (hContentType, "application/x-www-form-urlencoded")
          ]
          (encodeUrlEncodedPairs [("_token", authorCsrf)])
      simpleStatus rHtmlDelB `shouldBe` status303
      readStoredObjects tenv.testHandles.inMemoryStorage >>= (`shouldBe` Map.empty)
      listAllAttachmentRows env2 >>= (`shouldBe` [])

spec :: Spec
spec = do
  describe "Config.StorageConfig validation" $ do
    let mkSource overrides =
          let base =
                Map.fromList
                  [ ("APP_ENV", "test")
                  , ("DATABASE_URL", "sqlite://:memory:")
                  , ("SESSION_SECRET", "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef")
                  , ("S3_ENDPOINT", "http://127.0.0.1:9000")
                  , ("S3_REGION", "us-east-1")
                  , ("S3_BUCKET", "haskavel-test")
                  , ("S3_ACCESS_KEY_ID", "test-access-key")
                  , ("S3_SECRET_ACCESS_KEY", "test-secret-key")
                  ]
              merged = Map.union (Map.fromList overrides) base
           in ConfigSource
                { lookupConfigKey = \k -> (SourceProcessEnv,) <$> Map.lookup k merged
                }

    it "decodes default StorageConfig and enforces STORAGE_LOCAL_ROOT and upload byte bounds" $ do
      case decodeStarterConfig starterExtensions (mkSource []) of
        Left errs -> expectationFailure ("Expected default config to succeed, got: " <> show errs)
        Right cfg -> do
          cfg.storage.localRoot `shouldBe` "storage/app"
          cfg.storage.maxFileBytes `shouldBe` 5 * 1024 * 1024
          cfg.storage.maxRequestBytes `shouldBe` 10 * 1024 * 1024

      case decodeStarterConfig starterExtensions (mkSource [("STORAGE_LOCAL_ROOT", "   ")]) of
        Left _ -> pure ()
        Right cfg -> expectationFailure ("Expected blank STORAGE_LOCAL_ROOT to fail, got: " <> show cfg.storage)

      case decodeStarterConfig starterExtensions (mkSource [("UPLOAD_MAX_FILE_BYTES", "0")]) of
        Left _ -> pure ()
        Right cfg -> expectationFailure ("Expected 0 UPLOAD_MAX_FILE_BYTES to fail, got: " <> show cfg.storage)

      case decodeStarterConfig
        starterExtensions
        (mkSource [("UPLOAD_MAX_FILE_BYTES", "2000"), ("UPLOAD_MAX_REQUEST_BYTES", "1000")]) of
        Left _ -> pure ()
        Right cfg ->
          expectationFailure ("Expected maxRequestBytes < maxFileBytes to fail, got: " <> show cfg.storage)

  describe "Feature.AttachmentUploadSpec (SQLite parity: UP-01..UP-12, DL-01..DL-05)" $
    attachmentBackendSuite $ \action -> do
      cfg <- defaultSqliteTestConfig
      withSqliteTestDb cfg action

  describe "Feature.AttachmentUploadSpec (Postgres: UP-01..UP-12, DL-01..DL-05)" $
    attachmentBackendSuite (withIsolatedTestDb 2)
