module Http.Controllers.Attachments (
  store,
  download,
  destroy,
  htmlStore,
  htmlDestroy,
  attachmentDtosToViewModels,
) where

import Actions.Attachments (
  AttachmentActionError (..),
  AuthorizedDownload (..),
  attachFileToPost,
  authorizeAttachmentDownload,
  deleteAttachment,
  listPostAttachments,
 )
import Control.Exception (throwIO)
import Control.Monad.IO.Class (liftIO)
import Data.ByteString.Char8 qualified as BS8
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Domain.Posts (PostId, UserId (..))
import Haskavel.Auth (Principal (..))
import Haskavel.Auth.Policy (PolicyError (..))
import Haskavel.Config (CoreConfig (..))
import Haskavel.Core.App (
  AppEnv (..),
  AppHttpError (..),
  RequestContext (..),
  WebM,
  askAppEnv,
  askRequestContext,
  askWaiRequest,
  authorizePolicyWeb,
  flashError,
  flashErrors,
  flashSuccess,
  liftApp,
  requireAuthenticatedBrowser,
  requireAuthenticatedWeb,
 )
import Haskavel.Inertia (BrowserAction, redirectSeeOther)
import Haskavel.Services (StorageError (..), runStorageGetStream)
import Haskavel.Storage.Upload (
  UploadPolicy (..),
  contentDispositionAttachment,
  uploadErrorToMessage,
 )
import Haskavel.Views (
  HtmlResponse,
  htmxOrRedirectResponse,
  renderHtmlResponse,
  renderHtmxOrLayout,
  renderNotFoundHtmlResponse,
 )
import Haskavel.Web.Security (effectiveSecureCookies)
import Haskavel.Web.Session (
  checkRequestOrFormCsrf,
  sessionSetCookieHeadersFromHandle,
 )
import Http.Controllers.Posts (StarterViewRuntime (..))
import Http.Requests.Attachment (AttachmentDto (..), AttachmentId)
import Http.Requests.StorePost (parseUrlEncodedForm)
import Network.HTTP.Types (
  Header,
  hContentLength,
  hContentType,
  methodHead,
  mkStatus,
  status200,
  status403,
  status422,
  status500,
 )
import Network.Wai qualified as Wai
import Routes.Web (
  AuthWebRoutes (..),
  HtmlAuthRoutes (..),
  HtmlPostsWebRoutes (..),
  PostsWebRoutes (..),
  WebRoutes (..),
  webLinks,
 )
import Text.Blaze.Html5 qualified as H
import Views.Posts (
  AttachmentPanelViewModel (..),
  AttachmentViewModel (..),
  NotFoundViewModel (..),
  StatusErrorViewModel (..),
  formatAttachmentBytes,
  renderAttachmentsPanelFragment,
  renderNotFoundPost,
  renderNotFoundPostFragment,
  renderStatusErrorFragment,
  renderStatusErrorPage,
 )

attachmentDtosToViewModels :: [AttachmentDto] -> [AttachmentViewModel]
attachmentDtosToViewModels =
  map $ \dto ->
    AttachmentViewModel
      { id = dto.id
      , originalFilename = dto.originalFilename
      , contentType = dto.contentType
      , formattedSize = formatAttachmentBytes dto.byteSize
      , downloadUrl = dto.downloadUrl
      }

acceptMimesText :: UploadPolicy -> Text
acceptMimesText policy = T.intercalate "," (Set.toAscList policy.allowedMimeTypes)

webCookieHeaders :: WebM [Header]
webCookieHeaders = do
  env <- askAppEnv
  reqCtx <- askRequestContext
  let isSec = effectiveSecureCookies env.config.appEnv reqCtx.isHttpsRequest
  liftIO (sessionSetCookieHeadersFromHandle isSec reqCtx.sessionHandle)

currentHtmlPath :: Wai.Request -> Text
currentHtmlPath req = TE.decodeUtf8Lenient (Wai.rawPathInfo req <> Wai.rawQueryString req)

htmlCsrfFailure :: [Header] -> HtmlResponse
htmlCsrfFailure cookieHdrs =
  renderHtmlResponse
    (mkStatus 419 "Page Expired")
    cookieHdrs
    (H.p "CSRF token mismatch (419 Page Expired).")

htmlForbiddenResponse :: Bool -> StarterViewRuntime -> [Header] -> Text -> HtmlResponse
htmlForbiddenResponse isHtmx viewRt cookieHdrs msg =
  let vm =
        StatusErrorViewModel
          { statusCodeNum = 403
          , heading = "403 Forbidden"
          , message = msg
          , errorReference = Nothing
          , debugDetail = Nothing
          , viteConfig = viewRt.viteConfig
          , viteManifest = viewRt.viteManifest
          }
   in renderHtmxOrLayout
        isHtmx
        status403
        cookieHdrs
        (renderStatusErrorPage vm)
        (renderStatusErrorFragment vm)

htmlNotFoundResponse :: Bool -> StarterViewRuntime -> [Header] -> Text -> HtmlResponse
htmlNotFoundResponse isHtmx viewRt cookieHdrs msg =
  let nfVm =
        NotFoundViewModel
          { message = msg
          , viteConfig = viewRt.viteConfig
          , viteManifest = viewRt.viteManifest
          }
   in renderNotFoundHtmlResponse
        isHtmx
        cookieHdrs
        (renderNotFoundPost nfVm)
        (renderNotFoundPostFragment nfVm)

-- * Inertia / Vue 3 multipart upload, authorized streaming download, and delete

store :: UploadPolicy -> PostId -> WebM BrowserAction
store policy pid = do
  principal <- requireAuthenticatedBrowser webLinks.auth.loginPage
  uploaderId <- case principal.principalAccountId of
    Nothing -> liftIO (throwIO (UnauthorizedError "Authenticated account is required."))
    Just acctId -> pure (UserId acctId)
  reqCtx <- askRequestContext
  rawReq <- askWaiRequest
  res <-
    liftApp $
      attachFileToPost
        principal
        uploaderId
        pid
        policy
        webLinks.posts.attachmentsDownload
        (\mpParams -> checkRequestOrFormCsrf reqCtx.sessionHandle rawReq (Map.lookup "_token" mpParams))
        rawReq
  case res of
    Right _ -> do
      flashSuccess "Attachment uploaded."
      redirectSeeOther (webLinks.posts.edit pid)
    Left AttachmentPostNotFound ->
      liftIO (throwIO (NotFoundError "Post not found"))
    Left AttachmentNotFound ->
      liftIO (throwIO (NotFoundError "Attachment not found"))
    Left (AttachmentForbidden polErr) -> do
      authorizePolicyWeb (Left polErr)
      redirectSeeOther (webLinks.posts.edit pid)
    Left AttachmentCsrfInvalid ->
      liftIO (throwIO (PageExpiredError "CSRF token mismatch (419 Page Expired)."))
    Left (AttachmentUploadRejected uploadErr) -> do
      flashErrors (Map.singleton "attachment" (uploadErrorToMessage uploadErr))
      redirectSeeOther (webLinks.posts.edit pid)
    Left (AttachmentPersistenceFailed _) -> do
      flashError "Unable to save attachment metadata. Please try again."
      redirectSeeOther (webLinks.posts.edit pid)

download :: PostId -> AttachmentId -> WebM Wai.Response
download pid attId = do
  principal <- requireAuthenticatedBrowser webLinks.auth.loginPage
  env <- askAppEnv
  rawReq <- askWaiRequest
  res <- liftApp (authorizeAttachmentDownload principal pid attId)
  case res of
    Left AttachmentPostNotFound ->
      liftIO (throwIO (NotFoundError "Post not found"))
    Left AttachmentNotFound ->
      liftIO (throwIO (NotFoundError "Attachment not found"))
    Left (AttachmentForbidden polErr) -> do
      authorizePolicyWeb (Left polErr)
      liftIO (throwIO (ForbiddenError "Forbidden"))
    Left _ ->
      pure
        ( Wai.responseLBS
            status500
            [(hContentType, "text/plain; charset=utf-8")]
            "Unexpected attachment error"
        )
    Right dl -> do
      let hdrs =
            [ (hContentType, TE.encodeUtf8 dl.dlContentType)
            , ("Content-Disposition", contentDispositionAttachment dl.dlOriginalFilename)
            , (hContentLength, BS8.pack (show dl.dlByteSize))
            , ("X-Content-Type-Options", "nosniff")
            , ("Cache-Control", "private, no-store")
            ]
      streamRes <-
        liftIO $
          runStorageGetStream env.storage dl.dlObjectKey $ \streamingBody ->
            if Wai.requestMethod rawReq == methodHead
              then pure (Wai.responseLBS status200 hdrs "")
              else pure (Wai.responseStream status200 hdrs streamingBody)
      case streamRes of
        Left (ObjectNotFound _) ->
          liftIO (throwIO (NotFoundError "Attachment file not found"))
        Left _ ->
          pure
            ( Wai.responseLBS
                status500
                [(hContentType, "text/plain; charset=utf-8")]
                "Unable to stream attachment"
            )
        Right resp -> pure resp

destroy :: PostId -> AttachmentId -> WebM BrowserAction
destroy pid attId = do
  principal <- requireAuthenticatedBrowser webLinks.auth.loginPage
  res <- liftApp (deleteAttachment principal pid attId)
  case res of
    Right () -> do
      flashSuccess "Attachment deleted."
      redirectSeeOther (webLinks.posts.edit pid)
    Left AttachmentPostNotFound ->
      liftIO (throwIO (NotFoundError "Post not found"))
    Left AttachmentNotFound ->
      liftIO (throwIO (NotFoundError "Attachment not found"))
    Left (AttachmentForbidden polErr) -> do
      authorizePolicyWeb (Left polErr)
      redirectSeeOther (webLinks.posts.edit pid)
    Left _ -> do
      flashError "Unable to delete attachment. Please try again."
      redirectSeeOther (webLinks.posts.edit pid)

-- * Server HTML / HTMX companion upload and delete

htmlStore :: StarterViewRuntime -> UploadPolicy -> PostId -> WebM HtmlResponse
htmlStore viewRt policy pid = do
  reqCtx <- askRequestContext
  rawReq <- askWaiRequest
  authChk <- requireAuthenticatedWeb webLinks.htmlAuth.loginPage (currentHtmlPath rawReq)
  case authChk of
    Left loginPath -> do
      cookieHdrs <- webCookieHeaders
      pure (htmxOrRedirectResponse reqCtx.isHtmxRequest cookieHdrs loginPath)
    Right principal -> do
      cookieHdrs <- webCookieHeaders
      case principal.principalAccountId of
        Nothing ->
          pure (htmxOrRedirectResponse reqCtx.isHtmxRequest cookieHdrs webLinks.htmlAuth.loginPage)
        Just acctId -> do
          let verifyCsrf params =
                checkRequestOrFormCsrf reqCtx.sessionHandle rawReq (Map.lookup "_token" params)
          res <-
            liftApp $
              attachFileToPost
                principal
                (UserId acctId)
                pid
                policy
                webLinks.posts.attachmentsDownload
                verifyCsrf
                rawReq
          case res of
            Right _ ->
              if reqCtx.isHtmxRequest
                then do
                  atts <- liftApp (listPostAttachments pid webLinks.posts.attachmentsDownload)
                  let panelVm =
                        AttachmentPanelViewModel
                          { postId = pid
                          , csrfToken = reqCtx.csrfToken
                          , acceptMimes = acceptMimesText policy
                          , attachmentError = Nothing
                          , attachments = attachmentDtosToViewModels atts
                          }
                  pure (renderHtmlResponse status200 cookieHdrs (renderAttachmentsPanelFragment panelVm))
                else do
                  flashSuccess "Attachment uploaded."
                  pure (htmxOrRedirectResponse False cookieHdrs (webLinks.htmlPosts.edit pid))
            Left AttachmentCsrfInvalid ->
              pure (htmlCsrfFailure cookieHdrs)
            Left (AttachmentForbidden (PolicyForbidden _ reason)) ->
              pure (htmlForbiddenResponse reqCtx.isHtmxRequest viewRt cookieHdrs reason)
            Left (AttachmentForbidden (PolicyUnauthenticated _)) ->
              pure (htmxOrRedirectResponse reqCtx.isHtmxRequest cookieHdrs webLinks.htmlAuth.loginPage)
            Left AttachmentPostNotFound ->
              pure (htmlNotFoundResponse reqCtx.isHtmxRequest viewRt cookieHdrs "Post not found")
            Left AttachmentNotFound ->
              pure (htmlNotFoundResponse reqCtx.isHtmxRequest viewRt cookieHdrs "Attachment not found")
            Left (AttachmentUploadRejected uploadErr) -> do
              let errMsg = uploadErrorToMessage uploadErr
              if reqCtx.isHtmxRequest
                then do
                  atts <- liftApp (listPostAttachments pid webLinks.posts.attachmentsDownload)
                  let panelVm =
                        AttachmentPanelViewModel
                          { postId = pid
                          , csrfToken = reqCtx.csrfToken
                          , acceptMimes = acceptMimesText policy
                          , attachmentError = Just errMsg
                          , attachments = attachmentDtosToViewModels atts
                          }
                  pure (renderHtmlResponse status422 cookieHdrs (renderAttachmentsPanelFragment panelVm))
                else do
                  flashErrors (Map.singleton "attachment" errMsg)
                  pure (htmxOrRedirectResponse False cookieHdrs (webLinks.htmlPosts.edit pid))
            Left (AttachmentPersistenceFailed _) ->
              if reqCtx.isHtmxRequest
                then do
                  atts <- liftApp (listPostAttachments pid webLinks.posts.attachmentsDownload)
                  let panelVm =
                        AttachmentPanelViewModel
                          { postId = pid
                          , csrfToken = reqCtx.csrfToken
                          , acceptMimes = acceptMimesText policy
                          , attachmentError = Just "Unable to save attachment metadata. Please try again."
                          , attachments = attachmentDtosToViewModels atts
                          }
                  pure (renderHtmlResponse status500 cookieHdrs (renderAttachmentsPanelFragment panelVm))
                else do
                  flashError "Unable to save attachment metadata. Please try again."
                  pure (htmxOrRedirectResponse False cookieHdrs (webLinks.htmlPosts.edit pid))

htmlDestroy :: StarterViewRuntime -> UploadPolicy -> PostId -> AttachmentId -> WebM HtmlResponse
htmlDestroy viewRt policy pid attId = do
  reqCtx <- askRequestContext
  rawReq <- askWaiRequest
  authChk <- requireAuthenticatedWeb webLinks.htmlAuth.loginPage (currentHtmlPath rawReq)
  case authChk of
    Left loginPath -> do
      cookieHdrs <- webCookieHeaders
      pure (htmxOrRedirectResponse reqCtx.isHtmxRequest cookieHdrs loginPath)
    Right principal -> do
      cookieHdrs <- webCookieHeaders
      rawBody <- liftIO (Wai.strictRequestBody rawReq)
      let form = parseUrlEncodedForm rawBody
      csrfOk <- liftIO (checkRequestOrFormCsrf reqCtx.sessionHandle rawReq (Map.lookup "_token" form))
      if not csrfOk
        then pure (htmlCsrfFailure cookieHdrs)
        else do
          res <- liftApp (deleteAttachment principal pid attId)
          case res of
            Right () ->
              if reqCtx.isHtmxRequest
                then do
                  atts <- liftApp (listPostAttachments pid webLinks.posts.attachmentsDownload)
                  let panelVm =
                        AttachmentPanelViewModel
                          { postId = pid
                          , csrfToken = reqCtx.csrfToken
                          , acceptMimes = acceptMimesText policy
                          , attachmentError = Nothing
                          , attachments = attachmentDtosToViewModels atts
                          }
                  pure (renderHtmlResponse status200 cookieHdrs (renderAttachmentsPanelFragment panelVm))
                else do
                  flashSuccess "Attachment deleted."
                  pure (htmxOrRedirectResponse False cookieHdrs (webLinks.htmlPosts.edit pid))
            Left (AttachmentForbidden (PolicyForbidden _ reason)) ->
              pure (htmlForbiddenResponse reqCtx.isHtmxRequest viewRt cookieHdrs reason)
            Left (AttachmentForbidden (PolicyUnauthenticated _)) ->
              pure (htmxOrRedirectResponse reqCtx.isHtmxRequest cookieHdrs webLinks.htmlAuth.loginPage)
            Left AttachmentPostNotFound ->
              pure (htmlNotFoundResponse reqCtx.isHtmxRequest viewRt cookieHdrs "Post not found")
            Left AttachmentNotFound ->
              pure (htmlNotFoundResponse reqCtx.isHtmxRequest viewRt cookieHdrs "Attachment not found")
            Left _ ->
              pure (renderHtmlResponse status500 cookieHdrs (H.p "Unable to delete attachment."))
