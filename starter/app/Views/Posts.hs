{-# LANGUAGE TemplateHaskell #-}

module Views.Posts (
  postsPageComponent,
  PostSummaryRow (..),
  PostsIndexViewModel (..),
  PostCreateViewModel (..),
  PostEditViewModel (..),
  AttachmentViewModel (..),
  AttachmentPanelViewModel (..),
  formatAttachmentBytes,
  attachmentsPanelHamlet,
  renderAttachmentsPanelFragment,
  NotFoundViewModel (..),
  StatusErrorViewModel (..),
  layoutAppHamlet,
  flashBannerHamlet,
  fieldInputHamlet,
  fieldTextareaHamlet,
  renderPostsIndex,
  renderPostsIndexFragment,
  renderCreatePost,
  renderCreatePostFragment,
  renderEditPost,
  renderEditPostFragment,
  renderNotFoundPost,
  renderNotFoundPostFragment,
  renderStatusErrorPage,
  renderStatusErrorFragment,
  renderEditPostDevReload,
) where

import Data.Int (Int64)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Domain.Posts (PostId, PostStatus (..))
import Haskavel.Views (
  FieldSpec (..),
  FlashBanner (..),
  PageLayout (..),
  ViteConfig,
  ViteManifest,
  csrfHiddenInput,
  emptyFlashBanner,
  methodOverrideInput,
  renderViteTags,
 )
import Http.Requests.Attachment (AttachmentId)
import Text.Blaze.Html (Html, toHtml)
import Text.Blaze.Html5 qualified as H
import Text.Blaze.Html5.Attributes qualified as A
import Text.Hamlet (HtmlUrl, hamletFile)
import Text.Hamlet.Runtime qualified as HR
import Text.Printf (printf)
import Views.Routes (StarterRoute (..), renderStarterRoute)

postsPageComponent :: Text
postsPageComponent = "Posts/Index"

data PostSummaryRow = PostSummaryRow
  { postId :: !PostId
  , title :: !Text
  , subtitle :: !(Maybe Text)
  , authorName :: !Text
  , status :: !PostStatus
  , wordBudget :: !Int64
  , updatedAtText :: !Text
  }
  deriving stock (Eq, Show)

data PostsIndexViewModel = PostsIndexViewModel
  { posts :: ![PostSummaryRow]
  , searchQuery :: !(Maybe Text)
  , currentPage :: !Int
  , totalPages :: !Int
  , totalCount :: !Int64
  , hasPrevPage :: !Bool
  , hasNextPage :: !Bool
  , csrfToken :: !Text
  , flashBanner :: !FlashBanner
  , viteConfig :: !ViteConfig
  , viteManifest :: !(Maybe ViteManifest)
  }
  deriving stock (Eq, Show)

data PostCreateViewModel = PostCreateViewModel
  { titleText :: !Text
  , subtitleText :: !Text
  , embargoDateText :: !Text
  , wordBudgetText :: !Text
  , bodyText :: !Text
  , csrfToken :: !Text
  , fieldErrors :: !(Map Text Text)
  , flashBanner :: !FlashBanner
  , viteConfig :: !ViteConfig
  , viteManifest :: !(Maybe ViteManifest)
  }
  deriving stock (Eq, Show)

data AttachmentViewModel = AttachmentViewModel
  { id :: !AttachmentId
  , originalFilename :: !Text
  , contentType :: !Text
  , formattedSize :: !Text
  , downloadUrl :: !Text
  }
  deriving stock (Eq, Show)

data AttachmentPanelViewModel = AttachmentPanelViewModel
  { postId :: !PostId
  , csrfToken :: !Text
  , acceptMimes :: !Text
  , attachmentError :: !(Maybe Text)
  , attachments :: ![AttachmentViewModel]
  }
  deriving stock (Eq, Show)

formatAttachmentBytes :: Int64 -> Text
formatAttachmentBytes n
  | n < 1024 = T.pack (show n) <> " B"
  | n < 1024 * 1024 = T.pack (printf "%.1f KiB" (fromIntegral n / 1024.0 :: Double))
  | otherwise = T.pack (printf "%.2f MiB" (fromIntegral n / (1024.0 * 1024.0) :: Double))

data PostEditViewModel = PostEditViewModel
  { postId :: !PostId
  , slugText :: !Text
  , titleText :: !Text
  , subtitleText :: !Text
  , initialSubtitleText :: !Text
  , clearSubtitleChecked :: !Bool
  , embargoDateText :: !Text
  , initialEmbargoDateText :: !Text
  , clearEmbargoDateChecked :: !Bool
  , wordBudgetText :: !Text
  , bodyText :: !Text
  , version :: !Int64
  , status :: !PostStatus
  , csrfToken :: !Text
  , fieldErrors :: !(Map Text Text)
  , flashBanner :: !FlashBanner
  , attachments :: ![AttachmentViewModel]
  , acceptAttachmentMimes :: !Text
  , viteConfig :: !ViteConfig
  , viteManifest :: !(Maybe ViteManifest)
  }
  deriving stock (Eq, Show)

data NotFoundViewModel = NotFoundViewModel
  { message :: !Text
  , viteConfig :: !ViteConfig
  , viteManifest :: !(Maybe ViteManifest)
  }
  deriving stock (Eq, Show)

data StatusErrorViewModel = StatusErrorViewModel
  { statusCodeNum :: !Int
  , heading :: !Text
  , message :: !Text
  , errorReference :: !(Maybe Text)
  , debugDetail :: !(Maybe Text)
  , viteConfig :: !ViteConfig
  , viteManifest :: !(Maybe ViteManifest)
  }
  deriving stock (Eq, Show)

statusLabel :: PostStatus -> Text
statusLabel st =
  case st of
    Draft -> "Draft"
    Scheduled _ -> "Scheduled"
    Published _ _ -> "Published"

flashBannerHamlet :: FlashBanner -> HtmlUrl StarterRoute
flashBannerHamlet banner = $(hamletFile "resources/views/partials/flash-banner.hamlet")

layoutAppHamlet :: PageLayout -> HtmlUrl StarterRoute -> Html
layoutAppHamlet layout bodyUrl =
  let assetsHtml = renderViteTags layout.viteConfig layout.viteManifest
      flashBannerHtml = flashBannerHamlet layout.flashBanner
   in $(hamletFile "resources/views/layouts/app.hamlet") renderStarterRoute

fieldInputHamlet :: FieldSpec -> HtmlUrl StarterRoute
fieldInputHamlet field =
  let hasError = isJust field.fieldError
      errId = field.fieldId <> "-error"
   in $(hamletFile "resources/views/partials/field-input.hamlet")

fieldTextareaHamlet :: Int -> FieldSpec -> HtmlUrl StarterRoute
fieldTextareaHamlet rowsCount field =
  let hasError = isJust field.fieldError
      errId = field.fieldId <> "-error"
   in $(hamletFile "resources/views/partials/field-textarea.hamlet")

postsIndexUrl :: PostsIndexViewModel -> HtmlUrl StarterRoute
postsIndexUrl viewModel =
  let searchInputValue = fromMaybe "" viewModel.searchQuery
      pageQuery targetPage =
        [("search", q) | Just q <- [viewModel.searchQuery], not (T.null q)]
          <> [("page", T.pack (show targetPage))]
      prevPageParams = pageQuery (max 1 (viewModel.currentPage - 1))
      nextPageParams = pageQuery (viewModel.currentPage + 1)
   in $(hamletFile "resources/views/posts/index.hamlet")

renderPostsIndexFragment :: PostsIndexViewModel -> Html
renderPostsIndexFragment vm = postsIndexUrl vm renderStarterRoute

renderPostsIndex :: PostsIndexViewModel -> Html
renderPostsIndex vm =
  let layout =
        PageLayout
          { pageTitle = "Posts - Haskavel"
          , viteConfig = vm.viteConfig
          , viteManifest = vm.viteManifest
          , flashBanner = vm.flashBanner
          }
   in layoutAppHamlet layout (postsIndexUrl vm)

mkPostFields ::
  Text ->
  Text ->
  Text ->
  Text ->
  Text ->
  Map Text Text ->
  (FieldSpec, FieldSpec, FieldSpec, FieldSpec, FieldSpec)
mkPostFields titleTxt subTxt embargoTxt budgetTxt bodyTxt errs =
  ( FieldSpec "field-title" "title" "Title" titleTxt "text" (Map.lookup "title" errs) True Nothing
  , FieldSpec
      "field-subtitle"
      "subtitle"
      "Subtitle"
      subTxt
      "text"
      (Map.lookup "subtitle" errs)
      False
      (Just "Edit to set a new subtitle, or check Clear subtitle to set NULL.")
  , FieldSpec
      "field-embargo"
      "embargoDate"
      "Embargo date (ISO YYYY-MM-DD)"
      embargoTxt
      "date"
      (Map.lookup "embargoDate" errs)
      False
      Nothing
  , FieldSpec
      "field-budget"
      "wordBudget"
      "Word budget"
      budgetTxt
      "text"
      (Map.lookup "wordBudget" errs)
      True
      Nothing
  , FieldSpec
      "field-body"
      "body"
      "Body markdown"
      bodyTxt
      "textarea"
      (Map.lookup "body" errs)
      False
      Nothing
  )

createFormUrl :: PostCreateViewModel -> HtmlUrl StarterRoute
createFormUrl viewModel =
  let (titleField, subtitleField, embargoField, wordBudgetField, bodyField) =
        mkPostFields
          viewModel.titleText
          viewModel.subtitleText
          viewModel.embargoDateText
          viewModel.wordBudgetText
          viewModel.bodyText
          viewModel.fieldErrors
      errBanner = viewModel.flashBanner.flashErrorText
   in $(hamletFile "resources/views/posts/create.hamlet")

renderCreatePostFragment :: PostCreateViewModel -> Html
renderCreatePostFragment vm = createFormUrl vm renderStarterRoute

renderCreatePost :: PostCreateViewModel -> Html
renderCreatePost vm =
  let layout =
        PageLayout
          { pageTitle = "Create post - Haskavel"
          , viteConfig = vm.viteConfig
          , viteManifest = vm.viteManifest
          , flashBanner = vm.flashBanner
          }
   in layoutAppHamlet layout (createFormUrl vm)

editFormUrl :: PostEditViewModel -> HtmlUrl StarterRoute
editFormUrl viewModel =
  let slugField =
        FieldSpec
          "field-slug"
          "slug"
          "URL Slug"
          viewModel.slugText
          "text"
          (Map.lookup "slug" viewModel.fieldErrors)
          True
          (Just "Lowercase letters, digits, and single hyphens (3-120 characters).")
      (titleField, subtitleField, embargoField, wordBudgetField, bodyField) =
        mkPostFields
          viewModel.titleText
          viewModel.subtitleText
          viewModel.embargoDateText
          viewModel.wordBudgetText
          viewModel.bodyText
          viewModel.fieldErrors
      versionText = T.pack (show viewModel.version)
      versionError = Map.lookup "version" viewModel.fieldErrors
      conflictBanner = viewModel.flashBanner.flashErrorText
      attachmentPanelVm =
        AttachmentPanelViewModel
          { postId = viewModel.postId
          , csrfToken = viewModel.csrfToken
          , acceptMimes = viewModel.acceptAttachmentMimes
          , attachmentError = Map.lookup "attachment" viewModel.fieldErrors
          , attachments = viewModel.attachments
          }
   in $(hamletFile "resources/views/posts/edit.hamlet")

attachmentsPanelHamlet :: AttachmentPanelViewModel -> HtmlUrl StarterRoute
attachmentsPanelHamlet vm = $(hamletFile "resources/views/partials/attachments.hamlet")

renderAttachmentsPanelFragment :: AttachmentPanelViewModel -> Html
renderAttachmentsPanelFragment vm = attachmentsPanelHamlet vm renderStarterRoute

renderEditPostFragment :: PostEditViewModel -> Html
renderEditPostFragment vm = editFormUrl vm renderStarterRoute

renderEditPost :: PostEditViewModel -> Html
renderEditPost vm =
  let layout =
        PageLayout
          { pageTitle = "Edit: " <> vm.titleText
          , viteConfig = vm.viteConfig
          , viteManifest = vm.viteManifest
          , flashBanner = vm.flashBanner
          }
   in layoutAppHamlet layout (editFormUrl vm)

notFoundUrl :: NotFoundViewModel -> HtmlUrl StarterRoute
notFoundUrl vm renderFn =
  H.section H.! A.class_ "lh-card lh-not-found" H.! H.customAttribute "role" "alert" $ do
    H.h1 "404 Not Found"
    H.p (toHtml vm.message)
    H.a H.! A.class_ "lh-btn lh-btn-primary" H.! A.href (H.toValue (renderFn RouteHtmlPostsIndex [])) $
      "Back to all posts"

renderNotFoundPostFragment :: NotFoundViewModel -> Html
renderNotFoundPostFragment vm = notFoundUrl vm renderStarterRoute

renderNotFoundPost :: NotFoundViewModel -> Html
renderNotFoundPost vm =
  let layout =
        PageLayout
          { pageTitle = "Not Found - Haskavel"
          , viteConfig = vm.viteConfig
          , viteManifest = vm.viteManifest
          , flashBanner = emptyFlashBanner
          }
   in layoutAppHamlet layout (notFoundUrl vm)

statusErrorUrl :: StatusErrorViewModel -> HtmlUrl StarterRoute
statusErrorUrl vm renderFn =
  H.section H.! A.class_ "lh-card lh-status-error" H.! H.customAttribute "role" "alert" $ do
    H.h1 (toHtml vm.heading)
    H.p (toHtml vm.message)
    case vm.errorReference of
      Nothing -> pure ()
      Just ref ->
        H.p H.! A.class_ "lh-error-ref" $ do
          "Error reference: "
          H.code (toHtml ref)
    case vm.debugDetail of
      Nothing -> pure ()
      Just detail ->
        H.pre H.! A.class_ "lh-error-debug" $ toHtml detail
    H.a H.! A.class_ "lh-btn lh-btn-primary" H.! A.href (H.toValue (renderFn RouteHtmlPostsIndex [])) $
      "Back to all posts"

renderStatusErrorFragment :: StatusErrorViewModel -> Html
renderStatusErrorFragment vm = statusErrorUrl vm renderStarterRoute

renderStatusErrorPage :: StatusErrorViewModel -> Html
renderStatusErrorPage vm =
  let layout =
        PageLayout
          { pageTitle = vm.heading <> " - Haskavel"
          , viteConfig = vm.viteConfig
          , viteManifest = vm.viteManifest
          , flashBanner = emptyFlashBanner
          }
   in layoutAppHamlet layout (statusErrorUrl vm)

{- | Optional development runtime reload renderer via Text.Hamlet.Runtime.
Requires DEV_RUNTIME_TEMPLATES=1 in Development mode and uses a flat Map binding table.
-}
renderEditPostDevReload :: FilePath -> PostEditViewModel -> IO Html
renderEditPostDevReload templatePath vm = do
  tmpl <- HR.readHamletTemplateFile HR.defaultHamletSettings templatePath
  let envMap =
        Map.fromList
          [ ("titleText", HR.toHamletData vm.titleText)
          , ("csrfToken", HR.toHamletData vm.csrfToken)
          , ("updateUrl", HR.toHamletData (renderStarterRoute (RouteHtmlPostUpdate vm.postId) []))
          , ("indexUrl", HR.toHamletData (renderStarterRoute RouteHtmlPostsIndex []))
          ]
  HR.renderHamletTemplate tmpl envMap
