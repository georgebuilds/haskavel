{-# LANGUAGE CPP #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TemplateHaskell #-}

module Views.Posts
  ( PostEditViewModel (..)
  , EditPostView
  , toPostEditViewModel
  , renderEditPost
  , renderEditPostUtf8
  , renderEditPostFragment
  , renderEditPostEngineB
  , renderEditPostFragmentEngineB
  , renderEditPostResponse
  , renderEditPostDevReload
  ) where

import Data.ByteString.Lazy (LazyByteString)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Domain.Posts (DomainPost (..), PostId (..), PostStatus (..), unPostTitle)
import Framework.Web.View
  ( AppRoute (..)
  , AssetEnv (..)
  , FieldSpec (..)
  , FlashBanner (..)
  , PageLayout (..)
  , csrfHiddenInput
  , fieldInputEngineB
  , fieldInputHamlet
  , fieldTextareaEngineB
  , fieldTextareaHamlet
  , layoutAppEngineB
  , layoutAppHamlet
  , methodOverrideInput
  , renderAppRoute
  )
import Text.Blaze.Html (Html)
import Text.Blaze.Html.Renderer.Utf8 (renderHtml)
import Text.Hamlet (HtmlUrl, hamletFile)
import Text.Hamlet.Runtime qualified as HR
#ifdef WITH_HSX
import IHP.HSX.QQ (uncheckedHsx)
import IHP.HSX.ToHtml ()
#else
import Text.Blaze.Html (toHtml)
import Text.Blaze.Html5 qualified as H
import Text.Blaze.Html5.Attributes qualified as A
import Text.Blaze.Internal (customParent)
#endif

-- | Pure, database-free view model for the protected post edit form.
-- `EditPostView` aliases this record to preserve Square 0.2's `renderEditPost :: EditPostView -> Html` ABI.
data PostEditViewModel = PostEditViewModel
  { postId          :: PostId
  , titleText       :: Text
  , subtitleText    :: Maybe Text
  , embargoDateText :: Maybe Text
  , wordBudgetText  :: Text
  , bodyText        :: Text
  , status          :: PostStatus
  , csrfToken       :: Text
  , fieldErrors     :: Map Text Text
  , flashBanner     :: FlashBanner
  , assetEnv        :: AssetEnv
  }
  deriving stock (Eq, Show)

type EditPostView = PostEditViewModel

toPostEditViewModel :: Text -> DomainPost -> PostEditViewModel
toPostEditViewModel csrf post =
  PostEditViewModel
    { postId = post.postId
    , titleText = unPostTitle post.title
    , subtitleText = post.subtitle
    , embargoDateText = Nothing
    , wordBudgetText = "1200"
    , bodyText = post.body
    , status = post.status
    , csrfToken = csrf
    , fieldErrors = Map.empty
    , flashBanner = FlashBanner Nothing Nothing
    , assetEnv = ViteDevServer "http://127.0.0.1:5173"
    }

statusLabel :: PostStatus -> Text
statusLabel st =
  case st of
    Draft         -> "Draft"
    Scheduled _   -> "Scheduled"
    Published _ _ -> "Published"

mkFields :: PostEditViewModel -> (FieldSpec, FieldSpec, FieldSpec, FieldSpec, FieldSpec)
mkFields vm =
  ( FieldSpec "field-title" "title" "Title" vm.titleText "text" (Map.lookup "title" vm.fieldErrors) True Nothing
  , FieldSpec "field-subtitle" "subtitle" "Subtitle" (fromMaybe "" vm.subtitleText) "text" (Map.lookup "subtitle" vm.fieldErrors) False (Just "Leave blank to clear subtitle.")
  , FieldSpec "field-embargo" "embargoDate" "Embargo date (ISO YYYY-MM-DD)" (fromMaybe "" vm.embargoDateText) "date" (Map.lookup "embargoDate" vm.fieldErrors) False Nothing
  , FieldSpec "field-budget" "wordBudget" "Word budget" vm.wordBudgetText "text" (Map.lookup "wordBudget" vm.fieldErrors) True Nothing
  , FieldSpec "field-body" "body" "Body markdown" vm.bodyText "textarea" (Map.lookup "body" vm.fieldErrors) True Nothing
  )

editFormUrl :: PostEditViewModel -> HtmlUrl AppRoute
editFormUrl viewModel =
  let (titleField, subtitleField, embargoField, wordBudgetField, bodyField) = mkFields viewModel
   in $(hamletFile "resources/views/posts/edit.hamlet")

-- | Engine A full document (compiled TH)
renderEditPost :: EditPostView -> Html
renderEditPost vm =
  let layout = PageLayout ("Edit: " <> vm.titleText) vm.assetEnv vm.flashBanner
   in layoutAppHamlet layout (editFormUrl vm)
{-# NOINLINE renderEditPost #-}

renderEditPostUtf8 :: EditPostView -> LazyByteString
renderEditPostUtf8 = renderHtml . renderEditPostFragment
{-# NOINLINE renderEditPostUtf8 #-}

-- | Engine A bare form fragment for `HX-Request: true` partial updates
renderEditPostFragment :: EditPostView -> Html
renderEditPostFragment vm = editFormUrl vm renderAppRoute
{-# NOINLINE renderEditPostFragment #-}

-- | Selects full layout vs. HTMX partial based on incoming `HX-Request == Just "true"`
renderEditPostResponse :: Bool -> EditPostView -> Html
renderEditPostResponse isHtmx vm =
  if isHtmx then renderEditPostFragment vm else renderEditPost vm

-- | Edit B2 characterization: runtime template reload via `Text.Hamlet.Runtime`.
renderEditPostDevReload :: FilePath -> EditPostView -> IO Html
renderEditPostDevReload templatePath vm = do
  tmpl <- HR.readHamletTemplateFile HR.defaultHamletSettings templatePath
  let envMap =
        Map.fromList
          [ ("titleText", HR.toHamletData vm.titleText)
          , ("csrfToken", HR.toHamletData vm.csrfToken)
          , ("updateUrl", HR.toHamletData (renderAppRoute (RoutePostUpdate vm.postId) []))
          , ("indexUrl", HR.toHamletData (renderAppRoute RoutePostsIndex []))
          ]
  HR.renderHamletTemplate tmpl envMap

-- | Engine B (`ihp-hsx` under +with-hsx, or Blaze HTML fallback under -with-hsx)
renderEditPostFragmentEngineB :: EditPostView -> Html
renderEditPostFragmentEngineB viewModel =
  let (titleField, subtitleField, embargoField, wordBudgetField, bodyField) = mkFields viewModel
      updateAction = renderAppRoute (RoutePostUpdate viewModel.postId) []
      indexHref = renderAppRoute RoutePostsIndex []
      previewHref = renderAppRoute (RoutePostEdit viewModel.postId) [("preview", "1")]
#ifdef WITH_HSX
   in [uncheckedHsx|
        <form id="post-edit-form" class="lh-form"
          data-marker="hsx-v1"
          method="post"
          action={updateAction}
          hx-post={updateAction}
          hx-target="#post-edit-form"
          hx-swap="outerHTML">
          {csrfHiddenInput viewModel.csrfToken}
          {methodOverrideInput "PUT"}
          <div class="lh-form-header">
            <h1>Edit post: {viewModel.titleText}</h1>
            <a class="lh-back-link" href={indexHref}>Back to all posts</a>
          </div>
          <aside class="lh-editorial-bar" aria-labelledby="editorial-bar-heading" data-controller="autosave" data-autosave-delay-value="1500">
            <div class="lh-editorial-bar__lead">
              <svg class="lh-icon" viewBox="0 0 20 20" fill="currentColor" aria-hidden="true" focusable="false">
                <path fill-rule="evenodd" d="M10 2a8 8 0 100 16 8 8 0 000-16zm.75 4.75a.75.75 0 00-1.5 0v3.5l2.25 1.35a.75.75 0 10.75-1.3l-1.5-.9V6.75z" clip-rule="evenodd"></path>
              </svg>
              <div>
                <h2 id="editorial-bar-heading" class="lh-editorial-bar__title">Autosave protection active</h2>
                <p id="editorial-bar-hint" class="lh-editorial-bar__hint">Draft revisions stay local until you publish.</p>
              </div>
            </div>
            <div class="lh-editorial-bar__actions" role="toolbar" aria-describedby="editorial-bar-hint">
              <button type="button" class="lh-btn lh-btn-ghost" data-action="autosave#revert" disabled={True}>
                Revert unsaved changes
              </button>
              <span class="lh-sync-pill" data-autosave-target="indicator" hidden={True}>Syncing...</span>
            </div>
          </aside>
          {fieldInputEngineB titleField}
          {fieldInputEngineB subtitleField}
          {fieldInputEngineB embargoField}
          {fieldInputEngineB wordBudgetField}
          {fieldTextareaEngineB 8 bodyField}
          <div class="lh-form-footer">
            <span class="lh-status-badge">Status: {statusLabel viewModel.status}</span>
            <a class="lh-link-secondary" href={previewHref}>Preview Inertia editor</a>
            <button type="submit" class="lh-btn lh-btn-primary">Save changes</button>
          </div>
        </form>
      |]
#else
   in H.form
        H.! A.id "post-edit-form"
        H.! A.class_ "lh-form"
        H.! H.customAttribute "data-marker" "blaze-v1"
        H.! A.method "post"
        H.! A.action (H.toValue updateAction)
        H.! H.customAttribute "hx-post" (H.toValue updateAction)
        H.! H.customAttribute "hx-target" "#post-edit-form"
        H.! H.customAttribute "hx-swap" "outerHTML" $ do
          csrfHiddenInput viewModel.csrfToken
          methodOverrideInput "PUT"
          H.div H.! A.class_ "lh-form-header" $ do
            H.h1 $ "Edit post: " <> toHtml viewModel.titleText
            H.a H.! A.class_ "lh-back-link" H.! A.href (H.toValue indexHref) $ "Back to all posts"
          H.aside
            H.! A.class_ "lh-editorial-bar"
            H.! H.customAttribute "aria-labelledby" "editorial-bar-heading"
            H.! H.customAttribute "data-controller" "autosave"
            H.! H.customAttribute "data-autosave-delay-value" "1500" $ do
              H.div H.! A.class_ "lh-editorial-bar__lead" $ do
                customParent (H.textTag "svg")
                  H.! A.class_ "lh-icon"
                  H.! H.customAttribute "viewBox" "0 0 20 20"
                  H.! H.customAttribute "fill" "currentColor"
                  H.! H.customAttribute "aria-hidden" "true"
                  H.! H.customAttribute "focusable" "false" $
                    customParent (H.textTag "path")
                      H.! H.customAttribute "fill-rule" "evenodd"
                      H.! H.customAttribute "d" "M10 2a8 8 0 100 16 8 8 0 000-16zm.75 4.75a.75.75 0 00-1.5 0v3.5l2.25 1.35a.75.75 0 10.75-1.3l-1.5-.9V6.75z"
                      H.! H.customAttribute "clip-rule" "evenodd" $ mempty
                H.div $ do
                  H.h2 H.! A.id "editorial-bar-heading" H.! A.class_ "lh-editorial-bar__title" $ "Autosave protection active"
                  H.p H.! A.id "editorial-bar-hint" H.! A.class_ "lh-editorial-bar__hint" $ "Draft revisions stay local until you publish."
              H.div H.! A.class_ "lh-editorial-bar__actions" H.! H.customAttribute "role" "toolbar" H.! H.customAttribute "aria-describedby" "editorial-bar-hint" $ do
                H.button H.! A.type_ "button" H.! A.class_ "lh-btn lh-btn-ghost" H.! H.customAttribute "data-action" "autosave#revert" H.! A.disabled "disabled" $
                  "Revert unsaved changes"
                H.span H.! A.class_ "lh-sync-pill" H.! H.customAttribute "data-autosave-target" "indicator" H.! A.hidden "hidden" $ "Syncing..."
          fieldInputEngineB titleField
          fieldInputEngineB subtitleField
          fieldInputEngineB embargoField
          fieldInputEngineB wordBudgetField
          fieldTextareaEngineB 8 bodyField
          H.div H.! A.class_ "lh-form-footer" $ do
            H.span H.! A.class_ "lh-status-badge" $ "Status: " <> toHtml (statusLabel viewModel.status)
            H.a H.! A.class_ "lh-link-secondary" H.! A.href (H.toValue previewHref) $ "Preview Inertia editor"
            H.button H.! A.type_ "submit" H.! A.class_ "lh-btn lh-btn-primary" $ "Save changes"
#endif
{-# NOINLINE renderEditPostFragmentEngineB #-}

renderEditPostEngineB :: EditPostView -> Html
renderEditPostEngineB vm =
  let layout = PageLayout ("Edit: " <> vm.titleText) vm.assetEnv vm.flashBanner
   in layoutAppEngineB layout (renderEditPostFragmentEngineB vm)
{-# NOINLINE renderEditPostEngineB #-}
