module Framework.Web.Inertia
  ( Page (..)
  , page
  , InertiaGet
  , BrowserForm
  , BrowserPost
  , BrowserPut
  , BrowserPatch
  , BrowserDelete
  , BrowserAction (..)
  , redirectSeeOther
  , escapeJsonForScriptTag
  , renderInertiaDocument
  ) where

import Data.Aeson (Value, object, (.=))
import Data.Aeson qualified as Aeson
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.Text (Text)
import Data.Text.Encoding qualified as TE
import Data.Word (Word8)
import Framework.Contract (HasContract (..))
import GHC.TypeLits (Symbol)
import Network.HTTP.Types (StdMethod (..))
import Servant.API (HasLink (..))

newtype Page (pageId :: Symbol) props = Page { unPage :: props }
  deriving stock (Eq, Show)

page :: props -> Page pageId props
page = Page

data InertiaGet (pageId :: Symbol) props

data BrowserForm (method :: StdMethod) req

data BrowserDelete

type BrowserPost req  = BrowserForm 'POST req
type BrowserPut req   = BrowserForm 'PUT req
type BrowserPatch req = BrowserForm 'PATCH req

newtype BrowserAction = RedirectSeeOther { redirectLocation :: Text }
  deriving stock (Eq, Show)

redirectSeeOther :: Applicative m => Text -> m BrowserAction
redirectSeeOther target = pure (RedirectSeeOther target)

instance HasLink (InertiaGet pageId props) where
  type MkLink (InertiaGet pageId props) a = a
  toLink toA _ = toA

instance HasLink (BrowserForm method req) where
  type MkLink (BrowserForm method req) a = a
  toLink toA _ = toA

instance HasLink BrowserDelete where
  type MkLink BrowserDelete a = a
  toLink toA _ = toA

escapeJsonForScriptTag :: LazyByteString -> LazyByteString
escapeJsonForScriptTag = Builder.toLazyByteString . LBS.foldr step mempty
  where
    step :: Word8 -> Builder.Builder -> Builder.Builder
    step 0x3C acc = Builder.byteString "\\u003c" <> acc
    step 0x3E acc = Builder.byteString "\\u003e" <> acc
    step 0x26 acc = Builder.byteString "\\u0026" <> acc
    step byte acc = Builder.word8 byte <> acc

renderInertiaDocument :: HasContract props => Text -> Text -> Text -> props -> LazyByteString
renderInertiaDocument componentName currentUrl assetVer props =
  let pageObj :: Value
      pageObj =
        object
          [ "component" .= componentName
          , "props" .= contractToValue props
          , "url" .= currentUrl
          , "version" .= assetVer
          , "clearHistory" .= False
          , "encryptHistory" .= False
          ]
      escapedJson = escapeJsonForScriptTag (Aeson.encode pageObj)
   in LBS.fromStrict (TE.encodeUtf8 "<!DOCTYPE html><html><head><meta charset=\"utf-8\"><title>Laravel Haskell</title></head><body><div id=\"app\"></div><script type=\"application/json\" data-page=\"app\">")
        <> escapedJson
        <> LBS.fromStrict (TE.encodeUtf8 "</script></body></html>")
