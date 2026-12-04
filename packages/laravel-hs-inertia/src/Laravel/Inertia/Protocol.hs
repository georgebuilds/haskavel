module Laravel.Inertia.Protocol (
  inertiaHeader,
  inertiaVersionHeader,
  inertiaPartialDataHeader,
  inertiaPartialComponentHeader,
  inertiaLocationHeader,
  isInertiaRequest,
  isAssetVersionMismatch,
) where

import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.Text.Encoding qualified as TE
import Network.HTTP.Types (HeaderName, RequestHeaders)

inertiaHeader :: HeaderName
inertiaHeader = "X-Inertia"

inertiaVersionHeader :: HeaderName
inertiaVersionHeader = "X-Inertia-Version"

inertiaPartialDataHeader :: HeaderName
inertiaPartialDataHeader = "X-Inertia-Partial-Data"

inertiaPartialComponentHeader :: HeaderName
inertiaPartialComponentHeader = "X-Inertia-Partial-Component"

inertiaLocationHeader :: HeaderName
inertiaLocationHeader = "X-Inertia-Location"

isInertiaRequest :: RequestHeaders -> Bool
isInertiaRequest headers =
  lookup inertiaHeader headers == Just ("true" :: ByteString)

isAssetVersionMismatch :: Text -> RequestHeaders -> Bool
isAssetVersionMismatch serverVersion headers =
  case lookup inertiaVersionHeader headers of
    Nothing -> False
    Just clientVersion -> clientVersion /= TE.encodeUtf8 serverVersion
