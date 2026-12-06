{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE TypeOperators #-}

module MismatchedPageSymbol (brokenServer) where

import Domain.Posts (PostId)
import GHC.Generics (Generic)
import Haskavel.Core.App (WebM)
import Haskavel.Inertia (InertiaGet, Page)
import Http.Requests.StorePost (PostEditProps)
import Servant.API (Capture, (:-), (:>))
import Servant.Server.Generic (AsServerT)

data EditRoute mode = EditRoute
  { edit :: mode :- Capture "post" PostId :> "edit" :> InertiaGet "Posts/Edit" PostEditProps
  }
  deriving stock (Generic)

wrongComponentHandler :: PostId -> WebM (Page "Posts/Index" PostEditProps)
wrongComponentHandler _ = error "compile-fail fixture"

-- Intentional compile failure: "Posts/Index" does not match "Posts/Edit".
brokenServer :: EditRoute (AsServerT WebM)
brokenServer =
  EditRoute
    { edit = wrongComponentHandler
    }
