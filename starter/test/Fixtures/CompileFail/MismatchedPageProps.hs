{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE TypeOperators #-}

module MismatchedPageProps (brokenServer) where

import Domain.Posts (PostId)
import GHC.Generics (Generic)
import Haskavel.Core.App (WebM)
import Haskavel.Inertia (InertiaGet, Page)
import Http.Requests.StorePost (PostEditProps, PostsIndexProps)
import Servant.API (Capture, (:-), (:>))
import Servant.Server.Generic (AsServerT)

data EditRoute mode = EditRoute
  { edit :: mode :- Capture "post" PostId :> "edit" :> InertiaGet "Posts/Edit" PostEditProps
  }
  deriving stock (Generic)

wrongPropsHandler :: PostId -> WebM (Page "Posts/Edit" PostsIndexProps)
wrongPropsHandler _ = error "compile-fail fixture"

-- Intentional compile failure: PostsIndexProps does not match PostEditProps.
brokenServer :: EditRoute (AsServerT WebM)
brokenServer =
  EditRoute
    { edit = wrongPropsHandler
    }
