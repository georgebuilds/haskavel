{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE NoFieldSelectors #-}

module StaleHaskellLink (staleEditUrl) where

import Data.Text (Text)
import Domain.Posts (PostId (..), TeamSlug)
import GHC.Generics (Generic)
import Http.Requests.StorePost (PostEditProps)
import Laravel.Inertia (InertiaGet)
import Laravel.Routing (renderRelativeLink)
import Servant.API (Capture, NamedRoutes, (:-), (:>))
import Servant.Links (AsLink, allFieldLinks')

data RefactoredWebRoutes mode = RefactoredWebRoutes
  { posts :: mode :- "teams" :> Capture "team" TeamSlug :> "posts" :> NamedRoutes RefactoredPostsRoutes
  }
  deriving stock (Generic)

data RefactoredPostsRoutes mode = RefactoredPostsRoutes
  { edit :: mode :- Capture "post" PostId :> "edit" :> InertiaGet "Posts/Edit" PostEditProps
  }
  deriving stock (Generic)

refactoredLinks :: RefactoredWebRoutes (AsLink Text)
refactoredLinks = allFieldLinks' renderRelativeLink

-- Intentional compile failure: omitting the newly required TeamSlug argument.
staleEditUrl :: PostId -> Text
staleEditUrl pid = refactoredLinks.posts.edit pid
