{- |
Module      : Haskavel.OAuth
Description : Optional MIT PKCE OAuth2 and OIDC social login package for Haskavel.
License     : MIT

Re-exports OAuth configuration, PKCE S256 / AES-256-GCM helpers, single-use
DB attempt storage, GitHub and OIDC Core Section 3.1.3.7 providers, the
@mountSubApp@ WAI sub-application, and the Haskavel 'Extension'.
-}
module Haskavel.OAuth (
  module Haskavel.OAuth.Config,
  module Haskavel.OAuth.IdTokenPolicy,
  module Haskavel.OAuth.Pkce,
  module Haskavel.OAuth.AttemptStore,
  module Haskavel.OAuth.Provider,
  module Haskavel.OAuth.Jwks,
  module Haskavel.OAuth.Routes,
  module Haskavel.OAuth.Extension,
) where

import Haskavel.OAuth.AttemptStore
import Haskavel.OAuth.Config
import Haskavel.OAuth.Extension
import Haskavel.OAuth.IdTokenPolicy
import Haskavel.OAuth.Jwks
import Haskavel.OAuth.Pkce
import Haskavel.OAuth.Provider
import Haskavel.OAuth.Routes
