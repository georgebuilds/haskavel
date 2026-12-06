{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}

module UndeclaredAccessRouteFail where

import Data.Proxy (Proxy (..))
import GHC.Generics (Generic)
import Haskavel.Auth.Policy (assertApiAccessDeclared)
import Servant.API (DeleteNoContent, NamedRoutes, (:-), (:>))

data UnsafeRoutes mode = UnsafeRoutes
  { leakedEndpoint :: mode :- "admin" :> "danger" :> DeleteNoContent
  }
  deriving stock (Generic)

badWitness :: ()
badWitness = assertApiAccessDeclared (Proxy @(NamedRoutes UnsafeRoutes))
