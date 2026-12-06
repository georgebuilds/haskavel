{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeOperators #-}

module MissingHasContract (brokenInventory) where

import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Haskavel.Inertia (InertiaGet)
import Haskavel.Routing (RouteMeta, routeInventory)
import Servant.API ((:>))

newtype BrokenProps = BrokenProps
  { brokenTitle :: Text
  }
  deriving stock (Eq, Show)

type BrokenApi = "broken" :> InertiaGet "Posts/Broken" BrokenProps

-- Intentional compile failure: BrokenProps lacks a HasContract instance.
brokenInventory :: [RouteMeta]
brokenInventory = routeInventory (Proxy @BrokenApi)
