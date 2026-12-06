module Main (main) where

import Haskavel.OAuthSpec qualified as OAuthSpec
import Test.Hspec (hspec)

main :: IO ()
main = hspec OAuthSpec.spec
