module Main (main) where

import Haskavel.Driver.RedisSpec (spec)
import Test.Hspec (hspec)

main :: IO ()
main = hspec spec
