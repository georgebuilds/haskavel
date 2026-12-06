{-# LANGUAGE OverloadedStrings #-}

module ValidationNoMonadFail where

import Data.Text (Text)
import Haskavel.Validation (FieldErrors, Validation, requireNonBlank)

-- Intentionally fails GHC compilation: Validation e intentionally does not define a Monad instance.
brokenMonadicValidation :: Text -> Text -> Validation FieldErrors (Text, Text)
brokenMonadicValidation rawA rawB = do
  a <- requireNonBlank "a" rawA
  b <- requireNonBlank "b" rawB
  pure (a, b)
