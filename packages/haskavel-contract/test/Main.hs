module Main (main) where

import Data.Aeson (FromJSON, ToJSON, Value (Number), eitherDecode)
import Data.Aeson.Types (parseEither)
import Data.ByteString.Lazy.Char8 qualified as LBS8
import Data.List (isInfixOf)
import Data.Text (Text)
import Haskavel.Contract (
  HasContract (..),
  Patch (..),
  ValueContract (..),
  ViaContract (..),
  decodeContract,
  encodeContract,
  escapeJsonForScriptTag,
  objectContract,
  patchField,
  reqField,
  safeIntContract,
  textContract,
 )
import Haskavel.Contract.Validation (
  Validation (..),
  firstFieldErrors,
  minLength,
  requireNonBlank,
  validatePatch,
 )
import System.Exit (exitFailure)

data NotePatchPayload = NotePatchPayload
  { title :: !Text
  , body :: !(Patch Text)
  }
  deriving stock (Eq, Show)
  deriving (ToJSON, FromJSON) via (ViaContract NotePatchPayload)

instance HasContract NotePatchPayload where
  contract =
    objectContract
      "NotePatchPayload"
      ( NotePatchPayload
          <$> reqField "title" (.title) textContract
          <*> patchField "body" (.body) textContract
      )

assertEq :: (Eq a, Show a) => String -> a -> a -> IO ()
assertEq label expected actual
  | expected == actual = pure ()
  | otherwise = do
      putStrLn ("FAIL [" <> label <> "]: expected " <> show expected <> ", got " <> show actual)
      exitFailure

assertTrue :: String -> Bool -> IO ()
assertTrue label cond
  | cond = pure ()
  | otherwise = do
      putStrLn ("FAIL [" <> label <> "]")
      exitFailure

main :: IO ()
main = do
  -- 1. ViaContract + 3-state Patch round-trip
  let sampleKeep = NotePatchPayload {title = "Hello", body = Keep}
      sampleClear = NotePatchPayload {title = "Hello", body = Clear}
      sampleSet = NotePatchPayload {title = "Hello", body = Set "Updated"}
  assertEq "Patch Keep" (Right sampleKeep) (decodeContract (encodeContract sampleKeep))
  assertEq "Patch Clear" (Right sampleClear) (decodeContract (encodeContract sampleClear))
  assertEq "Patch Set" (Right sampleSet) (decodeContract (encodeContract sampleSet))

  -- 2. Pure Validation accumulation
  let vFail =
        (,)
          <$> requireNonBlank "title" "   "
          <*> validatePatch "body" (minLength "body" 5) (Set "abc")
  case vFail of
    VFailure errs -> do
      let projected = firstFieldErrors errs
      assertEq "Error count" 2 (length projected)
    VSuccess ok -> do
      putStrLn ("FAIL [validation]: expected VFailure, got " <> show ok)
      exitFailure

  -- 3. escapeJsonForScriptTag XSS, chunking, non-separator 0xE2 UTF-8, & Unicode line separator escaping
  let dangerous =
        NotePatchPayload
          { title = "</script><img src=x onerror=alert(1)>&\x2028\x2029€42"
          , body = Set "a < b && c > d"
          }
      escaped = escapeJsonForScriptTag (encodeContract dangerous)
      escapedStr = LBS8.unpack escaped
  assertTrue "No raw <" ('<' `notElem` escapedStr)
  assertTrue "No raw >" ('>' `notElem` escapedStr)
  assertTrue "No raw &" ('&' `notElem` escapedStr)
  assertTrue "Contains \\u003c" ("\\u003c" `isInfixOf` escapedStr)
  assertTrue "Contains \\u003e" ("\\u003e" `isInfixOf` escapedStr)
  assertTrue "Contains \\u0026" ("\\u0026" `isInfixOf` escapedStr)
  assertTrue "Contains \\u2028" ("\\u2028" `isInfixOf` escapedStr)
  assertTrue "Contains \\u2029" ("\\u2029" `isInfixOf` escapedStr)
  assertEq "Escaped JSON round-trips verbatim" (Right dangerous) (eitherDecode escaped)

  -- 4. safeIntContract enforces JS safe integer and platform Int bounds
  assertEq "safeIntContract accepts 42" (Right 42) (parseEither safeIntContract.vcDecode (Number 42))
  assertTrue
    "safeIntContract rejects > 2^53-1"
    (either (const True) (const False) (parseEither safeIntContract.vcDecode (Number 9007199254740992)))
  assertTrue
    "safeIntContract rejects < -(2^53-1)"
    ( either
        (const True)
        (const False)
        (parseEither safeIntContract.vcDecode (Number (-9007199254740992)))
    )

  putStrLn "haskavel-contract-test: OK"
