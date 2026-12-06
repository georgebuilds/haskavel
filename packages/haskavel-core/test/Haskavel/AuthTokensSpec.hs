module Haskavel.AuthTokensSpec (spec) where

import Data.Char (isAsciiLower, isDigit)
import Data.Text qualified as T
import Haskavel.Auth (Principal (..), anonymousPrincipal, hasRole, isAuthenticated)
import Haskavel.Auth.Tokens (
  TokenHash (..),
  exposeOpaqueToken,
  generateOpaqueToken,
  hashOpaqueToken,
  hashTokenSha256,
  verifyTokenHash,
 )
import Test.Hspec (Spec, describe, it, shouldBe, shouldNotBe, shouldSatisfy)

spec :: Spec
spec = describe "Haskavel.Auth & Haskavel.Auth.Tokens (S2.1-04, S2.1-05)" $ do
  it
    "generates 32-byte CSPRNG tokens, hashes to 64-char SHA-256 hex, redacts Show, and compares in constant time"
    $ do
      t1 <- generateOpaqueToken
      t2 <- generateOpaqueToken
      t1 `shouldNotBe` t2
      show t1 `shouldBe` "<REDACTED:OpaqueToken>"

      -- 32 bytes base64url unpadded = 43 characters
      T.length (exposeOpaqueToken t1) `shouldBe` 43

      let h1 = hashOpaqueToken t1
          h2 = hashOpaqueToken t2
      T.length h1.unTokenHash `shouldBe` 64
      h1.unTokenHash `shouldSatisfy` T.all (\c -> isDigit c || (isAsciiLower c && c <= 'f'))
      h1 `shouldNotBe` h2
      h1 `shouldBe` hashTokenSha256 (exposeOpaqueToken t1)
      h1.unTokenHash `shouldNotBe` exposeOpaqueToken t1

      verifyTokenHash h1 (hashOpaqueToken t1) `shouldBe` True
      verifyTokenHash h1 h2 `shouldBe` False
      verifyTokenHash (TokenHash "") (TokenHash "") `shouldBe` False

  it "redacts principalSessionId in Principal Show and evaluates isAuthenticated/hasRole" $ do
    isAuthenticated anonymousPrincipal `shouldBe` False
    hasRole "author" anonymousPrincipal `shouldBe` False
    let authed =
          Principal
            { principalId = "42"
            , principalAccountId = Just 42
            , principalEmail = Just "ada@example.test"
            , principalDisplayName = Just "Ada"
            , principalRoles = ["editor"]
            , principalEmailVerified = True
            , principalSessionId = Just "raw-session-secret-123"
            }
    isAuthenticated authed `shouldBe` True
    hasRole "editor" authed `shouldBe` True
    hasRole "admin" authed `shouldBe` False
    let rendered = show authed
    rendered `shouldSatisfy` (not . T.isInfixOf "raw-session-secret-123" . T.pack)
    rendered `shouldSatisfy` (T.isInfixOf "<REDACTED>" . T.pack)
