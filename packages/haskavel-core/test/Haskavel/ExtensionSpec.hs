module Haskavel.ExtensionSpec (spec) where

import Control.Exception (ErrorCall (..), try)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Haskavel.Config (
  ConfigError (..),
  ConfigErrorKind (..),
  configSourceFromList,
  defaultCoreConfig,
  lookupConfigText,
 )
import Haskavel.Core.Lifecycle (registerCleanup, withResourceScope)
import Haskavel.Extension (
  CliCommand (..),
  Extension (..),
  ExtensionError (..),
  MigrationSource (..),
  MountedWai (..),
  acquireExtensions,
  composeExtensions,
  emptyExtension,
  registryCommands,
  registryExtensions,
  registryMigrations,
  registryRoutes,
  validateExtensionConfigs,
 )
import Network.HTTP.Types (status200)
import Network.Wai (Application, responseLBS)
import System.Exit (ExitCode (..))
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)

dummyApp :: Application
dummyApp _req respond =
  respond (responseLBS status200 [] "ok")

mkRoute :: [Text] -> Text -> MountedWai
mkRoute prefix label =
  MountedWai
    { mountPrefix = prefix
    , mountLabel = label
    , mountApp = dummyApp
    }

mkCmd :: Text -> CliCommand
mkCmd name =
  CliCommand
    { cmdName = name
    , cmdSummary = "Summary for " <> name
    , cmdRun = \_ -> pure ExitSuccess
    }

spec :: Spec
spec = describe "Haskavel.Extension" $ do
  it "composes valid extensions in registration order" $ do
    let extA =
          (emptyExtension "alpha")
            { extRoutes = [mkRoute ["admin"] "admin"]
            , extCommands = [mkCmd "alpha:run"]
            , extMigrations = [MigrationDirectory "migrations/alpha"]
            }
        extB =
          (emptyExtension "beta")
            { extRoutes = [mkRoute ["metrics"] "metrics"]
            , extCommands = [mkCmd "beta:run"]
            , extMigrations = [MigrationEmbedded [("0001_init.sql", "SELECT 1;")]]
            }
    case composeExtensions [extA, extB] of
      Left errs -> expectationFailure ("Expected Right, got Left " <> show errs)
      Right reg -> do
        map (.extName) (registryExtensions reg) `shouldBe` ["alpha", "beta"]
        map (.mountPrefix) (registryRoutes reg) `shouldBe` [["admin"], ["metrics"]]
        Map.keys (registryCommands reg) `shouldBe` ["alpha:run", "beta:run"]
        registryMigrations reg
          `shouldBe` [ MigrationDirectory "migrations/alpha"
                     , MigrationEmbedded [("0001_init.sql", "SELECT 1;")]
                     ]

  it "accumulates blank and duplicate extension names" $ do
    let blank = emptyExtension "   "
        dup1 = emptyExtension "dup"
        dup2 = emptyExtension "dup"
    case composeExtensions [blank, dup1, dup2] of
      Right _ -> expectationFailure "Expected Left errors"
      Left errs ->
        errs `shouldBe` [EmptyExtensionName, DuplicateExtensionName "dup"]

  it "rejects invalid, duplicate, and overlapping route prefixes" $ do
    let extA =
          (emptyExtension "alpha")
            { extRoutes =
                [ mkRoute [] "empty"
                , mkRoute ["bad/seg"] "slash"
                , mkRoute [".."] "dotdot"
                , mkRoute ["admin"] "admin"
                ]
            }
        extB =
          (emptyExtension "beta")
            { extRoutes =
                [ mkRoute ["admin"] "admin-dup"
                , mkRoute ["admin", "metrics"] "admin-sub"
                ]
            }
        extC =
          (emptyExtension "gamma")
            { extRoutes =
                [ mkRoute ["reports", "daily"] "reports-daily"
                ]
            }
        extD =
          (emptyExtension "delta")
            { extRoutes =
                [ mkRoute ["reports"] "reports-parent"
                ]
            }
    case composeExtensions [extA, extB, extC, extD] of
      Right _ -> expectationFailure "Expected Left errors"
      Left errs ->
        errs
          `shouldBe` [ InvalidMountPrefix [] "alpha"
                     , InvalidMountPrefix ["bad/seg"] "alpha"
                     , InvalidMountPrefix [".."] "alpha"
                     , DuplicateRoutePrefix ["admin"] "alpha" "beta"
                     , OverlappingRoutePrefix ["admin"] ["admin", "metrics"] "alpha" "beta"
                     , OverlappingRoutePrefix ["reports", "daily"] ["reports"] "gamma" "delta"
                     ]

  it "rejects blank and duplicate CLI command names across extensions" $ do
    let extA =
          (emptyExtension "alpha")
            { extCommands = [mkCmd "", mkCmd "sync:run"]
            }
        extB =
          (emptyExtension "beta")
            { extCommands = [mkCmd "sync:run"]
            }
    case composeExtensions [extA, extB] of
      Right _ -> expectationFailure "Expected Left errors"
      Left errs ->
        errs
          `shouldBe` [ EmptyCommandName "alpha"
                     , DuplicateCommandName "sync:run" "alpha" "beta"
                     ]

  it "accumulates config validation errors across all extensions" $ do
    let extA =
          (emptyExtension "alpha")
            { extConfig = \src ->
                case lookupConfigText "ALPHA_KEY" src of
                  Left e -> Left [e]
                  Right _ -> Right ()
            }
        extB =
          (emptyExtension "beta")
            { extConfig = \src ->
                case lookupConfigText "BETA_KEY" src of
                  Left e -> Left [e]
                  Right _ -> Right ()
            }
    case composeExtensions [extA, extB] of
      Left errs -> expectationFailure ("Unexpected composition error: " <> show errs)
      Right reg -> do
        case validateExtensionConfigs reg (configSourceFromList []) of
          Right () -> expectationFailure "Expected Left config errors"
          Left cfgErrs -> do
            map (.errKind) cfgErrs `shouldBe` [MissingEnvVar, MissingEnvVar]
            map (.errKey) cfgErrs `shouldBe` ["ALPHA_KEY", "BETA_KEY"]
        validateExtensionConfigs reg (configSourceFromList [("ALPHA_KEY", "ok"), ("BETA_KEY", "ok")])
          `shouldBe` Right ()

  it "runs acquireExtensions cleanups in strict LIFO order on normal exit" $ do
    events <- newIORef ([] :: [Text])
    let record label = modifyIORef' events (<> [label])
        extA =
          (emptyExtension "alpha")
            { extAcquire = \_cfg scope -> do
                record "acquire:alpha"
                registerCleanup scope "alpha" (record "release:alpha")
            }
        extB =
          (emptyExtension "beta")
            { extAcquire = \_cfg scope -> do
                record "acquire:beta"
                registerCleanup scope "beta" (record "release:beta")
            }
    case composeExtensions [extA, extB] of
      Left errs -> expectationFailure ("Unexpected composition error: " <> show errs)
      Right reg -> do
        withResourceScope $ \scope ->
          acquireExtensions reg defaultCoreConfig scope
        readIORef events
          >>= (`shouldBe` ["acquire:alpha", "acquire:beta", "release:beta", "release:alpha"])

  it "runs earlier extension cleanups in LIFO order when a later extension throws" $ do
    events <- newIORef ([] :: [Text])
    let record label = modifyIORef' events (<> [label])
        extA =
          (emptyExtension "alpha")
            { extAcquire = \_cfg scope -> do
                record "acquire:alpha"
                registerCleanup scope "alpha" (record "release:alpha")
            }
        extB =
          (emptyExtension "beta")
            { extAcquire = \_cfg scope -> do
                record "acquire:beta"
                registerCleanup scope "beta" (record "release:beta")
            }
        extC =
          (emptyExtension "gamma")
            { extAcquire = \_cfg _scope -> do
                record "acquire:gamma"
                error "boom"
            }
    case composeExtensions [extA, extB, extC] of
      Left errs -> expectationFailure ("Unexpected composition error: " <> show errs)
      Right reg -> do
        result <-
          try @ErrorCall $
            withResourceScope $ \scope ->
              acquireExtensions reg defaultCoreConfig scope
        case result of
          Right () -> expectationFailure "Expected ErrorCall from gamma"
          Left _ -> pure ()
        readIORef events
          >>= ( `shouldBe`
                  [ "acquire:alpha"
                  , "acquire:beta"
                  , "acquire:gamma"
                  , "release:beta"
                  , "release:alpha"
                  ]
              )
