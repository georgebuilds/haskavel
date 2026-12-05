---
description: Package reusable functionality as a Laravel.Extension value that contributes mounted WAI routes, CLI commands, configuration validation, migration sources, and LIFO-scoped resources, then test and register it without global state.
---

# Package a reusable extension

Laravel packages hook into an application through service providers that run at boot and register bindings, routes, and commands. Laravel Haskell's equivalent is an `Extension`: an immutable record of everything a package contributes. The application lists its extensions, the framework validates them together, and nothing is registered behind your back.

This recipe builds a small `build-info` extension that exposes a JSON endpoint, a CLI command, and an environment check, then registers and tests it.

## What an extension can contribute

```haskell
-- packages/laravel-hs-core/src/Laravel/Extension.hs
data Extension = Extension
  { extName :: !Text
  , extRoutes :: ![MountedWai]
  , extCommands :: ![CliCommand]
  , extConfig :: !ExtensionConfig                    -- ConfigSource -> Either [ConfigError] ()
  , extMigrations :: ![MigrationSource]
  , extAcquire :: !(CoreConfig -> ResourceScope -> IO ())
  }
```

| Field | Used by | Effect |
| --- | --- | --- |
| `extRoutes` | `Application` through `mountSubApp` | Mounts WAI applications under URL prefixes. They appear in `route:list` with the `wai:mount` surface and are excluded from generated TypeScript helpers. |
| `extCommands` | `exe:starter-cli` through `registerExtensionCommands` | Adds CLI commands that `laravel-hs list` shows with scope `extension`. |
| `extConfig` | `decodeStarterConfig` through `validateExtensionConfigs` | Validates environment keys in the same single pass as the core configuration. |
| `extMigrations` | `registryMigrations` | Contributes `MigrationDirectory` paths or `MigrationEmbedded` SQL to the migration runner. |
| `extAcquire` | `acquireExtensions` at startup and on dev rebuilds | Acquires resources inside the application's `ResourceScope`. |

Start from `emptyExtension "name"`, which fills every field with a harmless default, and override only what you need.

## 1. Write the extension

```haskell
-- starter/app/Extensions/BuildInfo.hs (example module)
module Extensions.BuildInfo (
  BuildInfo (..),
  buildInfoExtension,
) where

import Data.Aeson (encode, object, (.=))
import Data.Text (Text)
import Data.Text.IO qualified as TIO
import Laravel.Config (
  ConfigError (..),
  ConfigErrorKind (ExtensionConfigError),
  ConfigSource (..),
 )
import Laravel.Core.Lifecycle (registerCleanup)
import Laravel.Extension (CliCommand (..), Extension (..), emptyExtension)
import Laravel.Routing (mountWai)
import Network.HTTP.Types (hContentType, status200)
import Network.Wai qualified as Wai
import System.Exit (ExitCode (ExitSuccess))
import System.IO (hPutStrLn, stderr)

data BuildInfo = BuildInfo
  { version :: !Text
  , commit :: !Text
  }

buildInfoExtension :: BuildInfo -> Extension
buildInfoExtension info =
  (emptyExtension "build-info")
    { extRoutes = [mountWai ["internal", "build-info"] "build-info" (buildInfoApp info)]
    , extCommands =
        [ CliCommand
            { cmdName = "build:info"
            , cmdSummary = "Print the deployed version and commit"
            , cmdRun = \_args -> do
                TIO.putStrLn (info.version <> " (" <> info.commit <> ")")
                pure ExitSuccess
            }
        ]
    , extConfig = validateChannel
    , extAcquire = \_coreConfig scope ->
        registerCleanup scope "build-info.shutdown" (hPutStrLn stderr "build-info: released")
    }

buildInfoApp :: BuildInfo -> Wai.Application
buildInfoApp info _request respond =
  respond $
    Wai.responseLBS
      status200
      [(hContentType, "application/json; charset=utf-8")]
      (encode (object ["version" .= info.version, "commit" .= info.commit]))

validateChannel :: ConfigSource -> Either [ConfigError] ()
validateChannel src =
  case src.lookupConfigKey "BUILD_CHANNEL" of
    Nothing -> Right ()                                  -- optional key
    Just (kind, raw)
      | raw `elem` ["stable", "beta"] -> Right ()
      | otherwise ->
          Left
            [ ConfigError
                { errKind = ExtensionConfigError
                , errKey = "BUILD_CHANNEL"
                , errSource = kind
                , errExpected = "stable | beta"
                , errMessage = "Unknown BUILD_CHANNEL value: " <> raw
                , errRedacted = False
                }
            ]
```

A few design points:

- **Configuration arrives as an argument.** `buildInfoExtension` takes a `BuildInfo` value, just as `s3Extension` takes an `S3Config`. `extConfig` validates the environment so misconfiguration fails at startup with every other error, but it does not return a value. Keep the extension's runtime inputs explicit.
- **Validation accumulates.** Return every problem you find in the list. The application prints all errors from all extensions and the core config together, then exits `2`.
- **For typed readers, reuse `EnvReader`.** `runEnvReader src (defPositiveInt "BUILD_CACHE_SECONDS" 60)` gives you the same parsing and error format as the core keys.
- **Mount prefixes are path segments.** `mountWai ["internal", "build-info"]` matches `/internal/build-info` and everything below it. The mounted application sees the remaining path, with the prefix stripped from both `pathInfo` and `rawPathInfo`, and the query string preserved.

## 2. Register it

Extensions are listed in one place in the starter's composition root:

```haskell
-- starter/app/Application.hs
starterExtensionList :: [Extension]
starterExtensionList =
  [ buildInfoExtension BuildInfo {version = "0.1.0.0", commit = "local"}
  ]
```

That single list feeds every consumer:

- `starterRegistry = composeExtensions starterExtensionList` validates names, prefixes, and command names.
- `decodeStarterConfig` runs each `extConfig` alongside `decodeCoreConfig`.
- `acquireStarterAppEnv` calls `acquireExtensions` after the core resources exist.
- `buildWaiApplication` mounts every `extRoutes` entry and checks it against the Servant routes.
- `starter/cmd/CliMain.hs` calls `registerExtensionCommands starterExtensionList`, so `laravel-hs build:info` works without further wiring.

The real starter uses CPP to add `s3Extension` only when the `with-s3` flag is on. Follow that pattern for extensions that bring heavy dependencies.

## 3. Understand validation rules

`composeExtensions` checks every extension in registration order and returns **all** problems at once:

| Error | Cause |
| --- | --- |
| `EmptyExtensionName` | `extName` is blank after trimming |
| `DuplicateExtensionName name` | Two extensions share a name |
| `InvalidMountPrefix prefix owner` | A prefix is empty, or a segment is empty, `.`, `..`, or contains `/` |
| `DuplicateRoutePrefix prefix first second` | Two extensions mount the same prefix |
| `OverlappingRoutePrefix a b first second` | One prefix is a prefix of another, such as `["internal"]` and `["internal", "build-info"]` |
| `EmptyCommandName owner` | A command name is blank |
| `DuplicateCommandName name first second` | Two extensions register the same command |

At server startup, `validateMountedPrefixes` additionally rejects mounts that collide with declared Servant routes, so an extension cannot shadow `/posts` by accident.

## 4. Understand resource lifetime

`acquireExtensions` runs each `extAcquire` hook in registration order inside the application's `ResourceScope`. Cleanup runs in strict reverse order:

```text
startup:   core.logger.flush → core.db-pool → core.session-store → core.shutdown-handle → build-info hook
shutdown:  build-info.shutdown → core.shutdown-handle → core.session-store → core.db-pool → core.logger.flush
```

Because core resources are acquired first, an extension's cleanup always runs while the database pool is still open. If a later hook throws during startup, every cleanup already registered still runs. Use `acquireInScope scope label acquire release` for resources that need a release action, and `registerCleanup` for plain finalizers.

During `laravel-hs dev`, a configuration or schema change triggers a drained rebuild that releases the old scope and acquires a new one. Write hooks so they can run more than once per process.

::: tip Sharing state between a hook and a route
`extAcquire` returns `()`, so anything it creates is not visible to your routes unless they share a reference. If a route needs live state, create the `TVar` or `IORef` before building the extension and close over it in both places. Keep the extension constructor explicit about that dependency rather than reaching for global state.
:::

## 5. Test it in isolation

Extensions are plain values, so tests do not need a server or a database:

```haskell
import Laravel.Config (configSourceFromList)
import Laravel.Core.App (validateExtensionConfigs)
import Laravel.Extension (composeExtensions, registryCommands)
import Data.Map.Strict qualified as Map

spec :: Spec
spec = describe "Extensions.BuildInfo" $ do
  let ext = buildInfoExtension BuildInfo {version = "1.2.3", commit = "abc123"}

  it "composes and registers its command" $
    case composeExtensions [ext] of
      Left errs -> expectationFailure (show errs)
      Right reg -> Map.keys (registryCommands reg) `shouldBe` ["build:info"]

  it "rejects an unknown BUILD_CHANNEL" $
    case composeExtensions [ext] of
      Left errs -> expectationFailure (show errs)
      Right reg ->
        validateExtensionConfigs reg (configSourceFromList [("BUILD_CHANNEL", "nightly")])
          `shouldSatisfy` either (const True) (const False)

  it "rejects a second extension that mounts the same prefix" $
    composeExtensions [ext, (emptyExtension "other") {extRoutes = ext.extRoutes}]
      `shouldSatisfy` either (const True) (const False)
```

The core package's `Laravel.ExtensionSpec` covers the framework side of these rules, including LIFO cleanup on normal exit and when a later hook throws.

## 6. Move it into its own package

When a second application wants the extension, move it into a Cabal package under `packages/`:

```text
packages/laravel-hs-ext-build-info/
  laravel-hs-ext-build-info.cabal   -- license: MIT, depends on laravel-hs-core, wai, http-types, aeson, text
  LICENSE
  src/Laravel/Ext/BuildInfo.hs
  test/Main.hs
```

Then decide which project file lists it:

- **Lightweight dependencies:** add it to `packages:` in `cabal.project` and to the root `hie.yaml`.
- **Heavy or cloud dependencies:** follow `laravel-hs-driver-s3`. Keep it out of `cabal.project`, add it to `cabal.project.drivers`, gate the application's dependency behind a manual Cabal flag, and run `scripts/audit-plan.py` on both plans.

Either way, run `cabal check` in the package directory and `python3 scripts/audit-plan.py --plan dist-newstyle/cache/plan.json` from the root before you open a pull request.

## Related pages

- [Packages and extensions](/guide/packages-and-extensions) covers the root workspace commands and the driver overlay.
- [Configuration and lifecycle](/guide/configuration-and-lifecycle) explains `ResourceScope`, `EnvReader`, and startup ordering.
- [laravel-hs CLI](/reference/cli) shows how extension commands are listed and delegated.
