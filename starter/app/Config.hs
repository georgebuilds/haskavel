{-# LANGUAGE CPP #-}

module Config (
  compiledWithS3Driver,
  compiledWithSmtpDriver,
  compiledWithRedisDriver,
  compiledWithOAuthDriver,
  StarterViteConfig (..),
  StorageDriverMode (..),
  StorageConfig (..),
  defaultStorageConfig,
  storageConfigToUploadPolicy,
  StarterConfig (..),
  starterViteToViteConfig,
  resolveStarterAssetVersion,
  decodeStarterConfig,
  loadStarterConfig,
  loadStarterConfigOrExit,
) where

import Data.Int (Int64)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Haskavel.Config (
  AppEnvMode (..),
  AuthConfig (..),
  CacheConfig (..),
  CacheDriverMode (..),
  ConfigError (..),
  ConfigErrorKind (..),
  ConfigSource (..),
  ConfigSourceKind (..),
  CoreConfig (..),
  EnvReader (..),
  MailConfig (..),
  MailDriverMode (..),
  RateLimitConfig (..),
  RateLimitDriverMode (..),
  SessionDriver (..),
  decodeCoreConfig,
  defBool,
  defPositiveInt,
  defText,
  loadConfigSource,
  renderConfigErrors,
  runEnvReader,
 )
import Haskavel.Core.App (validateExtensionConfigs)
import Haskavel.Extension (ExtensionRegistry)
import Haskavel.Storage.Upload (UploadPolicy (..), defaultAttachmentUploadPolicy)
import Haskavel.Views.Vite (
  ViteConfig (..),
  ViteManifest,
  ViteMode (..),
  assetVersionFromManifest,
 )
import System.Exit (ExitCode (ExitFailure), exitWith)
import System.IO (hFlush, stderr)
import Text.Read (readMaybe)

compiledWithS3Driver :: Bool
#ifdef WITH_S3_DRIVER
compiledWithS3Driver = True
#else
compiledWithS3Driver = False
#endif

compiledWithSmtpDriver :: Bool
#ifdef WITH_SMTP_DRIVER
compiledWithSmtpDriver = True
#else
compiledWithSmtpDriver = False
#endif

compiledWithRedisDriver :: Bool
#ifdef WITH_REDIS_DRIVER
compiledWithRedisDriver = True
#else
compiledWithRedisDriver = False
#endif

compiledWithOAuthDriver :: Bool
#ifdef WITH_OAUTH_DRIVER
compiledWithOAuthDriver = True
#else
compiledWithOAuthDriver = False
#endif

data StarterViteConfig = StarterViteConfig
  { viteDevServerUrl :: !(Maybe Text)
  , viteManifestPath :: !FilePath
  , viteBuildDir :: !FilePath
  }
  deriving stock (Eq, Show)

data StorageDriverMode
  = StorageDriverLocal
  | StorageDriverS3
  deriving stock (Eq, Show)

data StorageConfig = StorageConfig
  { storageDriver :: !StorageDriverMode
  , localRoot :: !FilePath
  , maxFileBytes :: !Int64
  , maxRequestBytes :: !Int64
  }
  deriving stock (Eq, Show)

defaultStorageConfig :: StorageConfig
defaultStorageConfig =
  StorageConfig
    { storageDriver = StorageDriverLocal
    , localRoot = "storage/app"
    , maxFileBytes = 5 * 1024 * 1024
    , maxRequestBytes = 10 * 1024 * 1024
    }

storageConfigToUploadPolicy :: StorageConfig -> UploadPolicy
storageConfigToUploadPolicy sc =
  defaultAttachmentUploadPolicy
    { maxFileSizeBytes = sc.maxFileBytes
    , maxRequestEnvelope = sc.maxRequestBytes
    }

data StarterConfig = StarterConfig
  { core :: !CoreConfig
  , supportEmail :: !Text
  , postsPerPage :: !Int
  , storage :: !StorageConfig
  , vite :: !StarterViteConfig
  , devRuntimeTemplates :: !Bool
  , explicitAssetVersion :: !(Maybe Text)
  , shutdownReadinessGraceMs :: !Int
  }
  deriving stock (Show)

starterViteToViteConfig :: StarterViteConfig -> ViteConfig
starterViteToViteConfig sv =
  ViteConfig
    { viteMode =
        case sv.viteDevServerUrl of
          Just origin -> ViteDev origin
          Nothing -> ViteProd sv.viteManifestPath
    , viteBuildDir = sv.viteBuildDir
    , vitePublicBase = "/build"
    , viteEntry = "resources/js/app.ts"
    }

{- | Deterministic 3-step asset version precedence rule:
  1. Explicit ASSET_VERSION environment override (when not a default sentinel).
  2. Production Vite manifest SHA-256 token ("vite-" <> 16 hex chars).
  3. Development sentinel ("dev").
-}
resolveStarterAssetVersion :: Maybe Text -> ViteConfig -> Maybe ViteManifest -> Text
resolveStarterAssetVersion mExplicit viteCfg mManifest =
  case mExplicit of
    Just override -> override
    Nothing ->
      case (viteCfg.viteMode, mManifest) of
        (ViteProd _, Just manifest) -> assetVersionFromManifest manifest
        (ViteDev _, _) -> "dev"
        (ViteProd _, Nothing) -> "v1"

decodeStarterViteConfig :: AppEnvMode -> EnvReader StarterViteConfig
decodeStarterViteConfig mode =
  StarterViteConfig
    <$> decodeViteDevServerUrl mode
    <*> (T.unpack <$> defText "VITE_MANIFEST_PATH" "public/build/manifest.json")
    <*> (T.unpack <$> defText "VITE_BUILD_DIR" "public/build")

decodeStorageLocalRoot :: EnvReader FilePath
decodeStorageLocalRoot = EnvReader $ \src ->
  case src.lookupConfigKey "STORAGE_LOCAL_ROOT" of
    Nothing -> Right defaultStorageConfig.localRoot
    Just (kind, raw) ->
      let trimmed = T.strip raw
       in if T.null trimmed || T.any (== '\0') raw
            then
              Left
                [ ConfigError
                    { errKind = InvalidEnvValue
                    , errKey = "STORAGE_LOCAL_ROOT"
                    , errSource = kind
                    , errExpected = "non-blank filesystem path without NUL bytes"
                    , errMessage = "Invalid STORAGE_LOCAL_ROOT value"
                    , errRedacted = False
                    }
                ]
            else Right (T.unpack trimmed)

readBoundedStarterIntegral :: forall a. (Bounded a, Integral a) => Text -> Maybe a
readBoundedStarterIntegral raw = do
  n <- readMaybe @Integer (T.unpack (T.strip raw))
  if n >= toInteger (minBound @a) && n <= toInteger (maxBound @a)
    then Just (fromIntegral n)
    else Nothing

decodePositiveInt64 :: Text -> Int64 -> EnvReader Int64
decodePositiveInt64 keyName defVal = EnvReader $ \src ->
  case src.lookupConfigKey keyName of
    Nothing -> Right defVal
    Just (kind, raw) ->
      let trimmed = T.strip raw
       in case readBoundedStarterIntegral @Int64 trimmed of
            Just n | n > 0 -> Right n
            _ ->
              Left
                [ ConfigError
                    { errKind = InvalidEnvValue
                    , errKey = keyName
                    , errSource = kind
                    , errExpected = "positive 64-bit integer (> 0)"
                    , errMessage = "Invalid " <> keyName <> ": " <> T.pack (show trimmed)
                    , errRedacted = False
                    }
                ]

decodeStorageDriver :: EnvReader StorageDriverMode
decodeStorageDriver = EnvReader $ \src ->
  case src.lookupConfigKey "STORAGE_DRIVER" of
    Nothing -> Right StorageDriverLocal
    Just (kind, raw) ->
      case T.toLower (T.strip raw) of
        "local" -> Right StorageDriverLocal
        "s3" -> Right StorageDriverS3
        other ->
          Left
            [ ConfigError
                { errKind = InvalidEnvValue
                , errKey = "STORAGE_DRIVER"
                , errSource = kind
                , errExpected = "local | s3"
                , errMessage = "Unknown STORAGE_DRIVER value: " <> T.pack (show other)
                , errRedacted = False
                }
            ]

decodeStorageConfig :: EnvReader StorageConfig
decodeStorageConfig = EnvReader $ \src ->
  let rDriver = runEnvReader src decodeStorageDriver
      rRoot = runEnvReader src decodeStorageLocalRoot
      rMaxFile = runEnvReader src (decodePositiveInt64 "UPLOAD_MAX_FILE_BYTES" defaultStorageConfig.maxFileBytes)
      rMaxReq =
        runEnvReader
          src
          (decodePositiveInt64 "UPLOAD_MAX_REQUEST_BYTES" defaultStorageConfig.maxRequestBytes)
   in case (rDriver, rRoot, rMaxFile, rMaxReq) of
        (Right drv, Right rootDir, Right maxFile, Right maxReq)
          | maxReq < maxFile ->
              let srcKind = maybe SourceProcessEnv fst (src.lookupConfigKey "UPLOAD_MAX_REQUEST_BYTES")
               in Left
                    [ ConfigError
                        { errKind = InvalidEnvValue
                        , errKey = "UPLOAD_MAX_REQUEST_BYTES"
                        , errSource = srcKind
                        , errExpected = "positive integer >= UPLOAD_MAX_FILE_BYTES"
                        , errMessage =
                            "UPLOAD_MAX_REQUEST_BYTES ("
                              <> T.pack (show maxReq)
                              <> ") must be >= UPLOAD_MAX_FILE_BYTES ("
                              <> T.pack (show maxFile)
                              <> ")"
                        , errRedacted = False
                        }
                    ]
          | otherwise ->
              Right
                StorageConfig
                  { storageDriver = drv
                  , localRoot = rootDir
                  , maxFileBytes = maxFile
                  , maxRequestBytes = maxReq
                  }
        _ ->
          Left
            ( either id (const []) rDriver
                <> either id (const []) rRoot
                <> either id (const []) rMaxFile
                <> either id (const []) rMaxReq
            )

decodeViteDevServerUrl :: AppEnvMode -> EnvReader (Maybe Text)
decodeViteDevServerUrl mode = EnvReader $ \src ->
  case src.lookupConfigKey "VITE_DEV_SERVER_URL" of
    Nothing ->
      case mode of
        Production -> Right Nothing
        _ -> Right (Just "http://127.0.0.1:5173")
    Just (kind, raw) ->
      let trimmed = T.strip raw
       in if T.null trimmed
            then Right Nothing
            else
              if mode == Production
                then
                  Left
                    [ ConfigError
                        { errKind = UnsafeProductionDefault
                        , errKey = "VITE_DEV_SERVER_URL"
                        , errSource = kind
                        , errExpected = "unset or empty in Production (use built Vite manifest)"
                        , errMessage = "VITE_DEV_SERVER_URL must not be enabled in Production"
                        , errRedacted = False
                        }
                    ]
                else
                  if "http://" `T.isPrefixOf` trimmed || "https://" `T.isPrefixOf` trimmed
                    then Right (Just (T.dropWhileEnd (== '/') trimmed))
                    else
                      Left
                        [ ConfigError
                            { errKind = InvalidEnvValue
                            , errKey = "VITE_DEV_SERVER_URL"
                            , errSource = kind
                            , errExpected = "http:// or https:// Vite dev server origin"
                            , errMessage = "Invalid VITE_DEV_SERVER_URL: " <> T.pack (show trimmed)
                            , errRedacted = False
                            }
                        ]

decodeDevRuntimeTemplates :: AppEnvMode -> EnvReader Bool
decodeDevRuntimeTemplates mode = EnvReader $ \src ->
  case runEnvReader src (defBool "DEV_RUNTIME_TEMPLATES" False) of
    Left errs -> Left errs
    Right enabled ->
      if enabled && mode == Production
        then
          let srcKind = maybe SourceProcessEnv fst (src.lookupConfigKey "DEV_RUNTIME_TEMPLATES")
           in Left
                [ ConfigError
                    { errKind = UnsafeProductionDefault
                    , errKey = "DEV_RUNTIME_TEMPLATES"
                    , errSource = srcKind
                    , errExpected = "0 or false in Production"
                    , errMessage = "DEV_RUNTIME_TEMPLATES must not be enabled in Production"
                    , errRedacted = False
                    }
                ]
        else Right enabled

decodeExplicitAssetVersion :: EnvReader (Maybe Text)
decodeExplicitAssetVersion = EnvReader $ \src ->
  case src.lookupConfigKey "ASSET_VERSION" of
    Nothing -> Right Nothing
    Just (_, raw) ->
      let trimmed = T.strip raw
       in if T.null trimmed || trimmed == "dev" || trimmed == "v1"
            then Right Nothing
            else Right (Just trimmed)

decodeShutdownReadinessGraceMs :: EnvReader Int
decodeShutdownReadinessGraceMs = EnvReader $ \src ->
  case src.lookupConfigKey "SHUTDOWN_READINESS_GRACE_MS" of
    Nothing -> Right 0
    Just (kind, raw) ->
      let trimmed = T.strip raw
       in if T.null trimmed
            then Right 0
            else case readBoundedStarterIntegral @Int trimmed of
              Just ms | ms >= 0 -> Right ms
              _ ->
                Left
                  [ ConfigError
                      { errKind = InvalidEnvValue
                      , errKey = "SHUTDOWN_READINESS_GRACE_MS"
                      , errSource = kind
                      , errExpected = "non-negative integer milliseconds (>= 0)"
                      , errMessage = "Invalid SHUTDOWN_READINESS_GRACE_MS: " <> T.pack (show trimmed)
                      , errRedacted = False
                      }
                  ]

decodeStarterConfig :: ExtensionRegistry -> ConfigSource -> Either [ConfigError] StarterConfig
decodeStarterConfig exts src =
  let coreResult = runEnvReader src decodeCoreConfig
      effectiveMode = either (const Development) (.appEnv) coreResult
      restResult =
        runEnvReader src $
          ( \sup perPage stCfg viteCfg devRt expVer graceMs -> (sup, perPage, stCfg, viteCfg, devRt, expVer, graceMs)
          )
            <$> defText "SUPPORT_EMAIL" "support@example.test"
            <*> defPositiveInt "POSTS_PER_PAGE" 20
            <*> decodeStorageConfig
            <*> decodeStarterViteConfig effectiveMode
            <*> decodeDevRuntimeTemplates effectiveMode
            <*> decodeExplicitAssetVersion
            <*> decodeShutdownReadinessGraceMs
      driverGuardErrs =
        let s3Guard =
              case restResult of
                Right (_, _, stCfg, _, _, _, _)
                  | stCfg.storageDriver == StorageDriverS3 && not compiledWithS3Driver ->
                      let srcKind = maybe SourceProcessEnv fst (src.lookupConfigKey "STORAGE_DRIVER")
                       in [ ConfigError
                              { errKind = ExtensionConfigError
                              , errKey = "STORAGE_DRIVER"
                              , errSource = srcKind
                              , errExpected = "binary compiled with +with-s3 via cabal.project.drivers"
                              , errMessage =
                                  "STORAGE_DRIVER=s3 requires a binary compiled with haskavel-driver-s3 (build with --project-file=cabal.project.drivers and +with-s3)"
                              , errRedacted = False
                              }
                          ]
                _ -> []
            smtpGuard =
              case coreResult of
                Right coreCfg
                  | coreCfg.mail.mailDriver == MailExternal "smtp" && not compiledWithSmtpDriver ->
                      let srcKind = maybe SourceProcessEnv fst (src.lookupConfigKey "MAIL_DRIVER")
                       in [ ConfigError
                              { errKind = ExtensionConfigError
                              , errKey = "MAIL_DRIVER"
                              , errSource = srcKind
                              , errExpected = "binary compiled with +with-smtp via cabal.project.drivers"
                              , errMessage =
                                  "MAIL_DRIVER=smtp requires a binary compiled with haskavel-driver-smtp (build with --project-file=cabal.project.drivers and +with-smtp)"
                              , errRedacted = False
                              }
                          ]
                _ -> []
            redisGuard =
              case coreResult of
                Right coreCfg
                  | not compiledWithRedisDriver ->
                      let mkRedisGuardErr envKey =
                            let srcKind = maybe SourceProcessEnv fst (src.lookupConfigKey envKey)
                             in ConfigError
                                  { errKind = ExtensionConfigError
                                  , errKey = envKey
                                  , errSource = srcKind
                                  , errExpected = "binary compiled with +with-redis via cabal.project.drivers"
                                  , errMessage =
                                      envKey
                                        <> "=redis requires a binary compiled with haskavel-driver-redis (build with --project-file=cabal.project.drivers and +with-redis)"
                                  , errRedacted = False
                                  }
                       in [mkRedisGuardErr "CACHE_DRIVER" | coreCfg.cache.cacheDriver == CacheDriverExternal "redis"]
                            <> [mkRedisGuardErr "SESSION_DRIVER" | coreCfg.auth.sessionDriver == SessionDriverExternal "redis"]
                            <> [ mkRedisGuardErr "RATE_LIMIT_DRIVER"
                               | coreCfg.rateLimit.rateLimitDriver == RateLimitDriverExternal "redis"
                               ]
                _ -> []
            oauthGuard =
              let oauthFlagEnabled =
                    case src.lookupConfigKey "OAUTH_ENABLED" of
                      Just (_, raw) -> T.toLower (T.strip raw) `elem` ["true", "1", "yes"]
                      Nothing -> False
                  oauthProviderKeys =
                    [ k
                    | k <- ["OAUTH_GITHUB_CLIENT_ID", "OAUTH_GOOGLE_CLIENT_ID", "OAUTH_OIDC_CLIENT_ID"]
                    , Just (_, raw) <- [src.lookupConfigKey k]
                    , not (T.null (T.strip raw))
                    ]
                  firstKey =
                    case oauthProviderKeys of
                      (k : _) -> k
                      [] -> "OAUTH_ENABLED"
               in if (oauthFlagEnabled || not (null oauthProviderKeys)) && not compiledWithOAuthDriver
                    then
                      let srcKind = maybe SourceProcessEnv fst (src.lookupConfigKey firstKey)
                       in [ ConfigError
                              { errKind = ExtensionConfigError
                              , errKey = firstKey
                              , errSource = srcKind
                              , errExpected = "binary compiled with +with-oauth via cabal.project.drivers"
                              , errMessage =
                                  "OAuth social login requires a binary compiled with haskavel-oauth (build with --project-file=cabal.project.drivers and +with-oauth)"
                              , errRedacted = False
                              }
                          ]
                    else []
         in s3Guard <> smtpGuard <> redisGuard <> oauthGuard
      appResult =
        case (coreResult, restResult) of
          (Right coreCfg, Right (sup, perPage, stCfg, viteCfg, devRt, expVer, graceMs))
            | null driverGuardErrs ->
                Right
                  StarterConfig
                    { core = coreCfg
                    , supportEmail = sup
                    , postsPerPage = perPage
                    , storage = stCfg
                    , vite = viteCfg
                    , devRuntimeTemplates = devRt
                    , explicitAssetVersion = expVer
                    , shutdownReadinessGraceMs = graceMs
                    }
            | otherwise -> Left driverGuardErrs
          (Left e1, Left e2) -> Left (e1 <> e2 <> driverGuardErrs)
          (Left e1, Right _) -> Left (e1 <> driverGuardErrs)
          (Right _, Left e2) -> Left (e2 <> driverGuardErrs)
      extResult = validateExtensionConfigs exts src
   in case (appResult, extResult) of
        (Right cfg, Right ()) -> Right cfg
        (Left e1, Left e2) -> Left (e1 <> e2)
        (Left e1, Right ()) -> Left e1
        (Right _, Left e2) -> Left e2

loadStarterConfig :: ExtensionRegistry -> IO (Either [ConfigError] StarterConfig)
loadStarterConfig exts = do
  srcResult <- loadConfigSource Nothing
  pure (srcResult >>= decodeStarterConfig exts)

loadStarterConfigOrExit :: ExtensionRegistry -> IO StarterConfig
loadStarterConfigOrExit exts = do
  res <- loadStarterConfig exts
  case res of
    Right cfg -> pure cfg
    Left errs -> do
      TIO.hPutStrLn stderr (renderConfigErrors errs)
      hFlush stderr
      exitWith (ExitFailure 2)
