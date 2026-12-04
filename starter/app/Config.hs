module Config (
  StarterConfig (..),
  decodeStarterConfig,
  loadStarterConfig,
  loadStarterConfigOrExit,
) where

import Data.Text (Text)
import Data.Text.IO qualified as TIO
import Laravel.Config (
  ConfigError,
  ConfigSource,
  CoreConfig,
  decodeCoreConfig,
  defPositiveInt,
  defText,
  loadConfigSource,
  renderConfigErrors,
  runEnvReader,
 )
import Laravel.Core.App (validateExtensionConfigs)
import Laravel.Extension (ExtensionRegistry)
import System.Exit (ExitCode (ExitFailure), exitWith)
import System.IO (hFlush, stderr)

data StarterConfig = StarterConfig
  { core :: !CoreConfig
  , supportEmail :: !Text
  , postsPerPage :: !Int
  }
  deriving stock (Show)

decodeStarterConfig :: ExtensionRegistry -> ConfigSource -> Either [ConfigError] StarterConfig
decodeStarterConfig exts src =
  let appResult =
        runEnvReader src $
          StarterConfig
            <$> decodeCoreConfig
            <*> defText "SUPPORT_EMAIL" "support@example.test"
            <*> defPositiveInt "POSTS_PER_PAGE" 20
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
