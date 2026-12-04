module Laravel.Config (
  ConfigSource (..),
  emptyConfigSource,
  configSourceFromList,
  lookupConfigText,
  ConfigError (..),
  EnvReader,
  ServerConfig (..),
  PoolConfig (..),
  ConfigFingerprint (..),
  CoreConfig (..),
  defaultCoreConfig,
  renderRedactedSummary,
) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Laravel.Config.Secret (Secret, mkSecret)

newtype ConfigSource = ConfigSource
  { unConfigSource :: Map Text Text
  }
  deriving stock (Eq, Show)

emptyConfigSource :: ConfigSource
emptyConfigSource = ConfigSource Map.empty

configSourceFromList :: [(Text, Text)] -> ConfigSource
configSourceFromList = ConfigSource . Map.fromList

lookupConfigText :: Text -> ConfigSource -> Either ConfigError Text
lookupConfigText key (ConfigSource envMap) =
  case Map.lookup key envMap of
    Nothing -> Left (MissingConfigKey key)
    Just raw ->
      let trimmed = T.strip raw
       in if T.null trimmed
            then Left (InvalidConfigValue key "Value must not be blank")
            else Right trimmed

data ConfigError
  = MissingConfigKey !Text
  | InvalidConfigValue !Text !Text
  deriving stock (Eq, Show)

type EnvReader a = ConfigSource -> Either [ConfigError] a

data ServerConfig = ServerConfig
  { serverHost :: !Text
  , serverPort :: !Int
  }
  deriving stock (Eq, Show)

data PoolConfig = PoolConfig
  { poolMaxConnections :: !Int
  , poolIdleSeconds :: !Int
  }
  deriving stock (Eq, Show)

newtype ConfigFingerprint = ConfigFingerprint {unConfigFingerprint :: Text}
  deriving stock (Eq, Ord, Show)

data CoreConfig = CoreConfig
  { appEnvName :: !Text
  , serverConfig :: !ServerConfig
  , poolConfig :: !PoolConfig
  , sessionSecret :: !(Secret Text)
  , configFingerprint :: !ConfigFingerprint
  }
  deriving stock (Eq, Show)

defaultCoreConfig :: CoreConfig
defaultCoreConfig =
  CoreConfig
    { appEnvName = "development"
    , serverConfig =
        ServerConfig
          { serverHost = "127.0.0.1"
          , serverPort = 3000
          }
    , poolConfig =
        PoolConfig
          { poolMaxConnections = 4
          , poolIdleSeconds = 5
          }
    , sessionSecret = mkSecret "development-placeholder-secret"
    , configFingerprint = ConfigFingerprint "default"
    }

renderRedactedSummary :: CoreConfig -> Text
renderRedactedSummary cfg =
  "appEnv="
    <> cfg.appEnvName
    <> " host="
    <> cfg.serverConfig.serverHost
    <> " port="
    <> T.pack (show cfg.serverConfig.serverPort)
    <> " poolMax="
    <> T.pack (show cfg.poolConfig.poolMaxConnections)
    <> " sessionSecret="
    <> T.pack (show cfg.sessionSecret)
