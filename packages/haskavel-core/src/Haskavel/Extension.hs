module Haskavel.Extension (
  MountedWai (..),
  CliCommand (..),
  MigrationSource (..),
  ExtensionConfig,
  Extension (..),
  ExtensionError (..),
  ExtensionRegistry,
  emptyExtension,
  composeExtensions,
  registryExtensions,
  registryRoutes,
  registryCommands,
  registryMigrations,
  validateExtensionConfigs,
  acquireExtensions,
) where

import Data.List (isPrefixOf)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Haskavel.Config (ConfigError, ConfigSource, CoreConfig)
import Haskavel.Core.Lifecycle (ResourceScope)
import Network.Wai qualified as Wai
import System.Exit (ExitCode)

data MountedWai = MountedWai
  { mountPrefix :: ![Text]
  , mountLabel :: !Text
  , mountApp :: !Wai.Application
  }

data CliCommand = CliCommand
  { cmdName :: !Text
  , cmdSummary :: !Text
  , cmdRun :: !([Text] -> IO ExitCode)
  }

data MigrationSource
  = MigrationDirectory !FilePath
  | MigrationEmbedded ![(Text, Text)]
  deriving stock (Eq, Show)

type ExtensionConfig = ConfigSource -> Either [ConfigError] ()

data Extension = Extension
  { extName :: !Text
  , extRoutes :: ![MountedWai]
  , extCommands :: ![CliCommand]
  , extConfig :: !ExtensionConfig
  , extMigrations :: ![MigrationSource]
  , extAcquire :: !(CoreConfig -> ResourceScope -> IO ())
  }

data ExtensionError
  = EmptyExtensionName
  | DuplicateExtensionName !Text
  | InvalidMountPrefix ![Text] !Text
  | DuplicateRoutePrefix ![Text] !Text !Text
  | OverlappingRoutePrefix ![Text] ![Text] !Text !Text
  | EmptyCommandName !Text
  | DuplicateCommandName !Text !Text !Text
  deriving stock (Eq, Show)

data ExtensionRegistry = ExtensionRegistry
  { regExtensions :: ![Extension]
  , regRoutes :: ![MountedWai]
  , regCommands :: !(Map Text CliCommand)
  , regMigrations :: ![MigrationSource]
  }

emptyExtension :: Text -> Extension
emptyExtension name =
  Extension
    { extName = name
    , extRoutes = []
    , extCommands = []
    , extConfig = \_ -> Right ()
    , extMigrations = []
    , extAcquire = \_ _ -> pure ()
    }

registryExtensions :: ExtensionRegistry -> [Extension]
registryExtensions reg = reg.regExtensions

registryRoutes :: ExtensionRegistry -> [MountedWai]
registryRoutes reg = reg.regRoutes

registryCommands :: ExtensionRegistry -> Map Text CliCommand
registryCommands reg = reg.regCommands

registryMigrations :: ExtensionRegistry -> [MigrationSource]
registryMigrations reg = reg.regMigrations

data AccState = AccState
  { seenNames :: !(Set Text)
  , seenRoutes :: ![([Text], Text)]
  , seenCommands :: !(Map Text (Text, CliCommand))
  , collectedRoutes :: ![MountedWai]
  , collectedMigrations :: ![MigrationSource]
  , collectedErrors :: ![ExtensionError]
  }

emptyAccState :: AccState
emptyAccState =
  AccState
    { seenNames = Set.empty
    , seenRoutes = []
    , seenCommands = Map.empty
    , collectedRoutes = []
    , collectedMigrations = []
    , collectedErrors = []
    }

composeExtensions :: [Extension] -> Either [ExtensionError] ExtensionRegistry
composeExtensions exts =
  let finalState = foldl stepExtension emptyAccState exts
   in case reverse finalState.collectedErrors of
        [] ->
          Right
            ExtensionRegistry
              { regExtensions = exts
              , regRoutes = reverse finalState.collectedRoutes
              , regCommands = Map.map snd finalState.seenCommands
              , regMigrations = reverse finalState.collectedMigrations
              }
        errs -> Left errs

stepExtension :: AccState -> Extension -> AccState
stepExtension st0 ext =
  let strippedName = T.strip ext.extName
      st1
        | T.null strippedName =
            addError EmptyExtensionName st0
        | Set.member strippedName st0.seenNames =
            addError (DuplicateExtensionName strippedName) st0
        | otherwise =
            st0 {seenNames = Set.insert strippedName st0.seenNames}
      ownerName = if T.null strippedName then ext.extName else strippedName
      st2 = foldl (stepRoute ownerName) st1 ext.extRoutes
      st3 = foldl (stepCommand ownerName) st2 ext.extCommands
   in st3 {collectedMigrations = reverse ext.extMigrations <> st3.collectedMigrations}

stepRoute :: Text -> AccState -> MountedWai -> AccState
stepRoute ownerName st route
  | isInvalidPrefix route.mountPrefix =
      addError (InvalidMountPrefix route.mountPrefix ownerName) st
  | otherwise =
      let conflicts = collectRouteConflicts ownerName route.mountPrefix (reverse st.seenRoutes)
       in case conflicts of
            [] ->
              st
                { seenRoutes = (route.mountPrefix, ownerName) : st.seenRoutes
                , collectedRoutes = route : st.collectedRoutes
                }
            errs ->
              foldl (flip addError) st errs

isInvalidPrefix :: [Text] -> Bool
isInvalidPrefix segments =
  null segments || any isBadSegment segments
  where
    isBadSegment seg =
      T.null seg || seg == "." || seg == ".." || T.isInfixOf "/" seg

collectRouteConflicts :: Text -> [Text] -> [([Text], Text)] -> [ExtensionError]
collectRouteConflicts newOwner newPrefix =
  concatMap checkOne
  where
    checkOne (existingPrefix, existingOwner)
      | existingPrefix == newPrefix =
          [DuplicateRoutePrefix newPrefix existingOwner newOwner]
      | existingPrefix `isPrefixOf` newPrefix || newPrefix `isPrefixOf` existingPrefix =
          [OverlappingRoutePrefix existingPrefix newPrefix existingOwner newOwner]
      | otherwise = []

stepCommand :: Text -> AccState -> CliCommand -> AccState
stepCommand ownerName st cmd
  | T.null strippedCmd =
      addError (EmptyCommandName ownerName) st
  | otherwise =
      case Map.lookup strippedCmd st.seenCommands of
        Just (existingOwner, _) ->
          addError (DuplicateCommandName strippedCmd existingOwner ownerName) st
        Nothing ->
          st {seenCommands = Map.insert strippedCmd (ownerName, cmd) st.seenCommands}
  where
    strippedCmd = T.strip cmd.cmdName

addError :: ExtensionError -> AccState -> AccState
addError err st = st {collectedErrors = err : st.collectedErrors}

validateExtensionConfigs :: ExtensionRegistry -> ConfigSource -> Either [ConfigError] ()
validateExtensionConfigs reg src =
  let errs = concatMap runOne reg.regExtensions
   in if null errs then Right () else Left errs
  where
    runOne ext =
      case ext.extConfig src of
        Left cfgErrs -> cfgErrs
        Right () -> []

acquireExtensions :: ExtensionRegistry -> CoreConfig -> ResourceScope -> IO ()
acquireExtensions reg cfg scope =
  mapM_ (\ext -> ext.extAcquire cfg scope) reg.regExtensions
