module Laravel.Cli.Command (
  CommandRegistry (..),
  CommandScope (..),
  CommandListEntry (..),
  emptyCommandRegistry,
  registerCommand,
  registerExtensionCommands,
  commandRegistryEntries,
  formatCommandTable,
  dispatchCli,
  dispatchCliWithScope,
) where

import Data.Aeson (FromJSON (..), ToJSON (..), withObject, (.:), (.=))
import Data.Aeson qualified as Aeson
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Laravel.Cli.Json (schemaVersion, writeCanonicalJson, writeCliJsonError)
import Laravel.Extension (CliCommand (..), Extension (..))
import System.Exit (ExitCode (..))
import System.IO (stderr)

newtype CommandRegistry = CommandRegistry
  { unCommandRegistry :: Map Text CliCommand
  }

data CommandScope
  = ScopeWorkspace
  | ScopeProject
  | ScopeExtension
  deriving stock (Eq, Ord, Show)

scopeToText :: CommandScope -> Text
scopeToText scope =
  case scope of
    ScopeWorkspace -> "workspace"
    ScopeProject -> "project"
    ScopeExtension -> "extension"

scopeFromText :: Text -> Maybe CommandScope
scopeFromText raw =
  case raw of
    "workspace" -> Just ScopeWorkspace
    "project" -> Just ScopeProject
    "extension" -> Just ScopeExtension
    _ -> Nothing

data CommandListEntry = CommandListEntry
  { entryName :: !Text
  , entryScope :: !CommandScope
  , entrySummary :: !Text
  }
  deriving stock (Eq, Show)

instance ToJSON CommandListEntry where
  toJSON entry =
    Aeson.object
      [ "name" .= entry.entryName
      , "scope" .= scopeToText entry.entryScope
      , "summary" .= entry.entrySummary
      ]

instance FromJSON CommandListEntry where
  parseJSON = withObject "CommandListEntry" $ \obj -> do
    name <- obj .: "name"
    rawScope <- obj .: "scope"
    summary <- obj .: "summary"
    case scopeFromText rawScope of
      Nothing -> fail ("Unknown command scope: " <> T.unpack rawScope)
      Just scope ->
        pure
          CommandListEntry
            { entryName = name
            , entryScope = scope
            , entrySummary = summary
            }

emptyCommandRegistry :: CommandRegistry
emptyCommandRegistry = CommandRegistry Map.empty

registerCommand :: CliCommand -> CommandRegistry -> Either Text CommandRegistry
registerCommand cmd (CommandRegistry reg)
  | T.null (T.strip cmd.cmdName) =
      Left "CLI command name must not be empty"
  | Map.member cmd.cmdName reg =
      Left ("Duplicate CLI command registered: " <> cmd.cmdName)
  | otherwise =
      Right (CommandRegistry (Map.insert cmd.cmdName cmd reg))

registerExtensionCommands :: [Extension] -> CommandRegistry -> Either Text CommandRegistry
registerExtensionCommands exts initial =
  foldl step (Right initial) (concatMap (.extCommands) exts)
  where
    step acc cmd = acc >>= registerCommand cmd

commandRegistryEntries :: CommandScope -> CommandRegistry -> [CommandListEntry]
commandRegistryEntries scope (CommandRegistry reg) =
  sortOn
    (.entryName)
    [ CommandListEntry
        { entryName = cmd.cmdName
        , entryScope = scope
        , entrySummary = cmd.cmdSummary
        }
    | cmd <- Map.elems reg
    ]

formatCommandTable :: [CommandListEntry] -> Text
formatCommandTable entries =
  let sorted = sortOn (.entryName) entries
      maxWidth = foldl (\acc e -> max acc (T.length e.entryName)) 8 sorted
      renderRow e =
        "  "
          <> T.justifyLeft (maxWidth + 2) ' ' e.entryName
          <> "["
          <> scopeToText e.entryScope
          <> "] "
          <> e.entrySummary
   in T.unlines ("Available commands:" : map renderRow sorted)

dispatchCli :: CommandRegistry -> [Text] -> IO ExitCode
dispatchCli = dispatchCliWithScope ScopeProject

dispatchCliWithScope :: CommandScope -> CommandRegistry -> [Text] -> IO ExitCode
dispatchCliWithScope scope registry@(CommandRegistry reg) args =
  case args of
    [] -> do
      TIO.putStr (formatCommandTable (commandRegistryEntries scope registry))
      pure ExitSuccess
    ["--help"] -> do
      TIO.putStr (formatCommandTable (commandRegistryEntries scope registry))
      pure ExitSuccess
    ["-h"] -> do
      TIO.putStr (formatCommandTable (commandRegistryEntries scope registry))
      pure ExitSuccess
    ["list"] -> do
      TIO.putStr (formatCommandTable (commandRegistryEntries scope registry))
      pure ExitSuccess
    ["list", "--json"] -> do
      let payload =
            Aeson.object
              [ "commands" .= commandRegistryEntries scope registry
              , "schemaVersion" .= schemaVersion
              ]
      writeCanonicalJson payload
      pure ExitSuccess
    (name : rest) ->
      case Map.lookup name reg of
        Just cmd -> cmd.cmdRun rest
        Nothing ->
          if "--json" `elem` rest
            then do
              writeCliJsonError
                "UnknownCommand"
                ( Aeson.object
                    [ "command" .= name
                    , "message" .= ("Unknown command: " <> name)
                    ]
                )
              pure (ExitFailure 2)
            else do
              TIO.hPutStrLn stderr ("Unknown command: " <> name)
              TIO.hPutStr stderr (formatCommandTable (commandRegistryEntries scope registry))
              pure (ExitFailure 2)
