module Haskavel.Cli.Skills (
  SkillsCheckOptions (..),
  SkillFinding (..),
  SkillsCheckReport (..),
  requiredSkillNames,
  forbiddenSkillTokens,
  frameworkExposedModules,
  starterSkillFiles,
  parseSkillsCheckOptions,
  parseCabalExposedModules,
  extractBacktickSpans,
  validateSkillsDir,
  runSkillsCheckCommand,
) where

import Data.Aeson (ToJSON (..), object, (.=))
import Data.Char (isAlphaNum, isAsciiUpper, isSpace)
import Data.Foldable (for_)
import Data.List (isPrefixOf, isSuffixOf, sort, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Haskavel.Cli.Json (schemaVersion, writeCanonicalJson)
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)
import System.Exit (ExitCode (..))
import System.FilePath (makeRelative, normalise, (</>))
import System.IO (hFlush, stderr, stdout)

data SkillsCheckOptions = SkillsCheckOptions
  { scRoot :: !(Maybe FilePath)
  , scJson :: !Bool
  }
  deriving stock (Eq, Show)

data SkillFinding = SkillFinding
  { findingSkill :: !Text
  , findingLine :: !Int
  , findingRule :: !Text
  , findingDetail :: !Text
  }
  deriving stock (Eq, Ord, Show)

instance ToJSON SkillFinding where
  toJSON f =
    object
      [ "detail" .= f.findingDetail
      , "line" .= f.findingLine
      , "rule" .= f.findingRule
      , "skill" .= f.findingSkill
      ]

data SkillsCheckReport = SkillsCheckReport
  { reportSkillsRoot :: !Text
  , reportCheckedSkills :: !Int
  , reportFindings :: ![SkillFinding]
  }
  deriving stock (Eq, Show)

instance ToJSON SkillsCheckReport where
  toJSON r =
    object
      [ "checkedSkills" .= r.reportCheckedSkills
      , "findingCount" .= length r.reportFindings
      , "findings" .= r.reportFindings
      , "schemaVersion" .= schemaVersion
      , "skillsRoot" .= r.reportSkillsRoot
      ]

requiredSkillNames :: [Text]
requiredSkillNames =
  [ "appm-and-txm"
  , "contracts-and-ts"
  , "migrations-and-schema"
  , "models-and-queries"
  , "routes-and-pages"
  , "testing-and-cli"
  ]

forbiddenSkillTokens :: [Text]
forbiddenSkillTokens =
  [ "spike-app"
  , "spike-dev"
  , "spike-migrate"
  , "Framework."
  , "Yesod"
  , "RenderRoute"
  , "WidgetFor"
  , "ihp-hsx"
  , "aeson-pretty"
  , "ghcid"
  ]

maxSkillLines :: Int
maxSkillLines = 160

frameworkExposedModules :: Set Text
frameworkExposedModules =
  Set.fromList
    [ "Haskavel.Auth"
    , "Haskavel.Auth.Password"
    , "Haskavel.Auth.Policy"
    , "Haskavel.Auth.Throttle"
    , "Haskavel.Auth.Tokens"
    , "Haskavel.Auth.Totp"
    , "Haskavel.Broadcast"
    , "Haskavel.Cache"
    , "Haskavel.Cli.Command"
    , "Haskavel.Cli.Dev"
    , "Haskavel.Cli.Json"
    , "Haskavel.Cli.Make"
    , "Haskavel.Cli.Migrate"
    , "Haskavel.Cli.New"
    , "Haskavel.Cli.Project"
    , "Haskavel.Cli.Queue"
    , "Haskavel.Cli.Schedule"
    , "Haskavel.Cli.Skills"
    , "Haskavel.Cli.Tinker"
    , "Haskavel.Cli.Workflow"
    , "Haskavel.Config"
    , "Haskavel.Config.Secret"
    , "Haskavel.Contract"
    , "Haskavel.Contract.TypeScript"
    , "Haskavel.Contract.Validation"
    , "Haskavel.Core.App"
    , "Haskavel.Core.Dev"
    , "Haskavel.Core.Dev.BootStore"
    , "Haskavel.Core.Lifecycle"
    , "Haskavel.Crypto.FieldAead"
    , "Haskavel.Data"
    , "Haskavel.Data.Migrations"
    , "Haskavel.Data.SchemaCheck"
    , "Haskavel.Data.Sqlite"
    , "Haskavel.Data.Tx"
    , "Haskavel.Data.Tx.Internal"
    , "Haskavel.Driver.Redis"
    , "Haskavel.Driver.Redis.Broadcast"
    , "Haskavel.Driver.Redis.Cache"
    , "Haskavel.Driver.Redis.Config"
    , "Haskavel.Driver.Redis.Extension"
    , "Haskavel.Driver.Redis.PubSub"
    , "Haskavel.Driver.Redis.RateLimit"
    , "Haskavel.Driver.Redis.Session"
    , "Haskavel.Driver.S3"
    , "Haskavel.Driver.Smtp"
    , "Haskavel.Extension"
    , "Haskavel.Inertia"
    , "Haskavel.Inertia.Protocol"
    , "Haskavel.Inertia.Ssr"
    , "Haskavel.Jobs"
    , "Haskavel.Jobs.Store"
    , "Haskavel.Jobs.Types"
    , "Haskavel.Jobs.Worker"
    , "Haskavel.Mail"
    , "Haskavel.Miso"
    , "Haskavel.Miso.Client"
    , "Haskavel.Miso.Hydrate"
    , "Haskavel.Miso.Patch"
    , "Haskavel.OAuth"
    , "Haskavel.OAuth.AttemptStore"
    , "Haskavel.OAuth.Config"
    , "Haskavel.OAuth.Extension"
    , "Haskavel.OAuth.IdTokenPolicy"
    , "Haskavel.OAuth.Jwks"
    , "Haskavel.OAuth.Pkce"
    , "Haskavel.OAuth.Provider"
    , "Haskavel.OAuth.Routes"
    , "Haskavel.Notifications"
    , "Haskavel.Observability"
    , "Haskavel.Prelude"
    , "Haskavel.RateLimit"
    , "Haskavel.Routing"
    , "Haskavel.Schedule"
    , "Haskavel.Services"
    , "Haskavel.Storage.Image"
    , "Haskavel.Storage.Upload"
    , "Haskavel.Test"
    , "Haskavel.Test.Broadcast"
    , "Haskavel.Test.CompileFail"
    , "Haskavel.Test.Contract"
    , "Haskavel.Test.Database"
    , "Haskavel.Test.Factory"
    , "Haskavel.Test.Inertia"
    , "Haskavel.Test.Jobs"
    , "Haskavel.Test.Mail"
    , "Haskavel.Test.Notifications"
    , "Haskavel.Test.Observability"
    , "Haskavel.Test.Security"
    , "Haskavel.Test.Workflow"
    , "Haskavel.Validation"
    , "Haskavel.Views"
    , "Haskavel.Views.Vite"
    , "Haskavel.Web.AcceptLanguage"
    , "Haskavel.Web.Security"
    , "Haskavel.Web.Session"
    , "Haskavel.Web.SignedUrl"
    , "Haskavel.Web.Static"
    , "Haskavel.Web.Webhook"
    , "Haskavel.Workflow"
    , "Haskavel.Workflow.Engine"
    , "Haskavel.Workflow.Store"
    , "Haskavel.Workflow.Types"
    ]

parseSkillsCheckOptions :: [Text] -> Either Text SkillsCheckOptions
parseSkillsCheckOptions = go (SkillsCheckOptions Nothing False)
  where
    go opts [] = Right opts
    go opts ("--json" : rest) = go (opts {scJson = True}) rest
    go opts ("--root" : dir : rest)
      | T.null (T.strip dir) = Left "--root requires a directory path"
      | otherwise = go (opts {scRoot = Just (T.unpack dir)}) rest
    go _ ["--root"] = Left "--root requires a directory path"
    go opts (arg : rest)
      | Just dir <- T.stripPrefix "--root=" arg =
          if T.null (T.strip dir)
            then Left "--root requires a directory path"
            else go (opts {scRoot = Just (T.unpack dir)}) rest
      | otherwise = Left ("Unknown option for skills:check: " <> arg)

parseCabalExposedModules :: Text -> Set Text
parseCabalExposedModules content =
  Set.fromList (go False 0 (T.lines content))
  where
    go _ _ [] = []
    go inExposed baseIndent (rawLine : rest) =
      let stripped = T.strip rawLine
          indent = T.length (T.takeWhile (== ' ') rawLine)
       in if T.null stripped || "--" `T.isPrefixOf` stripped
            then go inExposed baseIndent rest
            else
              let lower = T.toLower stripped
               in if "exposed-modules:" `T.isPrefixOf` lower
                    then
                      let after = T.strip (T.drop (T.length "exposed-modules:") stripped)
                          inlineMods = parseModuleTokens after
                       in inlineMods <> go True indent rest
                    else
                      if inExposed
                        then
                          if indent > baseIndent && not (isFieldHeader stripped)
                            then parseModuleTokens stripped <> go True baseIndent rest
                            else go False 0 (rawLine : rest)
                        else go False 0 rest

    isFieldHeader s =
      case T.breakOn ":" s of
        (before, after) -> not (T.null after) && not (T.any isSpace before)

    parseModuleTokens :: Text -> [Text]
    parseModuleTokens t =
      filter isValidModuleName $
        map (T.dropWhile (== ',') . T.dropWhileEnd (== ',')) (T.words t)

isValidModuleName :: Text -> Bool
isValidModuleName t =
  let segs = T.splitOn "." t
   in not (null segs) && all isValidSegment segs
  where
    isValidSegment seg =
      case T.uncons seg of
        Nothing -> False
        Just (c, rest) -> isAsciiUpper c && T.all (\x -> isAlphaNum x || x == '_' || x == '\'') rest

extractBacktickSpans :: Text -> [Text]
extractBacktickSpans = go
  where
    go txt =
      case T.breakOn "`" txt of
        (_, rest)
          | T.null rest -> []
          | "```" `T.isPrefixOf` rest -> []
          | otherwise ->
              let afterOpen = T.drop 1 rest
               in case T.breakOn "`" afterOpen of
                    (_, closing) | T.null closing -> []
                    (inside, closing) -> inside : go (T.drop 1 closing)

discoverProjectModules :: FilePath -> IO (Set Text)
discoverProjectModules projRoot = do
  exists <- doesDirectoryExist projRoot
  if not exists
    then pure frameworkExposedModules
    else do
      entries <- listDirectory projRoot
      let cabalFiles = sort (filter (".cabal" `isSuffixOf`) entries)
      projMods <-
        fmap Set.unions $
          traverse
            (\f -> parseCabalExposedModules <$> TIO.readFile (projRoot </> f))
            cabalFiles
      pure (Set.union frameworkExposedModules projMods)

validateSkillsDir ::
  FilePath ->
  FilePath ->
  Set Text ->
  IO SkillsCheckReport
validateSkillsDir projRoot skillsDir knownCommands = do
  knownModules <- discoverProjectModules projRoot
  skillsDirExists <- doesDirectoryExist skillsDir
  let relRoot =
        let rel = normalise (makeRelative projRoot skillsDir)
         in if null rel then ".agents/skills" else T.pack rel
  if not skillsDirExists
    then
      pure
        SkillsCheckReport
          { reportSkillsRoot = relRoot
          , reportCheckedSkills = 0
          , reportFindings =
              [ SkillFinding
                  { findingSkill = ".agents/skills"
                  , findingLine = 0
                  , findingRule = "missing-skills-dir"
                  , findingDetail = "Skills directory does not exist: " <> relRoot
                  }
              ]
          }
    else do
      rawEntries <- sort <$> listDirectory skillsDir
      dirEntries <-
        fmap concat $
          traverse
            ( \e -> do
                isD <- doesDirectoryExist (skillsDir </> e)
                pure [T.pack e | isD && not ("." `isPrefixOf` e)]
            )
            rawEntries
      let presentSet = Set.fromList dirEntries
          missingRequired =
            [ SkillFinding
                { findingSkill = reqName
                , findingLine = 0
                , findingRule = "missing-skill"
                , findingDetail = "Required starter skill directory is missing: .agents/skills/" <> reqName
                }
            | reqName <- requiredSkillNames
            , not (Set.member reqName presentSet)
            ]
          skillsToCheck = sort (Set.toList (Set.union presentSet (Set.fromList requiredSkillNames)))
      perSkillResults <-
        traverse
          ( \skillName ->
              if Set.member skillName presentSet
                then validateSingleSkill projRoot skillsDir knownModules knownCommands skillName
                else pure (0, [])
          )
          skillsToCheck
      let checkedCount = sum (map fst perSkillResults)
          allFindings =
            sortOn
              (\f -> (f.findingSkill, f.findingLine, f.findingRule, f.findingDetail))
              (missingRequired <> concatMap snd perSkillResults)
      pure
        SkillsCheckReport
          { reportSkillsRoot = relRoot
          , reportCheckedSkills = checkedCount
          , reportFindings = allFindings
          }

validateSingleSkill ::
  FilePath ->
  FilePath ->
  Set Text ->
  Set Text ->
  Text ->
  IO (Int, [SkillFinding])
validateSingleSkill projRoot skillsDir knownModules knownCommands skillName = do
  let skillPath = skillsDir </> T.unpack skillName </> "SKILL.md"
  exists <- doesFileExist skillPath
  if not exists
    then
      pure
        ( 0
        ,
          [ SkillFinding
              { findingSkill = skillName
              , findingLine = 0
              , findingRule = "missing-skill-file"
              , findingDetail = "Missing SKILL.md inside .agents/skills/" <> skillName
              }
          ]
        )
    else do
      content <- TIO.readFile skillPath
      let ls = T.lines content
          lineCount = length ls
          lineLimitFindings =
            [ SkillFinding
                { findingSkill = skillName
                , findingLine = lineCount
                , findingRule = "line-limit-exceeded"
                , findingDetail =
                    "Skill exceeds maximum of "
                      <> T.pack (show maxSkillLines)
                      <> " lines ("
                      <> T.pack (show lineCount)
                      <> " lines)"
                }
            | lineCount > maxSkillLines
            ]
          frontmatterFindings = checkFrontmatter skillName ls
          forbiddenFindings = checkForbiddenTokens skillName ls
      refFindings <- checkInlineReferences projRoot knownModules knownCommands skillName ls
      pure (1, lineLimitFindings <> frontmatterFindings <> forbiddenFindings <> refFindings)

checkFrontmatter :: Text -> [Text] -> [SkillFinding]
checkFrontmatter skillName ls =
  case ls of
    (firstLine : rest)
      | T.strip firstLine == "---" ->
          case break (\l -> T.strip l == "---") rest of
            (_, []) ->
              [ SkillFinding
                  { findingSkill = skillName
                  , findingLine = 1
                  , findingRule = "invalid-frontmatter"
                  , findingDetail = "Frontmatter block is not terminated with '---'"
                  }
              ]
            (fmLines, _) ->
              let pairs = parseFrontmatterMap fmLines
                  nameFindings =
                    case Map.lookup "name" pairs of
                      Nothing ->
                        [ SkillFinding
                            { findingSkill = skillName
                            , findingLine = 1
                            , findingRule = "invalid-frontmatter"
                            , findingDetail = "Frontmatter is missing required 'name' field"
                            }
                        ]
                      Just val
                        | val /= skillName ->
                            [ SkillFinding
                                { findingSkill = skillName
                                , findingLine = 1
                                , findingRule = "invalid-frontmatter"
                                , findingDetail =
                                    "Frontmatter name '" <> val <> "' does not match directory '" <> skillName <> "'"
                                }
                            ]
                        | otherwise -> []
                  descFindings =
                    case Map.lookup "description" pairs of
                      Nothing ->
                        [ SkillFinding
                            { findingSkill = skillName
                            , findingLine = 1
                            , findingRule = "invalid-frontmatter"
                            , findingDetail = "Frontmatter is missing required 'description' field"
                            }
                        ]
                      Just val
                        | T.null (T.strip val) ->
                            [ SkillFinding
                                { findingSkill = skillName
                                , findingLine = 1
                                , findingRule = "invalid-frontmatter"
                                , findingDetail = "Frontmatter 'description' field must not be empty"
                                }
                            ]
                        | otherwise -> []
               in nameFindings <> descFindings
    _ ->
      [ SkillFinding
          { findingSkill = skillName
          , findingLine = 1
          , findingRule = "invalid-frontmatter"
          , findingDetail = "SKILL.md must begin with YAML frontmatter delimited by '---'"
          }
      ]

parseFrontmatterMap :: [Text] -> Map Text Text
parseFrontmatterMap =
  Map.fromList . concatMap parseLine
  where
    parseLine raw =
      case T.breakOn ":" raw of
        (k, vWithColon)
          | not (T.null vWithColon) ->
              let key = T.toLower (T.strip k)
                  val = stripQuotes (T.strip (T.drop 1 vWithColon))
               in [(key, val) | not (T.null key)]
        _ -> []

    stripQuotes t =
      fromMaybe t $
        (T.stripPrefix "\"" t >>= T.stripSuffix "\"")
          `orMaybe` (T.stripPrefix "'" t >>= T.stripSuffix "'")

    orMaybe (Just x) _ = Just x
    orMaybe Nothing y = y

checkForbiddenTokens :: Text -> [Text] -> [SkillFinding]
checkForbiddenTokens skillName ls =
  [ SkillFinding
      { findingSkill = skillName
      , findingLine = lineNo
      , findingRule = "forbidden-token"
      , findingDetail = "Forbidden stale or excluded token found: " <> tok
      }
  | (lineNo, lineTxt) <- zip [1 :: Int ..] ls
  , tok <- forbiddenSkillTokens
  , tok `T.isInfixOf` lineTxt
  ]

checkInlineReferences ::
  FilePath ->
  Set Text ->
  Set Text ->
  Text ->
  [Text] ->
  IO [SkillFinding]
checkInlineReferences projRoot knownModules knownCommands skillName ls = do
  findingsPerLine <-
    traverse
      ( \(lineNo, lineTxt) ->
          concat <$> traverse (checkSpan lineNo) (extractBacktickSpans lineTxt)
      )
      (zip [1 :: Int ..] ls)
  pure (concat findingsPerLine)
  where
    checkSpan :: Int -> Text -> IO [SkillFinding]
    checkSpan lineNo rawSpan = do
      let spanTxt = T.strip rawSpan
      pathFindings <- checkPathRef lineNo spanTxt
      let modFindings = checkModuleRef lineNo spanTxt
          cmdFindings = checkCommandRef lineNo spanTxt
      pure (pathFindings <> modFindings <> cmdFindings)

    checkPathRef :: Int -> Text -> IO [SkillFinding]
    checkPathRef lineNo spanTxt
      | isProjectRelativePath spanTxt && not (hasWildcardOrSpace spanTxt) = do
          let relPath = T.unpack (T.dropWhileEnd (== '/') spanTxt)
              fullPath = projRoot </> relPath
          isFile <- doesFileExist fullPath
          isDir <- doesDirectoryExist fullPath
          if isFile || isDir
            then pure []
            else
              pure
                [ SkillFinding
                    { findingSkill = skillName
                    , findingLine = lineNo
                    , findingRule = "missing-path"
                    , findingDetail = "Referenced path does not exist in project root: " <> spanTxt
                    }
                ]
      | otherwise = pure []

    checkModuleRef :: Int -> Text -> [SkillFinding]
    checkModuleRef lineNo spanTxt
      | isTrackedModulePrefix spanTxt
          && not (hasWildcardOrSpace spanTxt)
          && isValidModuleName spanTxt =
          if Set.member spanTxt knownModules
            then []
            else
              [ SkillFinding
                  { findingSkill = skillName
                  , findingLine = lineNo
                  , findingRule = "unknown-module"
                  , findingDetail =
                      "Referenced Haskell module is not exposed in project or framework packages: " <> spanTxt
                  }
              ]
      | otherwise = []

    checkCommandRef :: Int -> Text -> [SkillFinding]
    checkCommandRef lineNo spanTxt =
      case T.stripPrefix "haskavel " spanTxt of
        Nothing -> []
        Just rest ->
          case T.words rest of
            (subcmd : _)
              | not (T.null subcmd)
                  && not ("-" `T.isPrefixOf` subcmd)
                  && not (hasWildcardOrPlaceholder subcmd) ->
                  if Set.member subcmd knownCommands
                    then []
                    else
                      [ SkillFinding
                          { findingSkill = skillName
                          , findingLine = lineNo
                          , findingRule = "unknown-command"
                          , findingDetail = "Referenced CLI command is not registered: haskavel " <> subcmd
                          }
                      ]
            _ -> []

    isProjectRelativePath t =
      any
        (`T.isPrefixOf` t)
        [ "app/"
        , "cmd/"
        , "database/"
        , "resources/"
        , "test/"
        , ".agents/"
        ]

    isTrackedModulePrefix t =
      any
        (`T.isPrefixOf` t)
        [ "Haskavel."
        , "Models."
        , "Domain."
        , "Http."
        , "Routes."
        , "Views."
        , "Database.Seeders."
        ]

    hasWildcardOrSpace t =
      T.any (\c -> isSpace c || c == '*' || c == '<' || c == '>' || c == '(' || c == ')') t
        || "..." `T.isInfixOf` t

    hasWildcardOrPlaceholder t =
      T.any (\c -> c == '*' || c == '<' || c == '>') t

runSkillsCheckCommand :: FilePath -> Set Text -> SkillsCheckOptions -> IO ExitCode
runSkillsCheckCommand projRoot knownCommands opts = do
  let rootDir = fromMaybe projRoot opts.scRoot
      skillsDir = rootDir </> ".agents" </> "skills"
  report <- validateSkillsDir rootDir skillsDir knownCommands
  if opts.scJson
    then writeCanonicalJson report
    else do
      if null report.reportFindings
        then
          TIO.putStrLn
            ( "Checked "
                <> T.pack (show report.reportCheckedSkills)
                <> " starter skills in "
                <> report.reportSkillsRoot
                <> ": 0 findings."
            )
        else do
          TIO.hPutStrLn
            stderr
            ( "Checked "
                <> T.pack (show report.reportCheckedSkills)
                <> " starter skills in "
                <> report.reportSkillsRoot
                <> ": "
                <> T.pack (show (length report.reportFindings))
                <> " finding(s)."
            )
          for_ report.reportFindings $ \f ->
            TIO.hPutStrLn
              stderr
              ( "  - ["
                  <> f.findingRule
                  <> "] "
                  <> f.findingSkill
                  <> ":"
                  <> T.pack (show f.findingLine)
                  <> ": "
                  <> f.findingDetail
              )
          hFlush stderr
      hFlush stdout
  pure (if null report.reportFindings then ExitSuccess else ExitFailure 1)

-- ---------------------------------------------------------------------------
-- Canonical starter .agents/skills/*/SKILL.md files (shared with Haskavel.Cli.New)

starterSkillFiles :: [(FilePath, Text)]
starterSkillFiles =
  [ (".agents/skills/appm-and-txm/SKILL.md", appmAndTxmSkill)
  , (".agents/skills/contracts-and-ts/SKILL.md", contractsAndTsSkill)
  , (".agents/skills/migrations-and-schema/SKILL.md", migrationsAndSchemaSkill)
  , (".agents/skills/models-and-queries/SKILL.md", modelsAndQueriesSkill)
  , (".agents/skills/routes-and-pages/SKILL.md", routesAndPagesSkill)
  , (".agents/skills/testing-and-cli/SKILL.md", testingAndCliSkill)
  ]

appmAndTxmSkill :: Text
appmAndTxmSkill =
  T.unlines
    [ "---"
    , "name: appm-and-txm"
    , "description: Use when writing handlers, services, transactions, or startup lifecycle code in AppM, WebM, and TxM."
    , "---"
    , ""
    , "# AppM, WebM, and TxM"
    , ""
    , "## Capabilities and monads"
    , "- Read environment capabilities (`clock`, `logger`, `mailer`, `storage`, `config`) from `AppEnv` via `AppM` in `Haskavel.Core.App`."
    , "- Use `WebM` for browser routes requiring `RequestContext` (`sessionHandle`, `csrfToken`, `principal`, `isInertiaRequest`, `isHtmxRequest`)."
    , "- Raise typed `AppHttpError` values (`NotFoundError`, `ValidationError`, `ForbiddenError`) rather than throwing raw strings."
    , "- Register long-lived runtime handles and background workers in `ResourceScope` (`Haskavel.Core.Lifecycle`) inside `app/Application.hs` and `app/Config.hs`."
    , ""
    , "## Transactions (`Haskavel.Data.Tx`)"
    , "- Run database queries and writes inside `transaction` / `transaction_` from `Haskavel.Data` (or `runTxPool` when supplying an explicit pool)."
    , "- `TxM` does not implement `MonadIO` and cannot nest another `transaction`; keep HTTP calls, email sends, and file writes outside `TxM` and execute them strictly after commit."
    , "- Keep capability wiring in `Haskavel.Services` and `app/Application.hs` so tests can substitute fake clocks, loggers, and mailers."
    , ""
    , "## Verification"
    , "- Run `cabal test all` and `haskavel dev --no-vite` to verify runtime wiring and lifecycle safety."
    ]

modelsAndQueriesSkill :: Text
modelsAndQueriesSkill =
  T.unlines
    [ "---"
    , "name: models-and-queries"
    , "description: Use when adding Persistent models, Esqueleto queries, pagination, batch loaders, or seeders."
    , "---"
    , ""
    , "# Models and Queries"
    , ""
    , "## Cohesive Persistent model groups"
    , "- Group closely related tables in cohesive modules under `app/Models/` (`app/Models/Accounts.hs` and `app/Models/Publishing.hs`)."
    , "- Combine all entity definitions into `allStarterEntityDefs` in `app/Application.hs` so schema drift checks and dev-mode schema fingerprints inspect every table."
    , "- Use `haskavel make:model` to scaffold a new model group or emit a non-destructive `.draft.hs` snippet for an existing group."
    , ""
    , "## Queries, pagination, and N+1 prevention (`Haskavel.Data`)"
    , "- Compose reusable predicates with `QueryScope` and convert missing lookups with `requireFound`."
    , "- Use signed keyset cursor pagination or bounded offset pagination (`listPostsCursor`, `listPostsOffset`) rather than unbounded `selectList` calls."
    , "- Preload associations in batches with `loadAuthorsForPosts` and `batchLoadEntitiesByKey` to avoid N+1 query loops."
    , "- Keep `app/Views/` free of imports from `Models.Accounts` or `Models.Publishing`; pass view models from controllers instead."
    , ""
    , "## Seeders"
    , "- Keep idempotent local fixtures in `database/seeders/Database/Seeders/Starter.hs` (`Database.Seeders.Starter`)."
    ]

routesAndPagesSkill :: Text
routesAndPagesSkill =
  T.unlines
    [ "---"
    , "name: routes-and-pages"
    , "description: Use when declaring Servant named routes, WAI mounts, Inertia v3 + Vue 3 pages, or Hamlet + HTMX companion views."
    , "---"
    , ""
    , "# Routes and Pages"
    , ""
    , "## Typed routing (`Haskavel.Routing`)"
    , "- Declare browser routes in `app/Routes/Web.hs` (`Routes.Web`) and JSON endpoints in `app/Routes/Api.hs` (`Routes.Api`) using Servant `NamedRoutes`."
    , "- Keep route records cycle-free: `Routes.Web` and `Routes.Api` import request/domain types, never controllers."
    , "- Register mounted WAI sub-apps (`MountedWai`) in `app/Application.hs` and inspect the full table with `haskavel route:list --json`."
    , ""
    , "## Inertia v3 + Vue 3 pages (`Haskavel.Inertia`)"
    , "- Return typed `Page \"<Component>\" <Props>` values from `WebM` handlers and render pages under `resources/js/pages/`."
    , "- Never hand-code application URLs in Vue components; import generated helpers from `resources/js/generated/routes.ts`."
    , "- Keep CSRF tokens, signed session cookies, and `X-Inertia-Version` handling wired through `InertiaRuntime`."
    , ""
    , "## Hamlet + HTMX companion views (`Haskavel.Views`)"
    , "- Render typed route links through `app/Views/Routes.hs` (`Views.Routes`) and keep `app/Views/Posts.hs` (`Views.Posts`) pure over view models."
    , "- Place compiled Hamlet templates under `resources/views/` and keep HTML escaping enabled by default."
    , "- Do not enable `DEV_RUNTIME_TEMPLATES=1` in `Production`; startup rejects unsafe production defaults."
    ]

contractsAndTsSkill :: Text
contractsAndTsSkill =
  T.unlines
    [ "---"
    , "name: contracts-and-ts"
    , "description: Use when changing shared Haskell/TypeScript request DTOs, response props, Patch fields, or manual overrides."
    , "---"
    , ""
    , "# Contracts and TypeScript"
    , ""
    , "## Single-source contracts (`Haskavel.Contract`)"
    , "- Define request DTOs and Inertia page props in `app/Http/Requests/StorePost.hs` (`Http.Requests.StorePost`) or new modules created with `haskavel make:request`."
    , "- Implement `HasContract` using `objectContract`, `reqField`, `nullableField`, and `patchField`, and derive `ToJSON` and `FromJSON` via `ViaContract`."
    , "- Represent tri-state updates explicitly with `Patch` (`Keep`, `Clear`, `Set`) so omitted fields remain distinct from explicit `null` clears."
    , ""
    , "## Manual overrides and golden fixtures (`Haskavel.Contract.TypeScript`)"
    , "- Register any manual contract override in `starterManualContracts` alongside a golden JSON fixture verified during generation."
    , "- Keep `Int64` branded identifiers serialized as decimal strings to avoid JavaScript precision loss."
    , ""
    , "## Generation and verification"
    , "- Regenerate `resources/js/generated/` with `haskavel contract:generate` whenever routes, page props, or DTOs change."
    , "- Verify zero drift with `haskavel contract:generate --check --json` and verify TypeScript and Vue SFC types with `npm run typecheck`."
    ]

migrationsAndSchemaSkill :: Text
migrationsAndSchemaSkill =
  T.unlines
    [ "---"
    , "name: migrations-and-schema"
    , "description: Use when authoring SQL migrations, concurrent indexes, schema drift checks, or draft migrations."
    , "---"
    , ""
    , "# Migrations and Schema"
    , ""
    , "## Explicit SQL migrations (`Haskavel.Data.Migrations`)"
    , "- Store reviewed SQL migrations under `database/migrations/` using deterministic sequential prefixes (`0001_...sql`) or UTC timestamps (`--timestamp`)."
    , "- Do not rely on automatic boot-time schema sync; apply schema changes explicitly with `haskavel migrate`."
    , "- Treat applied migration files as immutable because the runner verifies SHA-256 checksums on every run."
    , ""
    , "## Concurrent indexes and statement directives"
    , "- Place `CREATE INDEX CONCURRENTLY` and other non-transactional DDL in files starting with `-- migrate:no-transaction` and separate statements with `-- migrate:statement`."
    , "- Inspect migration history with `haskavel migrate:status --json` to detect pending or `failed_dirty` rows."
    , ""
    , "## Drift detection and drafts (`Haskavel.Data.SchemaCheck`)"
    , "- Compare live PostgreSQL catalogs against Persistent `EntityDef` records using `haskavel migrate:check-drift --json` (exit code `4` indicates drift)."
    , "- Generate non-destructive review SQL with `haskavel migrate:draft --name <slug>` without executing DDL automatically."
    ]

testingAndCliSkill :: Text
testingAndCliSkill =
  T.unlines
    [ "---"
    , "name: testing-and-cli"
    , "description: Use when writing Hspec feature/DB/Inertia tests or running haskavel CLI, dev server, tinker, or generators."
    , "---"
    , ""
    , "# Testing and CLI"
    , ""
    , "## Test harnesses (`Haskavel.Test`)"
    , "- Write feature, contract, Inertia, and database specs under `test/` using `Haskavel.Test`, `Haskavel.Test.Database`, `Haskavel.Test.Inertia`, and `Haskavel.Test.Contract`."
    , "- Prefer rollback-scoped transactions for fast DB tests and isolated schemas for migration or concurrency tests."
    , "- Guard hot query paths against regressions with `assertMaxQueries`."
    , ""
    , "## Daily CLI workflow"
    , "- Start supervised GHCi hot reload and Vite 6 HMR together with `haskavel dev` (or `haskavel dev --no-vite` for backend-only work)."
    , "- Evaluate pure domain logic offline or run bracket-scoped database queries in `app/Dev.hs` via `haskavel tinker`."
    , "- Scaffold new code cleanly with `haskavel make:controller`, `haskavel make:request`, `haskavel make:model`, and `haskavel make:job`."
    , "- Inspect registered commands with `haskavel list --json`, routes with `haskavel route:list --json`, and skills with `haskavel skills:check --json`."
    ]
