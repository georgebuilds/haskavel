module Haskavel.Contract.TypeScript (
  SomeManualContract (..),
  ManualFixtureError (..),
  ContractEmitError (..),
  GeneratedFiles (..),
  DriftEntry (..),
  renderTsType,
  normalizeDecls,
  manualOverrideFixtures,
  verifyManualFixtures,
  renderScalarsTs,
  renderPatchTs,
  renderTypeScriptModule,
  renderContractManifestJson,
  generateAllContractFiles,
  writeGeneratedFiles,
  checkGeneratedFiles,
  encodePrettySortedJson,
) where

import Data.Aeson (Value (..), object, (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Types (parseEither)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.Foldable (toList)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Haskavel.Contract (
  FieldSpec (..),
  ManualContractMeta (..),
  SomeManualContract (..),
  TsDecl (..),
  TsType (..),
  VariantTs (..),
  encodePrettySortedJson,
 )
import Haskavel.Routing (RouteMeta, renderRoutesTs)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath (isAbsolute, (</>))

data ManualFixtureError
  = MissingManualFixture !Text !FilePath
  | EmptyGoldenSamples !Text !FilePath
  | InvalidFixtureJson !Text !FilePath !String
  | ManualDecodeFailed !Text !FilePath !String
  | ManualRoundTripMismatch !Text !FilePath !Value !Value
  | UnregisteredManualDecl !Text !FilePath
  deriving stock (Eq, Show)

data ContractEmitError
  = ConflictingDeclDefinition !Text !TsDecl !TsDecl
  deriving stock (Eq, Show)

data GeneratedFiles = GeneratedFiles
  { scalarsTs :: !Text
  , patchTs :: !Text
  , typesTs :: !Text
  , routesTs :: !Text
  , manifestJson :: !LazyByteString
  }
  deriving stock (Eq, Show)

data DriftEntry = DriftEntry
  { driftFile :: !FilePath
  , driftReason :: !Text
  }
  deriving stock (Eq, Show)

renderTsType :: TsType -> Text
renderTsType ts =
  case ts of
    TsString -> "string"
    TsNumber -> "number"
    TsBoolean -> "boolean"
    TsNullable inner -> renderTsType inner <> " | null"
    TsArray inner ->
      case inner of
        TsNullable _ -> "ReadonlyArray<" <> renderTsType inner <> ">"
        TsArray _ -> "ReadonlyArray<" <> renderTsType inner <> ">"
        TsNamed name
          | "|" `T.isInfixOf` name || "&" `T.isInfixOf` name ->
              "ReadonlyArray<" <> name <> ">"
        _ -> "readonly " <> renderTsType inner <> "[]"
    TsRecord inner -> "Readonly<Record<string, " <> renderTsType inner <> ">>"
    TsNamed name -> name
    TsLiteral lit -> "\"" <> lit <> "\""

declName :: TsDecl -> Text
declName (TsBrandedId n) = n
declName (TsInterface n _) = n
declName (TsTaggedUnion n _ _) = n
declName (TsManualOverride n _ _) = n

declKindRank :: TsDecl -> Int
declKindRank (TsBrandedId _) = 0
declKindRank (TsTaggedUnion _ _ _) = 1
declKindRank (TsInterface _ _) = 2
declKindRank (TsManualOverride _ _ _) = 3

canonicalSortDecls :: [TsDecl] -> [TsDecl]
canonicalSortDecls = sortOn (\d -> (declKindRank d, declName d))

{- | Deduplicates identical TsDecl entries, fails if two declarations claim the
same name with conflicting definitions, and sorts canonically by kind rank then name.
-}
normalizeDecls :: [TsDecl] -> Either ContractEmitError [TsDecl]
normalizeDecls raw = do
  dedupMap <- foldl step (Right Map.empty) raw
  Right (canonicalSortDecls (Map.elems dedupMap))
  where
    step ::
      Either ContractEmitError (Map Text TsDecl) -> TsDecl -> Either ContractEmitError (Map Text TsDecl)
    step acc d = do
      m <- acc
      let n = declName d
      case Map.lookup n m of
        Nothing -> Right (Map.insert n d m)
        Just existing
          | existing == d -> Right m
          | otherwise -> Left (ConflictingDeclDefinition n existing d)

manualOverrideFixtures :: [TsDecl] -> [(Text, FilePath)]
manualOverrideFixtures decls =
  let sorted =
        case normalizeDecls decls of
          Right ds -> ds
          Left _ -> canonicalSortDecls decls
   in [(n, fp) | TsManualOverride n _ fp <- sorted]

{- | Cross-checks every TsManualOverride discovered in the contract AST against
the registered SomeManualContract list, checks golden file existence and non-empty
goldenSamples, parses the golden JSON, and verifies decode + encode round-trip.
-}
verifyManualFixtures ::
  FilePath ->
  [TsDecl] ->
  [SomeManualContract] ->
  IO (Either [ManualFixtureError] ())
verifyManualFixtures baseDir decls registered = do
  let astOverrides = [(n, fp) | TsManualOverride n _ fp <- dedupeByName decls]
      registeredNames = Set.fromList [meta.tsTypeName | SomeManualContract meta <- registered]
      unregisteredErrs =
        [ UnregisteredManualDecl name fp
        | (name, fp) <- astOverrides
        , not (Set.member name registeredNames)
        ]
  perContractErrs <- concat <$> traverse verifyOne registered
  let allErrs = unregisteredErrs <> perContractErrs
  pure (if null allErrs then Right () else Left allErrs)
  where
    dedupeByName :: [TsDecl] -> [TsDecl]
    dedupeByName = Map.elems . Map.fromList . map (\d -> (declName d, d))

    verifyOne :: SomeManualContract -> IO [ManualFixtureError]
    verifyOne (SomeManualContract meta) = do
      let relPath = meta.fixtureRelPath
          fullPath = if isAbsolute relPath then relPath else baseDir </> relPath
          sampleErrs =
            [ EmptyGoldenSamples meta.tsTypeName relPath
            | null meta.goldenSamples
            ]
      exists <- doesFileExist fullPath
      if not exists
        then pure (MissingManualFixture meta.tsTypeName relPath : sampleErrs)
        else
          if not (null sampleErrs)
            then pure sampleErrs
            else do
              rawBytes <- LBS.readFile fullPath
              case Aeson.eitherDecode @Value rawBytes of
                Left parseErr ->
                  pure [InvalidFixtureJson meta.tsTypeName relPath parseErr]
                Right fixtureVal ->
                  pure (verifySamples meta fixtureVal)

    verifySamples :: (Eq a, Show a) => ManualContractMeta a -> Value -> [ManualFixtureError]
    verifySamples meta fixtureVal =
      let relPath = meta.fixtureRelPath
          samples = meta.goldenSamples
       in case samples of
            [singleSample] ->
              let candidateVals =
                    case fixtureVal of
                      Array vec
                        | [onlyElem] <- toList vec
                        , Left _ <- parseEither meta.decodeManual fixtureVal
                        , Right _ <- parseEither meta.decodeManual onlyElem ->
                            [onlyElem]
                      _ -> [fixtureVal]
               in concat (zipWith (checkPair meta) [singleSample] candidateVals)
            manySamples ->
              case fixtureVal of
                Array vec ->
                  let vals = toList vec
                   in if length vals /= length manySamples
                        then
                          [ InvalidFixtureJson
                              meta.tsTypeName
                              relPath
                              ( "Golden fixture array length ("
                                  <> show (length vals)
                                  <> ") does not match goldenSamples length ("
                                  <> show (length manySamples)
                                  <> ")"
                              )
                          ]
                        else concat (zipWith (checkPair meta) manySamples vals)
                other ->
                  [ ManualRoundTripMismatch
                      meta.tsTypeName
                      relPath
                      other
                      (Aeson.toJSON (map meta.encodeManual manySamples))
                  ]

    checkPair :: (Eq a, Show a) => ManualContractMeta a -> a -> Value -> [ManualFixtureError]
    checkPair meta sample goldenVal =
      let encoded = meta.encodeManual sample
       in case parseEither meta.decodeManual goldenVal of
            Left err ->
              [ManualDecodeFailed meta.tsTypeName meta.fixtureRelPath err]
            Right decoded
              | decoded /= sample ->
                  [ ManualDecodeFailed
                      meta.tsTypeName
                      meta.fixtureRelPath
                      ( "Decoded value "
                          <> show decoded
                          <> " did not match golden sample "
                          <> show sample
                      )
                  ]
              | encoded /= goldenVal ->
                  [ManualRoundTripMismatch meta.tsTypeName meta.fixtureRelPath goldenVal encoded]
              | otherwise -> []

renderScalarsTs :: Text
renderScalarsTs =
  T.unlines
    [ "// Generated in resources/js/generated/scalars.ts by `haskavel contract:generate`"
    , "// DO NOT EDIT MANUALLY. Source of truth: Haskavel.Contract.TypeScript."
    , ""
    , "export type IsoDate = string;"
    , "export type Rfc3339Utc = string;"
    , "export type DecimalIntString = string;"
    , ""
    , "export interface CalendarDateParts {"
    , "  readonly year: number;"
    , "  readonly month: number;"
    , "  readonly day: number;"
    , "}"
    , ""
    , "export function parseIsoDate(raw: IsoDate): CalendarDateParts {"
    , "  const match = /^(\\d{4})-(\\d{2})-(\\d{2})$/.exec(raw);"
    , "  if (!match) {"
    , "    throw new Error(`Invalid ISO calendar date: ${raw}`);"
    , "  }"
    , "  const year = Number(match[1]);"
    , "  const month = Number(match[2]);"
    , "  const day = Number(match[3]);"
    , "  const check = new Date(0);"
    , "  check.setUTCFullYear(year, month - 1, day);"
    , "  if ("
    , "    check.getUTCFullYear() !== year ||"
    , "    check.getUTCMonth() !== month - 1 ||"
    , "    check.getUTCDate() !== day"
    , "  ) {"
    , "    throw new Error(`Invalid ISO calendar date: ${raw}`);"
    , "  }"
    , "  return { year, month, day };"
    , "}"
    , ""
    , "export function parseRfc3339Utc(raw: Rfc3339Utc): Date {"
    , "  const parsed = new Date(raw);"
    , "  if (Number.isNaN(parsed.getTime())) {"
    , "    throw new Error(`Invalid RFC 3339 timestamp: ${raw}`);"
    , "  }"
    , "  return parsed;"
    , "}"
    , ""
    , "export function parseDecimalBigInt(raw: DecimalIntString): bigint {"
    , "  if (!/^-?(?:0|[1-9]\\d*)$/.test(raw)) {"
    , "    throw new Error(`Invalid decimal integer string: ${raw}`);"
    , "  }"
    , "  return BigInt(raw);"
    , "}"
    , ""
    , "// Unwraps nominal string brands (PostId, UserId, TeamSlug) when checking raw JSON literals."
    , "export type WireShape<T> = T extends string & { readonly __brand: string }"
    , "  ? string"
    , "  : T extends readonly (infer U)[]"
    , "    ? readonly WireShape<U>[]"
    , "    : T extends object"
    , "      ? { readonly [K in keyof T]: WireShape<T[K]> }"
    , "      : T;"
    ]

renderPatchTs :: Text
renderPatchTs =
  T.unlines
    [ "// Generated in resources/js/generated/patch.ts by `haskavel contract:generate`"
    , "// DO NOT EDIT MANUALLY. Source of truth: Haskavel.Contract.TypeScript."
    , ""
    , "export type PatchFieldState<T> ="
    , "  | { readonly tag: \"keep\" }"
    , "  | { readonly tag: \"clear\" }"
    , "  | { readonly tag: \"set\"; readonly value: T };"
    , ""
    , "export function patchKeep<T>(): PatchFieldState<T> {"
    , "  return { tag: \"keep\" };"
    , "}"
    , ""
    , "export function patchClear<T>(): PatchFieldState<T> {"
    , "  return { tag: \"clear\" };"
    , "}"
    , ""
    , "export function patchSet<T>(value: T): PatchFieldState<T> {"
    , "  return { tag: \"set\", value };"
    , "}"
    , ""
    , "/**"
    , " * Computes a PatchFieldState from an initial server nullable value, a current"
    , " * draft value, and an explicit user clear flag."
    , " */"
    , "export function diffNullableField<T>("
    , "  initialValue: T | null,"
    , "  draftValue: T | null,"
    , "  explicitlyCleared: boolean,"
    , "): PatchFieldState<T> {"
    , "  if (explicitlyCleared) {"
    , "    return patchClear<T>();"
    , "  }"
    , "  if (draftValue === initialValue) {"
    , "    return patchKeep<T>();"
    , "  }"
    , "  if (draftValue === null) {"
    , "    return patchClear<T>();"
    , "  }"
    , "  return patchSet(draftValue);"
    , "}"
    , ""
    , "/**"
    , " * Assigns a PatchFieldState onto a mutable JSON payload object while respecting"
    , " * exactOptionalPropertyTypes:"
    , " *   * keep  -> omits key completely (does not write `undefined`)"
    , " *   * clear -> assigns explicit `null`"
    , " *   * set   -> assigns `state.value`"
    , " */"
    , "export function applyPatchField<"
    , "  Obj extends Record<string, unknown>,"
    , "  Key extends string,"
    , "  T,"
    , ">(target: Obj, key: Key, state: PatchFieldState<T>): void {"
    , "  if (state.tag === \"keep\") {"
    , "    delete target[key];"
    , "  } else if (state.tag === \"clear\") {"
    , "    (target as Record<string, unknown>)[key] = null;"
    , "  } else {"
    , "    (target as Record<string, unknown>)[key] = state.value;"
    , "  }"
    , "}"
    ]

collectScalarImports :: [TsDecl] -> [Text]
collectScalarImports decls =
  let scalarNames = Set.fromList ["DecimalIntString", "IsoDate", "Rfc3339Utc"]
      used = foldr collectDecl Set.empty decls
   in Set.toAscList (Set.intersection scalarNames used)
  where
    collectDecl (TsInterface _ fs) acc = foldr (collectType . (.fieldType)) acc fs
    collectDecl (TsTaggedUnion _ _ vs) acc =
      foldr (\v a -> foldr (collectType . (.fieldType)) a v.variantFields) acc vs
    collectDecl _ acc = acc

    collectType (TsNamed n) acc = Set.insert n acc
    collectType (TsNullable t) acc = collectType t acc
    collectType (TsArray t) acc = collectType t acc
    collectType (TsRecord t) acc = collectType t acc
    collectType _ acc = acc

renderField :: FieldSpec -> Text
renderField f =
  let opt = if f.fieldOptional then "?" else ""
   in "  readonly " <> f.fieldName <> opt <> ": " <> renderTsType f.fieldType <> ";"

renderDecl :: Set Text -> TsDecl -> Text
renderDecl inertiaPages decl =
  case decl of
    TsBrandedId name ->
      "export type " <> name <> " = string & { readonly __brand: \"" <> name <> "\" };\n"
    TsInterface name fields ->
      let extraShared =
            if Set.member name inertiaPages
              then
                [ "  readonly errors: Readonly<Record<string, string>>;"
                , "  readonly flash: { readonly success: string | null; readonly notice: string | null; readonly error: string | null; readonly oldInput: Readonly<Record<string, string>> };"
                , "  readonly csrfToken: string;"
                ]
              else []
          body = T.unlines (map renderField fields <> extraShared)
       in "export interface " <> name <> " {\n" <> body <> "}\n"
    TsTaggedUnion name tagField variants ->
      let renderVariant v =
            let tagProp = "readonly " <> tagField <> ": \"" <> v.variantTag <> "\""
                restProps =
                  [ "readonly "
                      <> f.fieldName
                      <> (if f.fieldOptional then "?" else "")
                      <> ": "
                      <> renderTsType f.fieldType
                  | f <- v.variantFields
                  ]
             in "  | { " <> T.intercalate "; " (tagProp : restProps) <> " }"
       in "export type " <> name <> " =\n" <> T.unlines (map renderVariant variants)
    TsManualOverride name defText fixturePath ->
      "// MANUAL CONTRACT OVERRIDE (verified by golden fixture: "
        <> T.pack fixturePath
        <> ")\nexport type "
        <> name
        <> " = "
        <> defText
        <> ";\n"

renderTypeScriptModule :: Set Text -> [TsDecl] -> Text
renderTypeScriptModule inertiaPages rawDecls =
  let decls =
        case normalizeDecls rawDecls of
          Right ds -> ds
          Left _ -> canonicalSortDecls (Map.elems (Map.fromList [(declName d, d) | d <- rawDecls]))
      scalars = collectScalarImports decls
      header =
        [ "// Generated in resources/js/generated/types.ts by `haskavel contract:generate`"
        , "// DO NOT EDIT MANUALLY. Source of truth: Haskavel.Contract definitions in app/."
        ]
          <> [ "import type { " <> T.intercalate ", " scalars <> " } from \"./scalars\";"
             | not (null scalars)
             ]
   in T.unlines header <> "\n" <> T.intercalate "\n" (map (renderDecl inertiaPages) decls)

renderContractManifestJson :: [(Text, Text)] -> [TsDecl] -> LazyByteString
renderContractManifestJson pages rawDecls =
  let decls =
        case normalizeDecls rawDecls of
          Right ds -> ds
          Left _ -> canonicalSortDecls (Map.elems (Map.fromList [(declName d, d) | d <- rawDecls]))
      sortedPages = sortOn fst pages
      toEntry :: TsDecl -> Value
      toEntry d =
        case d of
          TsBrandedId n ->
            object ["kind" .= ("brandedId" :: Text), "manualOverride" .= False, "name" .= n]
          TsInterface n fs ->
            object
              [ "fieldCount" .= length fs
              , "kind" .= ("interface" :: Text)
              , "manualOverride" .= False
              , "name" .= n
              ]
          TsTaggedUnion n _ vs ->
            object
              [ "kind" .= ("taggedUnion" :: Text)
              , "manualOverride" .= False
              , "name" .= n
              , "variantCount" .= length vs
              ]
          TsManualOverride n _ fp ->
            object
              [ "fixturePath" .= T.pack fp
              , "kind" .= ("manualOverride" :: Text)
              , "manualOverride" .= True
              , "name" .= n
              ]
      pageEntries =
        [ object ["component" .= comp, "propsContract" .= propsContract]
        | (comp, propsContract) <- sortedPages
        ]
      manualEntries =
        [ object ["fixturePath" .= T.pack fp, "name" .= n]
        | (n, fp) <- manualOverrideFixtures decls
        ]
   in encodePrettySortedJson $
        object
          [ "contracts" .= map toEntry decls
          , "generator" .= ("haskavel contract:generate" :: Text)
          , "manualOverrides" .= manualEntries
          , "pages" .= pageEntries
          , "schemaVersion" .= (1 :: Int)
          ]

generateAllContractFiles ::
  [(Text, Text)] ->
  [TsDecl] ->
  [RouteMeta] ->
  Either ContractEmitError GeneratedFiles
generateAllContractFiles pages rawDecls routes = do
  decls <- normalizeDecls rawDecls
  let pagePropsNames = Set.fromList (map snd pages)
  Right
    GeneratedFiles
      { scalarsTs = renderScalarsTs
      , patchTs = renderPatchTs
      , typesTs = renderTypeScriptModule pagePropsNames decls
      , routesTs = renderRoutesTs routes
      , manifestJson = renderContractManifestJson pages decls
      }

generatedFilePairs :: FilePath -> GeneratedFiles -> [(FilePath, BS.ByteString)]
generatedFilePairs outDir files =
  [ (outDir </> "scalars.ts", TE.encodeUtf8 files.scalarsTs)
  , (outDir </> "patch.ts", TE.encodeUtf8 files.patchTs)
  , (outDir </> "types.ts", TE.encodeUtf8 files.typesTs)
  , (outDir </> "routes.ts", TE.encodeUtf8 files.routesTs)
  , (outDir </> "manifest.json", LBS.toStrict files.manifestJson)
  ]

writeGeneratedFiles :: FilePath -> GeneratedFiles -> IO [FilePath]
writeGeneratedFiles outDir files = do
  createDirectoryIfMissing True outDir
  let pairs = generatedFilePairs outDir files
  mapM_ (uncurry BS.writeFile) pairs
  pure (map fst pairs)

checkGeneratedFiles :: FilePath -> GeneratedFiles -> IO [DriftEntry]
checkGeneratedFiles outDir files =
  concat <$> traverse checkOne (generatedFilePairs outDir files)
  where
    checkOne (path, expected) = do
      exists <- doesFileExist path
      if not exists
        then pure [DriftEntry {driftFile = path, driftReason = "missing"}]
        else do
          actual <- BS.readFile path
          if actual == expected
            then pure []
            else pure [DriftEntry {driftFile = path, driftReason = "out-of-date"}]
