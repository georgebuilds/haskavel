module Framework.Contract.TypeScript
  ( renderTsType
  , dedupeDecls
  , manualOverrideFixtures
  , renderTypeScriptModule
  , renderContractManifestJson
  ) where

import Data.Aeson (Value, object, (.=))
import Data.Aeson qualified as Aeson
import Data.ByteString.Lazy (LazyByteString)
import Data.List (nubBy)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Framework.Contract (FieldSpec (..), TsDecl (..), TsType (..), VariantTs (..))

renderTsType :: TsType -> Text
renderTsType ts =
  case ts of
    TsString         -> "string"
    TsNumber         -> "number"
    TsBoolean        -> "boolean"
    TsNullable inner -> renderTsType inner <> " | null"
    TsArray inner    -> "readonly " <> renderTsType inner <> "[]"
    TsRecord inner   -> "Readonly<Record<string, " <> renderTsType inner <> ">>"
    TsNamed name     -> name
    TsLiteral lit    -> "\"" <> lit <> "\""

declName :: TsDecl -> Text
declName (TsBrandedId n)          = n
declName (TsInterface n _)        = n
declName (TsTaggedUnion n _ _)    = n
declName (TsManualOverride n _ _) = n

dedupeDecls :: [TsDecl] -> [TsDecl]
dedupeDecls = nubBy (\a b -> declName a == declName b)

manualOverrideFixtures :: [TsDecl] -> [(Text, FilePath)]
manualOverrideFixtures decls =
  [(n, fp) | TsManualOverride n _ fp <- dedupeDecls decls]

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

    collectType (TsNamed n) acc    = Set.insert n acc
    collectType (TsNullable t) acc = collectType t acc
    collectType (TsArray t) acc    = collectType t acc
    collectType (TsRecord t) acc   = collectType t acc
    collectType _ acc              = acc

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
                , "  readonly flash: { readonly success: string | null; readonly error: string | null };"
                , "  readonly csrfToken: string;"
                ]
              else []
          body = T.unlines (map renderField fields <> extraShared)
       in "export interface " <> name <> " {\n" <> body <> "}\n"
    TsTaggedUnion name tagField variants ->
      let renderVariant v =
            let tagProp = "readonly " <> tagField <> ": \"" <> v.variantTag <> "\""
                restProps =
                  [ "readonly " <> f.fieldName <> (if f.fieldOptional then "?" else "") <> ": " <> renderTsType f.fieldType
                  | f <- v.variantFields
                  ]
             in "  | { " <> T.intercalate "; " (tagProp : restProps) <> " }"
       in "export type " <> name <> " =\n" <> T.unlines (map renderVariant variants)
    TsManualOverride name defText fixturePath ->
      "// MANUAL CONTRACT OVERRIDE (unverified by structural derivation; fixture: "
        <> T.pack fixturePath
        <> ")\nexport type "
        <> name
        <> " = "
        <> defText
        <> ";\n"

renderTypeScriptModule :: Set Text -> [TsDecl] -> Text
renderTypeScriptModule inertiaPages rawDecls =
  let decls = dedupeDecls rawDecls
      scalars = collectScalarImports decls
      header =
        [ "// Generated in resources/js/generated/types.ts by `cabal run contract-gen`"
        , "// DO NOT EDIT MANUALLY. Source of truth: Framework.Contract definitions in app/."
        ]
          <> [ "import type { " <> T.intercalate ", " scalars <> " } from \"./scalars\";"
             | not (null scalars)
             ]
   in T.unlines header <> "\n" <> T.intercalate "\n" (map (renderDecl inertiaPages) decls)

renderContractManifestJson :: [TsDecl] -> LazyByteString
renderContractManifestJson rawDecls =
  let decls = dedupeDecls rawDecls
      toEntry :: TsDecl -> Value
      toEntry d =
        case d of
          TsBrandedId n ->
            object ["name" .= n, "kind" .= ("brandedId" :: Text), "manualOverride" .= False]
          TsInterface n fs ->
            object ["name" .= n, "kind" .= ("interface" :: Text), "fieldCount" .= length fs, "manualOverride" .= False]
          TsTaggedUnion n _ vs ->
            object ["name" .= n, "kind" .= ("taggedUnion" :: Text), "variantCount" .= length vs, "manualOverride" .= False]
          TsManualOverride n _ fp ->
            object ["name" .= n, "kind" .= ("manualOverride" :: Text), "manualOverride" .= True, "fixturePath" .= T.pack fp]
   in Aeson.encode $
        object
          [ "schemaVersion" .= (1 :: Int)
          , "generator" .= ("spike-app:contract-gen" :: Text)
          , "contracts" .= map toEntry decls
          , "manualOverrides"
              .= [ object ["name" .= n, "fixturePath" .= T.pack fp]
                 | (n, fp) <- manualOverrideFixtures decls
                 ]
          ]
