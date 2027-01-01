{- |
Module      : Haskavel.OAuth.Config
Description : Typed OAuth2 and OIDC provider configuration, startup validation, and secret redaction.
License     : MIT

Decodes OAuth2/OIDC configuration fail-closed with strict startup guards:
@response_mode=form_post@ is rejected at startup (exit code 2), @redirect_uri@
is derived strictly from @APP_BASE_URL@, and client secrets are wrapped in
'Secret' and redacted from all diagnostic output.
-}
module Haskavel.OAuth.Config (
  oauthDriverVersion,
  OAuthProviderKind (..),
  OAuthResponseMode (..),
  OAuthAccountLinkingPolicy (..),
  OAuthProviderConfig (..),
  OAuthConfig (..),
  defaultOAuthConfig,
  isOAuthRequested,
  parseOAuthConfig,
  parseOAuthConfigForMode,
  oauthProvidersFromList,
  checkOAuthProviders,
  lookupOAuthProvider,
  buildOAuthRedirectUri,
  renderRedactedOAuthSummary,
) where

import Control.Monad (void)
import Data.ByteString (ByteString)
import Data.Char (isAsciiLower, isDigit)
import Data.List (nub, (\\))
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (NominalDiffTime)
import Haskavel.Config (
  AppEnvMode (..),
  ConfigError (..),
  ConfigErrorKind (..),
  ConfigSource (..),
  ConfigSourceKind (..),
 )
import Haskavel.Config.Secret (Secret, mkSecret)
import Haskavel.OAuth.IdTokenAlgorithm (supportedIdTokenAlgorithms)
import Haskavel.OAuth.IdTokenPolicy (
  IdTokenPolicy,
  allowOnly,
  defaultIdTokenPolicy,
  idTokenAlgorithmName,
  parseIdTokenAlgorithm,
 )
import Text.Read (readMaybe)

-- | Package version string synchronized with release checks.
oauthDriverVersion :: Text
oauthDriverVersion = "haskavel-oauth/0.3.0.2"

data OAuthProviderKind
  = OAuthProviderGitHub
  | OAuthProviderGoogle
  | OAuthProviderOidc
  deriving stock (Eq, Ord, Show)

data OAuthResponseMode
  = OAuthResponseModeQuery
  | OAuthResponseModeFormPost
  deriving stock (Eq, Ord, Show)

data OAuthAccountLinkingPolicy
  = -- | Default: never auto-link on email match; authenticated user must initiate POST /auth/oauth/:provider/link.
    OAuthManualLinkOnly
  | -- | Opt-in: auto-link ONLY when both local account email_verified_at IS NOT NULL and provider email_verified == True; clears local password_hash and revokes old sessions.
    OAuthVerifiedEmailClearPassword
  | -- | Opt-in: require explicit local password re-authentication before linking a verified-email match.
    OAuthVerifiedEmailRequireReauth
  deriving stock (Eq, Ord, Show)

data OAuthProviderConfig = OAuthProviderConfig
  { providerName :: !Text
  , providerKind :: !OAuthProviderKind
  , clientId :: !Text
  , clientSecret :: !(Secret ByteString)
  , authorizationEndpoint :: !Text
  , tokenEndpoint :: !Text
  , userInfoEndpoint :: !(Maybe Text)
  , emailsEndpoint :: !(Maybe Text)
  , expectedIssuer :: !(Maybe Text)
  , jwksUri :: !(Maybe Text)
  , idTokenPolicy :: !IdTokenPolicy
  -- ^ Signature algorithms accepted on ID tokens. 'OAuthProviderGitHub' does not verify ID tokens, so it must have 'defaultIdTokenPolicy'.
  , trustedAudiences :: ![Text]
  -- ^ Audiences that an ID token may name in addition to 'clientId'. Usually empty, and always empty for 'OAuthProviderGitHub'.
  , scopes :: ![Text]
  , responseMode :: !OAuthResponseMode
  , allowInsecureHttpForLocalTest :: !Bool
  }

instance Show OAuthProviderConfig where
  show p =
    "OAuthProviderConfig {providerName = "
      <> show p.providerName
      <> ", providerKind = "
      <> show p.providerKind
      <> ", clientId = "
      <> show p.clientId
      <> ", clientSecret = <redacted>"
      <> ", authorizationEndpoint = "
      <> show p.authorizationEndpoint
      <> ", tokenEndpoint = "
      <> show p.tokenEndpoint
      <> ", userInfoEndpoint = "
      <> show p.userInfoEndpoint
      <> ", emailsEndpoint = "
      <> show p.emailsEndpoint
      <> ", expectedIssuer = "
      <> show p.expectedIssuer
      <> ", jwksUri = "
      <> show p.jwksUri
      <> ", idTokenPolicy = "
      <> show p.idTokenPolicy
      <> ", trustedAudiences = "
      <> show p.trustedAudiences
      <> ", scopes = "
      <> show p.scopes
      <> ", responseMode = "
      <> show p.responseMode
      <> ", allowInsecureHttpForLocalTest = "
      <> show p.allowInsecureHttpForLocalTest
      <> "}"

data OAuthConfig = OAuthConfig
  { oauthEnabled :: !Bool
  , oauthAppBaseUrl :: !Text
  , oauthProviders :: !(Map Text OAuthProviderConfig)
  -- ^ The providers by lowercase name. Build it with 'oauthProvidersFromList'.
  , oauthLinkingPolicy :: !OAuthAccountLinkingPolicy
  , oauthAttemptTtlSeconds :: !NominalDiffTime
  , oauthRecentAuthWindowSeconds :: !NominalDiffTime
  , oauthClockSkewSeconds :: !NominalDiffTime
  , oauthMountPath :: ![Text]
  , oauthPostLoginRedirect :: !Text
  , oauthPostLinkRedirect :: !Text
  , oauthPostUnlinkRedirect :: !Text
  , oauthErrorRedirect :: !Text
  }
  deriving stock (Show)

defaultOAuthConfig :: Text -> OAuthConfig
defaultOAuthConfig appBaseUrl =
  OAuthConfig
    { oauthEnabled = False
    , oauthAppBaseUrl = stripTrailingSlash (T.strip appBaseUrl)
    , oauthProviders = Map.empty
    , oauthLinkingPolicy = OAuthManualLinkOnly
    , oauthAttemptTtlSeconds = 600
    , oauthRecentAuthWindowSeconds = 900
    , oauthClockSkewSeconds = 60
    , oauthMountPath = ["auth", "oauth"]
    , oauthPostLoginRedirect = "/"
    , oauthPostLinkRedirect = "/settings/security"
    , oauthPostUnlinkRedirect = "/settings/security"
    , oauthErrorRedirect = "/login"
    }

stripTrailingSlash :: Text -> Text
stripTrailingSlash t =
  case T.unsnoc t of
    Just (prefix, '/') -> stripTrailingSlash prefix
    _ -> t

parseOAuthEnabledFlag :: ConfigSource -> Either [ConfigError] (Maybe Bool)
parseOAuthEnabledFlag src =
  case src.lookupConfigKey "OAUTH_ENABLED" of
    Nothing -> Right Nothing
    Just (source, raw) ->
      case T.toLower (T.strip raw) of
        "" -> Right Nothing
        "true" -> Right (Just True)
        "1" -> Right (Just True)
        "yes" -> Right (Just True)
        "false" -> Right (Just False)
        "0" -> Right (Just False)
        "no" -> Right (Just False)
        bad ->
          Left
            [ ConfigError
                { errKind = InvalidEnvValue
                , errKey = "OAUTH_ENABLED"
                , errSource = source
                , errExpected = "true, 1, yes, false, 0, or no"
                , errMessage = "Invalid OAUTH_ENABLED value '" <> bad <> "'"
                , errRedacted = False
                }
            ]

-- | Returns True when OAuth is enabled or provider credentials are populated without OAUTH_ENABLED=false.
isOAuthRequested :: ConfigSource -> Bool
isOAuthRequested src =
  let hasAnyProviderKey =
        any
          ( \k ->
              case src.lookupConfigKey k of
                Just (_, raw) -> not (T.null (T.strip raw))
                Nothing -> False
          )
          [ "OAUTH_GITHUB_CLIENT_ID"
          , "OAUTH_GOOGLE_CLIENT_ID"
          , "OAUTH_OIDC_CLIENT_ID"
          ]
   in case parseOAuthEnabledFlag src of
        Right (Just False) -> False
        Right (Just True) -> True
        Right Nothing -> hasAnyProviderKey
        Left _ -> True

-- | The form of a provider name in URLs and in the map of providers.
providerSlug :: Text -> Text
providerSlug = T.toLower . T.strip

{- | Builds the map for 'oauthProviders' and refuses providers with the same name.
Use it instead of 'Map.fromList', which keeps only the last one without an error, so
the other provider and its ID token settings are lost. Names are compared as they
appear in URLs, so @Google@ and @google@ are the same name.
-}
oauthProvidersFromList ::
  [OAuthProviderConfig] -> Either [ConfigError] (Map Text OAuthProviderConfig)
oauthProvidersFromList providers =
  case duplicateProviderNames providers of
    [] -> Right (Map.fromList [(providerSlug p.providerName, p) | p <- providers])
    names -> Left (duplicateProviderError "oauthProviders" SourceDefault <$> names)

{- | Refuses an enabled configuration in which two providers have the same name.
'Haskavel.OAuth.Routes.defaultOAuthRuntime', 'Haskavel.OAuth.Routes.oauthWaiMount', and
'Haskavel.OAuth.Extension.oauthExtensionWithConfig' call it. Call it at startup if your
code does not use any of them.

It sees only what the map contains. If 'Map.fromList' or 'Map.insert' already replaced
a provider, this check cannot find it. 'oauthProvidersFromList' can.
-}
checkOAuthProviders :: OAuthConfig -> Either [ConfigError] ()
checkOAuthProviders cfg
  | cfg.oauthEnabled = void (oauthProvidersFromList (Map.elems cfg.oauthProviders))
  | otherwise = Right ()

duplicateProviderNames :: [OAuthProviderConfig] -> [Text]
duplicateProviderNames providers = nub (names \\ nub names)
  where
    names = [providerSlug p.providerName | p <- providers]

duplicateProviderError :: Text -> ConfigSourceKind -> Text -> ConfigError
duplicateProviderError key source name =
  ConfigError
    { errKind = InvalidEnvValue
    , errKey = key
    , errSource = source
    , errExpected = "a different name for each configured OAuth provider"
    , errMessage = "More than one configured OAuth provider has the name " <> T.pack (show name)
    , errRedacted = False
    }

-- | Looks up a configured provider by lowercase slug.
lookupOAuthProvider :: Text -> OAuthConfig -> Maybe OAuthProviderConfig
lookupOAuthProvider slug cfg = Map.lookup (providerSlug slug) cfg.oauthProviders

{- | Constructs the callback @redirect_uri@ strictly from the configured
@APP_BASE_URL@ and provider slug (never from incoming HTTP Host or forwarded headers).
-}
buildOAuthRedirectUri :: OAuthConfig -> Text -> Text
buildOAuthRedirectUri cfg name =
  let base = stripTrailingSlash (T.strip cfg.oauthAppBaseUrl)
      mountSegs = T.intercalate "/" cfg.oauthMountPath
   in base <> "/" <> mountSegs <> "/" <> providerSlug name <> "/callback"

parseOAuthConfig :: ConfigSource -> Either [ConfigError] OAuthConfig
parseOAuthConfig src =
  let mode =
        case src.lookupConfigKey "APP_ENV" of
          Just (_, raw) ->
            case T.toLower (T.strip raw) of
              "production" -> Production
              "prod" -> Production
              "test" -> Test
              _ -> Development
          Nothing -> Development
   in parseOAuthConfigForMode mode src

parseOAuthConfigForMode :: AppEnvMode -> ConfigSource -> Either [ConfigError] OAuthConfig
parseOAuthConfigForMode mode src =
  let (baseUrlKey, baseUrlSource, baseUrl) =
        case src.lookupConfigKey "APP_BASE_URL" of
          Just (s, raw) | not (T.null (T.strip raw)) -> ("APP_BASE_URL", s, stripTrailingSlash (T.strip raw))
          _ ->
            case src.lookupConfigKey "APP_URL" of
              Just (s, raw) | not (T.null (T.strip raw)) -> ("APP_URL", s, stripTrailingSlash (T.strip raw))
              _ -> ("APP_BASE_URL", SourceDefault, "http://127.0.0.1:3000")
   in case parseOAuthEnabledFlag src of
        Left flagErrs -> Left flagErrs
        Right (Just False) -> Right (defaultOAuthConfig baseUrl)
        Right mExplicitFlag ->
          let requested =
                case mExplicitFlag of
                  Just True -> True
                  _ -> isOAuthRequested src
              baseUrlErrs =
                if requested && not (isValidBaseUrl mode baseUrl)
                  then
                    [ ConfigError
                        { errKind = InvalidEnvValue
                        , errKey = baseUrlKey
                        , errSource = baseUrlSource
                        , errExpected =
                            if mode == Production
                              then "https:// absolute origin"
                              else "http:// or https:// absolute origin"
                        , errMessage =
                            baseUrlKey
                              <> " must be an absolute "
                              <> (if mode == Production then "https://" else "http(s)://")
                              <> " origin when OAuth is enabled"
                        , errRedacted = False
                        }
                    ]
                  else []
              eResponseMode = parseResponseMode src "OAUTH_RESPONSE_MODE"
              eLinkingPolicy = parseLinkingPolicy src
              eAttemptTtl = parsePositiveSeconds src "OAUTH_ATTEMPT_TTL_SECONDS" 600 60 1800
              eRecentWindow = parsePositiveSeconds src "OAUTH_RECENT_AUTH_WINDOW_SECONDS" 900 60 86400
              eGh = parseGitHubProvider mode src
              eGoogle = parseGoogleProvider mode src
              eOidc = parseGenericOidcProvider mode src
           in if not requested
                then case eResponseMode of
                  Left errs -> Left errs
                  Right _ -> Right (defaultOAuthConfig baseUrl)
                else
                  let errs =
                        baseUrlErrs
                          <> either id (const []) eResponseMode
                          <> either id (const []) eLinkingPolicy
                          <> either id (const []) eAttemptTtl
                          <> either id (const []) eRecentWindow
                          <> either id (const []) eGh
                          <> either id (const []) eGoogle
                          <> either id (const []) eOidc
                   in case (errs, eLinkingPolicy, eAttemptTtl, eRecentWindow, eGh, eGoogle, eOidc) of
                        ([], Right policy, Right ttl, Right recentWin, Right mGh, Right mGoogle, Right mOidc) ->
                          let configured = catMaybes [mGh, mGoogle, mOidc]
                              -- Only the OIDC provider has a name that can be changed.
                              nameKey = "OAUTH_OIDC_PROVIDER_NAME"
                              nameSource = maybe SourceDefault fst (src.lookupConfigKey nameKey)
                           in if null configured
                                then
                                  Left
                                    [ ConfigError
                                        { errKind = MissingEnvVar
                                        , errKey = "OAUTH_ENABLED"
                                        , errSource = maybe SourceProcessEnv fst (src.lookupConfigKey "OAUTH_ENABLED")
                                        , errExpected =
                                            "at least one configured provider (OAUTH_GITHUB_CLIENT_ID, OAUTH_GOOGLE_CLIENT_ID, or OAUTH_OIDC_CLIENT_ID)"
                                        , errMessage = "OAUTH_ENABLED=true requires at least one configured OAuth provider"
                                        , errRedacted = False
                                        }
                                    ]
                                else case duplicateProviderNames configured of
                                  [] ->
                                    Right
                                      (defaultOAuthConfig baseUrl)
                                        { oauthEnabled = True
                                        , oauthProviders =
                                            Map.fromList [(p.providerName, p) | p <- configured]
                                        , oauthLinkingPolicy = policy
                                        , oauthAttemptTtlSeconds = ttl
                                        , oauthRecentAuthWindowSeconds = recentWin
                                        }
                                  names -> Left (duplicateProviderError nameKey nameSource <$> names)
                        _ -> Left errs

isValidBaseUrl :: AppEnvMode -> Text -> Bool
isValidBaseUrl mode u =
  let lower = T.toLower u
   in if mode == Production
        then "https://" `T.isPrefixOf` lower && T.length u > 8
        else ("https://" `T.isPrefixOf` lower || "http://" `T.isPrefixOf` lower) && T.length u > 7

parseResponseMode :: ConfigSource -> Text -> Either [ConfigError] OAuthResponseMode
parseResponseMode src key =
  case src.lookupConfigKey key of
    Nothing -> Right OAuthResponseModeQuery
    Just (kind, raw) ->
      case T.toLower (T.strip raw) of
        "" -> Right OAuthResponseModeQuery
        "query" -> Right OAuthResponseModeQuery
        "form_post" ->
          Left
            [ ConfigError
                { errKind = InvalidEnvValue
                , errKey = key
                , errSource = kind
                , errExpected = "query (form_post is rejected in v1 to preserve SameSite=Lax session cookies)"
                , errMessage =
                    key <> "=form_post is unsupported in Haskavel OAuth v1; configure response_mode=query"
                , errRedacted = False
                }
            ]
        other ->
          Left
            [ ConfigError
                { errKind = InvalidEnvValue
                , errKey = key
                , errSource = kind
                , errExpected = "query"
                , errMessage = "Unsupported " <> key <> ": " <> T.pack (show other)
                , errRedacted = False
                }
            ]

{- | Reads a comma-separated allowlist of @alg@ names. Only an unset variable gives
the default policy. A blank value, an unknown name, an empty entry, or a repeated
name is an error, so a mistake cannot widen or silently narrow the policy.
-}
parseIdTokenPolicy :: ConfigSource -> Text -> Either [ConfigError] IdTokenPolicy
parseIdTokenPolicy src key =
  case src.lookupConfigKey key of
    Nothing -> Right defaultIdTokenPolicy
    Just (kind, raw)
      | T.null (T.strip raw) ->
          refuse kind (key <> " is blank. Remove it to use the default algorithms")
      | otherwise ->
          case traverse parseEntry (T.splitOn "," raw) of
            Left name -> refuse kind ("Unsupported algorithm in " <> key <> ": " <> T.pack (show name))
            Right algorithms
              | repeated : _ <- algorithms \\ nub algorithms ->
                  refuse kind ("Repeated algorithm in " <> key <> ": " <> idTokenAlgorithmName repeated)
            Right (algorithm : rest) -> Right (allowOnly (algorithm :| rest))
            Right [] -> Right defaultIdTokenPolicy
  where
    parseEntry entry =
      let name = T.strip entry
       in maybe (Left name) Right (parseIdTokenAlgorithm name)
    refuse kind message =
      Left
        [ ConfigError
            { errKind = InvalidEnvValue
            , errKey = key
            , errSource = kind
            , errExpected =
                "comma-separated list of "
                  <> T.intercalate ", " (idTokenAlgorithmName <$> supportedIdTokenAlgorithms)
            , errMessage = message
            , errRedacted = False
            }
        ]

{- | Reads a comma-separated list of audiences. Only an unset variable gives the empty
list. A blank value, an empty entry, or a repeated entry is an error, as for the
algorithm allowlist.
-}
parseTrustedAudiences :: ConfigSource -> Text -> Either [ConfigError] [Text]
parseTrustedAudiences src key =
  case src.lookupConfigKey key of
    Nothing -> Right []
    Just (kind, raw)
      | T.null (T.strip raw) ->
          refuse kind (key <> " is blank. Remove it to trust only the client ID")
      | any T.null entries -> refuse kind ("Empty entry in " <> key)
      | repeated : _ <- entries \\ nub entries ->
          refuse kind ("Repeated audience in " <> key <> ": " <> T.pack (show repeated))
      | otherwise -> Right entries
      where
        entries = T.strip <$> T.splitOn "," raw
  where
    refuse kind message =
      Left
        [ ConfigError
            { errKind = InvalidEnvValue
            , errKey = key
            , errSource = kind
            , errExpected = "comma-separated list of trusted audiences"
            , errMessage = message
            , errRedacted = False
            }
        ]

-- | Refuses OIDC settings with the GitHub prefix, which would not have any effect.
refuseGitHubOidcSettings :: ConfigSource -> Either [ConfigError] ()
refuseGitHubOidcSettings src =
  case mapMaybe
    found
    [ "OAUTH_GITHUB_ISSUER"
    , "OAUTH_GITHUB_JWKS_URL"
    , "OAUTH_GITHUB_ID_TOKEN_ALGORITHMS"
    , "OAUTH_GITHUB_TRUSTED_AUDIENCES"
    ] of
    [] -> Right ()
    errs -> Left errs
  where
    found key = refusal key . fst <$> src.lookupConfigKey key
    refusal key kind =
      ConfigError
        { errKind = InvalidEnvValue
        , errKey = key
        , errSource = kind
        , errExpected = "unset"
        , errMessage =
            key
              <> " does not have any effect, because GitHub sign-in does not verify an ID token. Use the OAUTH_OIDC_ variables for an OIDC provider"
        , errRedacted = False
        }

parseLinkingPolicy :: ConfigSource -> Either [ConfigError] OAuthAccountLinkingPolicy
parseLinkingPolicy src =
  case src.lookupConfigKey "OAUTH_LINKING_POLICY" of
    Nothing -> Right OAuthManualLinkOnly
    Just (kind, raw) ->
      case T.toLower (T.strip raw) of
        "" -> Right OAuthManualLinkOnly
        "manual_only" -> Right OAuthManualLinkOnly
        "verified_email_clear_password" -> Right OAuthVerifiedEmailClearPassword
        "verified_email_require_reauth" -> Right OAuthVerifiedEmailRequireReauth
        other ->
          Left
            [ ConfigError
                { errKind = InvalidEnvValue
                , errKey = "OAUTH_LINKING_POLICY"
                , errSource = kind
                , errExpected = "manual_only | verified_email_clear_password | verified_email_require_reauth"
                , errMessage = "Unsupported OAUTH_LINKING_POLICY: " <> T.pack (show other)
                , errRedacted = False
                }
            ]

parsePositiveSeconds ::
  ConfigSource ->
  Text ->
  Int ->
  Int ->
  Int ->
  Either [ConfigError] NominalDiffTime
parsePositiveSeconds src key defVal minVal maxVal =
  case src.lookupConfigKey key of
    Nothing -> Right (fromIntegral defVal)
    Just (kind, raw) ->
      case readMaybe @Int (T.unpack (T.strip raw)) of
        Just n | n >= minVal && n <= maxVal -> Right (fromIntegral n)
        _ ->
          Left
            [ ConfigError
                { errKind = InvalidEnvValue
                , errKey = key
                , errSource = kind
                , errExpected =
                    "integer seconds between " <> T.pack (show minVal) <> " and " <> T.pack (show maxVal)
                , errMessage = "Invalid " <> key <> ": " <> T.pack (show raw)
                , errRedacted = False
                }
            ]

parseRequiredSecret :: ConfigSource -> Text -> Either [ConfigError] (Secret ByteString)
parseRequiredSecret src key =
  case src.lookupConfigKey key of
    Just (_, raw) | not (T.null (T.strip raw)) -> Right (mkSecret (TE.encodeUtf8 (T.strip raw)))
    mFound ->
      Left
        [ ConfigError
            { errKind = MissingEnvVar
            , errKey = key
            , errSource = maybe SourceProcessEnv fst mFound
            , errExpected = "non-empty client secret"
            , errMessage = key <> " is required when provider client ID is configured"
            , errRedacted = True
            }
        ]

validateEndpointHttps :: AppEnvMode -> ConfigSource -> Text -> Text -> Either [ConfigError] Text
validateEndpointHttps mode src key url =
  let clean = T.strip url
      lower = T.toLower clean
      ok =
        if mode == Production
          then "https://" `T.isPrefixOf` lower && T.length clean > 8
          else ("https://" `T.isPrefixOf` lower || "http://" `T.isPrefixOf` lower) && T.length clean > 7
   in if ok
        then Right clean
        else
          Left
            [ ConfigError
                { errKind = InvalidEnvValue
                , errKey = key
                , errSource = maybe SourceDefault fst (src.lookupConfigKey key)
                , errExpected = if mode == Production then "https:// URL" else "http:// or https:// URL"
                , errMessage = key <> " must use HTTPS" <> if mode == Production then " in Production" else ""
                , errRedacted = False
                }
            ]

parseGitHubProvider ::
  AppEnvMode -> ConfigSource -> Either [ConfigError] (Maybe OAuthProviderConfig)
parseGitHubProvider mode src =
  case src.lookupConfigKey "OAUTH_GITHUB_CLIENT_ID" of
    Nothing -> Right Nothing
    Just (_, rawId)
      | T.null (T.strip rawId) -> Right Nothing
      | otherwise -> do
          secret <- parseRequiredSecret src "OAUTH_GITHUB_CLIENT_SECRET"
          respMode <- parseResponseMode src "OAUTH_GITHUB_RESPONSE_MODE"
          refuseGitHubOidcSettings src
          let authEp =
                maybe
                  "https://github.com/login/oauth/authorize"
                  (T.strip . snd)
                  (src.lookupConfigKey "OAUTH_GITHUB_AUTH_URL")
              tokEp =
                maybe
                  "https://github.com/login/oauth/access_token"
                  (T.strip . snd)
                  (src.lookupConfigKey "OAUTH_GITHUB_TOKEN_URL")
              userEp = maybe "https://api.github.com/user" (T.strip . snd) (src.lookupConfigKey "OAUTH_GITHUB_USER_URL")
              emailEp =
                maybe
                  "https://api.github.com/user/emails"
                  (T.strip . snd)
                  (src.lookupConfigKey "OAUTH_GITHUB_EMAILS_URL")
          vAuth <- validateEndpointHttps mode src "OAUTH_GITHUB_AUTH_URL" authEp
          vTok <- validateEndpointHttps mode src "OAUTH_GITHUB_TOKEN_URL" tokEp
          vUser <- validateEndpointHttps mode src "OAUTH_GITHUB_USER_URL" userEp
          vEmail <- validateEndpointHttps mode src "OAUTH_GITHUB_EMAILS_URL" emailEp
          Right $
            Just
              OAuthProviderConfig
                { providerName = "github"
                , providerKind = OAuthProviderGitHub
                , clientId = T.strip rawId
                , clientSecret = secret
                , authorizationEndpoint = vAuth
                , tokenEndpoint = vTok
                , userInfoEndpoint = Just vUser
                , emailsEndpoint = Just vEmail
                , expectedIssuer = Nothing
                , jwksUri = Nothing
                , idTokenPolicy = defaultIdTokenPolicy
                , trustedAudiences = []
                , scopes = ["read:user", "user:email"]
                , responseMode = respMode
                , allowInsecureHttpForLocalTest = mode /= Production && "http://" `T.isPrefixOf` T.toLower vTok
                }

parseGoogleProvider ::
  AppEnvMode -> ConfigSource -> Either [ConfigError] (Maybe OAuthProviderConfig)
parseGoogleProvider mode src =
  case src.lookupConfigKey "OAUTH_GOOGLE_CLIENT_ID" of
    Nothing -> Right Nothing
    Just (_, rawId)
      | T.null (T.strip rawId) -> Right Nothing
      | otherwise -> do
          secret <- parseRequiredSecret src "OAUTH_GOOGLE_CLIENT_SECRET"
          respMode <- parseResponseMode src "OAUTH_GOOGLE_RESPONSE_MODE"
          algorithms <- parseIdTokenPolicy src "OAUTH_GOOGLE_ID_TOKEN_ALGORITHMS"
          audiences <- parseTrustedAudiences src "OAUTH_GOOGLE_TRUSTED_AUDIENCES"
          let authEp =
                maybe
                  "https://accounts.google.com/o/oauth2/v2/auth"
                  (T.strip . snd)
                  (src.lookupConfigKey "OAUTH_GOOGLE_AUTH_URL")
              tokEp =
                maybe
                  "https://oauth2.googleapis.com/token"
                  (T.strip . snd)
                  (src.lookupConfigKey "OAUTH_GOOGLE_TOKEN_URL")
              iss = maybe "https://accounts.google.com" (T.strip . snd) (src.lookupConfigKey "OAUTH_GOOGLE_ISSUER")
              jwksRaw =
                maybe
                  "https://www.googleapis.com/oauth2/v3/certs"
                  (T.strip . snd)
                  (src.lookupConfigKey "OAUTH_GOOGLE_JWKS_URL")
          vAuth <- validateEndpointHttps mode src "OAUTH_GOOGLE_AUTH_URL" authEp
          vTok <- validateEndpointHttps mode src "OAUTH_GOOGLE_TOKEN_URL" tokEp
          vJwks <- validateEndpointHttps mode src "OAUTH_GOOGLE_JWKS_URL" jwksRaw
          Right $
            Just
              OAuthProviderConfig
                { providerName = "google"
                , providerKind = OAuthProviderGoogle
                , clientId = T.strip rawId
                , clientSecret = secret
                , authorizationEndpoint = vAuth
                , tokenEndpoint = vTok
                , userInfoEndpoint = Nothing
                , emailsEndpoint = Nothing
                , expectedIssuer = Just iss
                , jwksUri = Just vJwks
                , idTokenPolicy = algorithms
                , trustedAudiences = audiences
                , scopes = ["openid", "email", "profile"]
                , responseMode = respMode
                , allowInsecureHttpForLocalTest = mode /= Production && "http://" `T.isPrefixOf` T.toLower vTok
                }

parseGenericOidcProvider ::
  AppEnvMode -> ConfigSource -> Either [ConfigError] (Maybe OAuthProviderConfig)
parseGenericOidcProvider mode src =
  case src.lookupConfigKey "OAUTH_OIDC_CLIENT_ID" of
    Nothing -> Right Nothing
    Just (_, rawId)
      | T.null (T.strip rawId) -> Right Nothing
      | otherwise -> do
          secret <- parseRequiredSecret src "OAUTH_OIDC_CLIENT_SECRET"
          respMode <- parseResponseMode src "OAUTH_OIDC_RESPONSE_MODE"
          algorithms <- parseIdTokenPolicy src "OAUTH_OIDC_ID_TOKEN_ALGORITHMS"
          audiences <- parseTrustedAudiences src "OAUTH_OIDC_TRUSTED_AUDIENCES"
          let slug =
                case src.lookupConfigKey "OAUTH_OIDC_PROVIDER_NAME" of
                  Just (_, s) | not (T.null (T.strip s)) -> T.toLower (T.strip s)
                  _ -> "oidc"
          if not (isValidProviderSlug slug)
            then
              Left
                [ ConfigError
                    { errKind = InvalidEnvValue
                    , errKey = "OAUTH_OIDC_PROVIDER_NAME"
                    , errSource = maybe SourceDefault fst (src.lookupConfigKey "OAUTH_OIDC_PROVIDER_NAME")
                    , errExpected = "lowercase alphanumeric/hyphen slug"
                    , errMessage = "Invalid OAUTH_OIDC_PROVIDER_NAME: " <> T.pack (show slug)
                    , errRedacted = False
                    }
                ]
            else do
              authEp <- requireEnvText src "OAUTH_OIDC_AUTH_URL"
              tokEp <- requireEnvText src "OAUTH_OIDC_TOKEN_URL"
              jwksEp <- requireEnvText src "OAUTH_OIDC_JWKS_URL"
              iss <- requireEnvText src "OAUTH_OIDC_ISSUER"
              vAuth <- validateEndpointHttps mode src "OAUTH_OIDC_AUTH_URL" authEp
              vTok <- validateEndpointHttps mode src "OAUTH_OIDC_TOKEN_URL" tokEp
              vJwks <- validateEndpointHttps mode src "OAUTH_OIDC_JWKS_URL" jwksEp
              Right $
                Just
                  OAuthProviderConfig
                    { providerName = slug
                    , providerKind = OAuthProviderOidc
                    , clientId = T.strip rawId
                    , clientSecret = secret
                    , authorizationEndpoint = vAuth
                    , tokenEndpoint = vTok
                    , userInfoEndpoint = Nothing
                    , emailsEndpoint = Nothing
                    , expectedIssuer = Just iss
                    , jwksUri = Just vJwks
                    , idTokenPolicy = algorithms
                    , trustedAudiences = audiences
                    , scopes = ["openid", "email", "profile"]
                    , responseMode = respMode
                    , allowInsecureHttpForLocalTest = mode /= Production && "http://" `T.isPrefixOf` T.toLower vTok
                    }

requireEnvText :: ConfigSource -> Text -> Either [ConfigError] Text
requireEnvText src key =
  case src.lookupConfigKey key of
    Just (_, raw) | not (T.null (T.strip raw)) -> Right (T.strip raw)
    mFound ->
      Left
        [ ConfigError
            { errKind = MissingEnvVar
            , errKey = key
            , errSource = maybe SourceProcessEnv fst mFound
            , errExpected = "non-empty value"
            , errMessage = key <> " is required for generic OIDC provider"
            , errRedacted = False
            }
        ]

isValidProviderSlug :: Text -> Bool
isValidProviderSlug t =
  not (T.null t)
    && T.length t <= 32
    && T.all (\c -> isAsciiLower c || isDigit c || c == '-') t

renderRedactedOAuthSummary :: OAuthConfig -> Text
renderRedactedOAuthSummary cfg =
  T.intercalate
    " | "
    [ "oauth_enabled=" <> if cfg.oauthEnabled then "true" else "false"
    , "providers=" <> T.intercalate "," (Map.keys cfg.oauthProviders)
    , "linking_policy=" <> T.pack (show cfg.oauthLinkingPolicy)
    , "app_base_url=" <> cfg.oauthAppBaseUrl
    , "secrets=<redacted>"
    ]
