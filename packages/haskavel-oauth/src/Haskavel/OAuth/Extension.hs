{- |
Module      : Haskavel.OAuth.Extension
Description : Haskavel Extension registration and redacted CLI status probe for haskavel-oauth.
License     : MIT
-}
module Haskavel.OAuth.Extension (
  oauthExtension,
  oauthExtensionWithConfig,
) where

import Data.Aeson (encode, object, (.=))
import Data.ByteString.Lazy.Char8 qualified as LBS8
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text.IO qualified as TIO
import Haskavel.Config (ConfigError, ConfigSource, loadConfigSource, renderConfigErrors)
import Haskavel.Extension (CliCommand (..), Extension (..), emptyExtension)
import Haskavel.OAuth.Config (
  OAuthConfig (..),
  OAuthProviderConfig (..),
  buildOAuthRedirectUri,
  checkOAuthProviders,
  isOAuthRequested,
  oauthDriverVersion,
  parseOAuthConfig,
  renderRedactedOAuthSummary,
 )
import System.Exit (ExitCode (..))
import System.IO (hFlush, stderr)

conditionalOAuthExtConfig :: ConfigSource -> Either [ConfigError] ()
conditionalOAuthExtConfig src
  | isOAuthRequested src = () <$ parseOAuthConfig src
  | otherwise = () <$ parseOAuthConfig src

resolveLiveOAuthConfig :: IO (Either [ConfigError] OAuthConfig)
resolveLiveOAuthConfig = do
  eSrc <- loadConfigSource Nothing
  pure (eSrc >>= parseOAuthConfig)

mkOAuthExtension ::
  (ConfigSource -> Either [ConfigError] ()) -> IO (Either [ConfigError] OAuthConfig) -> Extension
mkOAuthExtension checkConfig loadCfg =
  (emptyExtension "oauth")
    { extConfig = checkConfig
    , extCommands =
        [ CliCommand
            { cmdName = "oauth:status"
            , cmdSummary =
                "Print redacted OAuth2/OIDC configuration, enabled providers, and callback redirect URIs without exposing secrets"
            , cmdRun = runOAuthStatusCommand loadCfg
            }
        ]
    }

oauthExtension :: Extension
oauthExtension = mkOAuthExtension conditionalOAuthExtConfig resolveLiveOAuthConfig

{- | The extension for a configuration that your code builds. Startup fails if two of
its providers have the same name ('checkOAuthProviders').
-}
oauthExtensionWithConfig :: OAuthConfig -> Extension
oauthExtensionWithConfig cfg =
  mkOAuthExtension
    (\src -> conditionalOAuthExtConfig src >> checkOAuthProviders cfg)
    (pure (cfg <$ checkOAuthProviders cfg))

runOAuthStatusCommand :: IO (Either [ConfigError] OAuthConfig) -> [Text] -> IO ExitCode
runOAuthStatusCommand loadCfg args = do
  let jsonMode = "--json" `elem` args
  res <- loadCfg
  case res of
    Left errs -> do
      TIO.hPutStrLn stderr (renderConfigErrors errs)
      hFlush stderr
      pure (ExitFailure 2)
    Right cfg -> do
      if jsonMode
        then
          LBS8.putStrLn $
            encode $
              object
                [ "schemaVersion" .= (1 :: Int)
                , "driverVersion" .= oauthDriverVersion
                , "enabled" .= cfg.oauthEnabled
                , "appBaseUrl" .= cfg.oauthAppBaseUrl
                , "linkingPolicy" .= show cfg.oauthLinkingPolicy
                , "providers"
                    .= [ object
                           [ "name" .= p.providerName
                           , "kind" .= show p.providerKind
                           , "clientId" .= p.clientId
                           , "clientSecret" .= ("<redacted>" :: Text)
                           , "redirectUri" .= buildOAuthRedirectUri cfg p.providerName
                           , "responseMode" .= show p.responseMode
                           ]
                       | p <- Map.elems cfg.oauthProviders
                       ]
                ]
        else TIO.putStrLn (renderRedactedOAuthSummary cfg)
      pure ExitSuccess
