{- |
Module      : Haskavel.OAuth.Routes
Description : Hardened OAuth2/OIDC WAI sub-application mounted via mountSubApp with pre-hijack defence, CSRF link/unlink, and session rotation.
License     : MIT

Mounts @/auth/oauth/:provider/{redirect,callback,link,unlink}@ via 'mountWai'
so generated @routes.ts@ stays byte-identical across default (@-with-oauth@)
and drivers (@+with-oauth@) builds. Enforces single-use DB login attempts,
pre-registration account-hijack defence, CSRF checks (@419@) on link/unlink,
recent re-authentication and last-login-method lockout protection on unlink,
and immediate session + CSRF rotation on login.
-}
module Haskavel.OAuth.Routes (
  OAuthIdentityRecord (..),
  OAuthLocalAccount (..),
  OAuthSecurityEvent (..),
  OAuthFlowError (..),
  OAuthAccountStore (..),
  OAuthRuntime (..),
  defaultSqlOAuthAccountStore,
  defaultOAuthRuntime,
  oauthWaiApp,
  oauthWaiMount,
) where

import Control.Concurrent (threadDelay)
import Control.Exception (Exception, evaluate, finally, throw)
import Control.Monad (forever, void, when)
import Control.Monad.Reader (ReaderT (..), runReaderT)
import Data.Aeson (encode, object, toJSON, (.=))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Int (Int64)
import Data.List (find)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Pool (Pool)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime, addUTCTime, diffUTCTime)
import Database.Persist.Sql (
  PersistValue (..),
  Single (..),
  SqlBackend,
  rawExecute,
  rawExecuteCount,
  rawSql,
 )
import Database.PostgreSQL.Simple (Only (..))
import Database.PostgreSQL.Simple qualified as PG
import Haskavel.Config (CoreConfig (..), ServerConfig (..), renderConfigErrors)
import Haskavel.Core.App (AppEnv (..), sessionConfigFromCore)
import Haskavel.Core.Lifecycle (spawnScopedTask)
import Haskavel.Data.Tx (TxM, runTxPool)
import Haskavel.Data.Tx.Internal (TxBackendHandle (..), TxEnv (..), TxM (..))
import Haskavel.Extension (MountedWai)
import Haskavel.OAuth.AttemptStore (
  OAuthAttemptRecord (..),
  OAuthIntent (..),
  consumeOAuthAttemptTx,
  insertOAuthAttemptTx,
 )
import Haskavel.OAuth.Config (
  OAuthAccountLinkingPolicy (..),
  OAuthConfig (..),
  OAuthProviderConfig (..),
  OAuthProviderKind (..),
  checkOAuthProviders,
  lookupOAuthProvider,
 )
import Haskavel.OAuth.Jwks (JwksCache, closeJwksCache, newJwksCacheWithClock)
import Haskavel.OAuth.Pkce (
  OAuthNonce (..),
  OAuthState (..),
  PkceVerifier (..),
  decryptCodeVerifier,
  encryptCodeVerifier,
  generateOAuthNonce,
  generateOAuthState,
  generatePkcePair,
  hashOAuthSecretText,
 )
import Haskavel.OAuth.Provider (
  OAuthProviderError (..),
  OAuthUserIdentity (..),
  buildAuthorizationUrl,
  exchangeAuthorizationCode,
 )
import Haskavel.Routing (mountWai)
import Haskavel.Services (Clock (..), LogLevel (..), logWithLevel)
import Haskavel.Web.Security (
  ProxyResolution (..),
  effectiveSecureCookies,
  parseTrustedProxyCidrs,
  resolveProxyContext,
 )
import Haskavel.Web.Session (
  ActiveSessionState (..),
  SessionConfig (..),
  SessionHandle,
  SessionId (..),
  SessionRecord (..),
  SessionStore (..),
  checkRequestOrFormCsrf,
  currentSessionState,
  resolveOrInitSession,
  resolveSessionLazy,
  rotateHandleSession,
  sanitizeSafeRelativeUrl,
  sessionSetCookieHeadersFromHandle,
 )
import Network.HTTP.Client (Manager)
import Network.HTTP.Client.TLS (newTlsManager)
import Network.HTTP.Types (
  Header,
  Status,
  hContentType,
  hLocation,
  methodGet,
  methodPost,
  mkStatus,
  parseSimpleQuery,
  status302,
  status303,
  status400,
  status401,
  status403,
  status404,
  status405,
  status409,
  status503,
 )
import Network.Wai qualified as Wai

data OAuthIdentityRecord = OAuthIdentityRecord
  { identityId :: !Int64
  , identityAccountId :: !Int64
  , identityProvider :: !Text
  , identityProviderSubject :: !Text
  , identityProviderEmail :: !(Maybe Text)
  , identityProviderEmailVerified :: !Bool
  }
  deriving stock (Eq, Show)

data OAuthLocalAccount = OAuthLocalAccount
  { localAccountId :: !Int64
  , localAccountEmail :: !Text
  , localAccountPasswordHash :: !Text
  , localAccountEmailVerifiedAt :: !(Maybe UTCTime)
  }
  deriving stock (Eq, Show)

data OAuthSecurityEvent
  = OAuthPasswordClearedOnVerifiedLink !Int64 !Text
  | OAuthIdentityLinked !Int64 !Text
  | OAuthIdentityUnlinked !Int64 !Text
  deriving stock (Eq, Show)

data OAuthFlowError
  = OAuthUnverifiedLocalAccountConflict
  | OAuthManualLinkingRequired
  | OAuthReauthRequiredForLink
  | OAuthMissingProviderEmail
  | OAuthIdentityAlreadyBoundToOtherAccount
  | OAuthCannotUnlinkLastLoginMethod
  | OAuthRecentReauthRequired
  | OAuthIdentityNotFound
  deriving stock (Eq, Show)

instance Exception OAuthFlowError

data OAuthAccountStore = OAuthAccountStore
  { findIdentityByProviderSubjectTx :: !(Text -> Text -> TxM (Maybe OAuthIdentityRecord))
  , listIdentitiesForAccountTx :: !(Int64 -> TxM [OAuthIdentityRecord])
  , insertIdentityTx :: !(Int64 -> OAuthUserIdentity -> UTCTime -> TxM OAuthIdentityRecord)
  , deleteIdentityTx :: !(Int64 -> Text -> TxM Bool)
  , findAccountByEmailTx :: !(Text -> TxM (Maybe OAuthLocalAccount))
  , findAccountByIdTx :: !(Int64 -> TxM (Maybe OAuthLocalAccount))
  , createOAuthAccountTx :: !(Text -> Text -> Maybe UTCTime -> UTCTime -> TxM Int64)
  , clearAccountPasswordHashTx :: !(Int64 -> UTCTime -> TxM ())
  }

data OAuthRuntime = OAuthRuntime
  { oauthRuntimeConfig :: !OAuthConfig
  , oauthRuntimeAppEnv :: !AppEnv
  , oauthRuntimeHttpManager :: !Manager
  , oauthRuntimeJwksCache :: !JwksCache
  , oauthRuntimeAccountStore :: !OAuthAccountStore
  , oauthRuntimeOnSecurityEvent :: !(OAuthSecurityEvent -> IO ())
  , oauthRuntimeCheckRecentReauth :: !(SessionRecord -> UTCTime -> IO Bool)
  }

{- | Builds a default 'OAuthRuntime' backed by the standard SQL account/identity store
and validated TLS HTTP manager. Its key cache closes when Haskavel's server shuts
down, after it has tried to drain the open requests. If the drain times out, sign-ins
that still wait for keys get an error. If you run the
application in another server, or replace the runtime, call 'closeJwksCache' on
@oauthRuntimeJwksCache@ yourself.

It throws an 'IOError' if two providers have the same name ('checkOAuthProviders').
-}
defaultOAuthRuntime :: OAuthConfig -> AppEnv -> IO OAuthRuntime
defaultOAuthRuntime cfg env = do
  evaluate (requireDistinctProviders cfg)
  mgr <- newTlsManager
  jwksCache <- newJwksCacheWithClock env.clock
  -- Scoped tasks are cancelled at the end of a graceful shutdown.
  _ <-
    spawnScopedTask env.shutdown (forever (threadDelay maxBound) `finally` closeJwksCache jwksCache)
  pure
    OAuthRuntime
      { oauthRuntimeConfig = cfg
      , oauthRuntimeAppEnv = env
      , oauthRuntimeHttpManager = mgr
      , oauthRuntimeJwksCache = jwksCache
      , oauthRuntimeAccountStore = defaultSqlOAuthAccountStore
      , oauthRuntimeOnSecurityEvent = \_ -> pure ()
      , oauthRuntimeCheckRecentReauth = \sessRec now ->
          pure (diffUTCTime now sessRec.createdAt <= cfg.oauthRecentAuthWindowSeconds)
      }

-- | Default SQL implementation supporting both PostgreSQL 16 and SQLite 3 (migrations 0001..0011).
defaultSqlOAuthAccountStore :: OAuthAccountStore
defaultSqlOAuthAccountStore =
  OAuthAccountStore
    { findIdentityByProviderSubjectTx = sqlFindIdentityByProviderSubjectTx
    , listIdentitiesForAccountTx = sqlListIdentitiesForAccountTx
    , insertIdentityTx = sqlInsertIdentityTx
    , deleteIdentityTx = sqlDeleteIdentityTx
    , findAccountByEmailTx = sqlFindAccountByEmailTx
    , findAccountByIdTx = sqlFindAccountByIdTx
    , createOAuthAccountTx = sqlCreateOAuthAccountTx
    , clearAccountPasswordHashTx = sqlClearAccountPasswordHashTx
    }

sqlFindIdentityByProviderSubjectTx :: Text -> Text -> TxM (Maybe OAuthIdentityRecord)
sqlFindIdentityByProviderSubjectTx prov subj =
  TxM . ReaderT $ \txEnv ->
    case txEnv.backendHandle of
      TxPostgres conn -> do
        rows <-
          PG.query
            conn
            "SELECT id, account_id, provider, provider_subject, provider_email, provider_email_verified \
            \FROM oauth_identity WHERE provider = ? AND provider_subject = ?"
            (prov, subj) ::
            IO [(Int64, Int64, Text, Text, Maybe Text, Bool)]
        pure $ case rows of
          [(iid, aid, p, s, mEm, ver)] ->
            Just (OAuthIdentityRecord iid aid p s mEm ver)
          _ -> Nothing
      TxSqlite ->
        flip runReaderT txEnv.sqlBackend $ do
          rows <-
            rawSql
              "SELECT id, account_id, provider, provider_subject, provider_email, provider_email_verified \
              \FROM oauth_identity WHERE provider = ? AND provider_subject = ?"
              [PersistText prov, PersistText subj] ::
              ReaderT
                SqlBackend
                IO
                [ ( Single Int64
                  , Single Int64
                  , Single Text
                  , Single Text
                  , Single (Maybe Text)
                  , Single Int64
                  )
                ]
          pure $ case rows of
            [(Single iid, Single aid, Single p, Single s, Single mEm, Single verInt)] ->
              Just (OAuthIdentityRecord iid aid p s mEm (verInt /= 0))
            _ -> Nothing

sqlListIdentitiesForAccountTx :: Int64 -> TxM [OAuthIdentityRecord]
sqlListIdentitiesForAccountTx acctId =
  TxM . ReaderT $ \txEnv ->
    case txEnv.backendHandle of
      TxPostgres conn -> do
        rows <-
          PG.query
            conn
            "SELECT id, account_id, provider, provider_subject, provider_email, provider_email_verified \
            \FROM oauth_identity WHERE account_id = ? ORDER BY id ASC"
            (Only acctId) ::
            IO [(Int64, Int64, Text, Text, Maybe Text, Bool)]
        pure [OAuthIdentityRecord iid aid p s mEm ver | (iid, aid, p, s, mEm, ver) <- rows]
      TxSqlite ->
        flip runReaderT txEnv.sqlBackend $ do
          rows <-
            rawSql
              "SELECT id, account_id, provider, provider_subject, provider_email, provider_email_verified \
              \FROM oauth_identity WHERE account_id = ? ORDER BY id ASC"
              [PersistInt64 acctId] ::
              ReaderT
                SqlBackend
                IO
                [ ( Single Int64
                  , Single Int64
                  , Single Text
                  , Single Text
                  , Single (Maybe Text)
                  , Single Int64
                  )
                ]
          pure
            [ OAuthIdentityRecord iid aid p s mEm (verInt /= 0)
            | (Single iid, Single aid, Single p, Single s, Single mEm, Single verInt) <- rows
            ]

sqlInsertIdentityTx :: Int64 -> OAuthUserIdentity -> UTCTime -> TxM OAuthIdentityRecord
sqlInsertIdentityTx acctId ident now =
  TxM . ReaderT $ \txEnv ->
    case txEnv.backendHandle of
      TxPostgres conn -> do
        rows <-
          PG.query
            conn
            "INSERT INTO oauth_identity (account_id, provider, provider_subject, provider_email, provider_email_verified, created_at, updated_at) \
            \VALUES (?, ?, ?, ?, ?, ?, ?) \
            \RETURNING id"
            ( acctId
            , ident.oiProvider
            , ident.oiSubject
            , ident.oiEmail
            , ident.oiEmailVerified
            , now
            , now
            ) ::
            IO [Only Int64]
        case rows of
          [Only iid] ->
            pure
              OAuthIdentityRecord
                { identityId = iid
                , identityAccountId = acctId
                , identityProvider = ident.oiProvider
                , identityProviderSubject = ident.oiSubject
                , identityProviderEmail = ident.oiEmail
                , identityProviderEmailVerified = ident.oiEmailVerified
                }
          _ -> fail "Failed to insert oauth_identity row in PostgreSQL"
      TxSqlite ->
        flip runReaderT txEnv.sqlBackend $ do
          rawExecute
            "INSERT INTO oauth_identity (account_id, provider, provider_subject, provider_email, provider_email_verified, created_at, updated_at) \
            \VALUES (?, ?, ?, ?, ?, ?, ?)"
            [ PersistInt64 acctId
            , PersistText ident.oiProvider
            , PersistText ident.oiSubject
            , maybe PersistNull PersistText ident.oiEmail
            , PersistInt64 (if ident.oiEmailVerified then 1 else 0)
            , PersistUTCTime now
            , PersistUTCTime now
            ]
          rows <-
            rawSql "SELECT last_insert_rowid()" [] :: ReaderT SqlBackend IO [Single Int64]
          case rows of
            [Single iid] ->
              pure
                OAuthIdentityRecord
                  { identityId = iid
                  , identityAccountId = acctId
                  , identityProvider = ident.oiProvider
                  , identityProviderSubject = ident.oiSubject
                  , identityProviderEmail = ident.oiEmail
                  , identityProviderEmailVerified = ident.oiEmailVerified
                  }
            _ -> fail "Failed to insert oauth_identity row in SQLite"

sqlDeleteIdentityTx :: Int64 -> Text -> TxM Bool
sqlDeleteIdentityTx acctId prov =
  TxM . ReaderT $ \txEnv ->
    case txEnv.backendHandle of
      TxPostgres conn -> do
        affected <-
          PG.execute
            conn
            "DELETE FROM oauth_identity WHERE account_id = ? AND provider = ?"
            (acctId, prov)
        pure (affected > 0)
      TxSqlite ->
        flip runReaderT txEnv.sqlBackend $ do
          affected <-
            rawExecuteCount
              "DELETE FROM oauth_identity WHERE account_id = ? AND provider = ?"
              [PersistInt64 acctId, PersistText prov]
          pure (affected > 0)

sqlFindAccountByEmailTx :: Text -> TxM (Maybe OAuthLocalAccount)
sqlFindAccountByEmailTx email =
  TxM . ReaderT $ \txEnv ->
    let normEmail = T.toLower (T.strip email)
     in case txEnv.backendHandle of
          TxPostgres conn -> do
            rows <-
              PG.query
                conn
                "SELECT id, email, password_hash, email_verified_at FROM account_record WHERE lower(email) = ?"
                (Only normEmail) ::
                IO [(Int64, Text, Text, Maybe UTCTime)]
            pure $ case rows of
              [(aid, em, pw, mVer)] -> Just (OAuthLocalAccount aid em pw mVer)
              _ -> Nothing
          TxSqlite ->
            flip runReaderT txEnv.sqlBackend $ do
              rows <-
                rawSql
                  "SELECT id, email, password_hash, email_verified_at FROM account_record WHERE lower(email) = ?"
                  [PersistText normEmail] ::
                  ReaderT SqlBackend IO [(Single Int64, Single Text, Single Text, Single (Maybe UTCTime))]
              pure $ case rows of
                [(Single aid, Single em, Single pw, Single mVer)] -> Just (OAuthLocalAccount aid em pw mVer)
                _ -> Nothing

sqlFindAccountByIdTx :: Int64 -> TxM (Maybe OAuthLocalAccount)
sqlFindAccountByIdTx acctId =
  TxM . ReaderT $ \txEnv ->
    case txEnv.backendHandle of
      TxPostgres conn -> do
        rows <-
          PG.query
            conn
            "SELECT id, email, password_hash, email_verified_at FROM account_record WHERE id = ? FOR UPDATE"
            (Only acctId) ::
            IO [(Int64, Text, Text, Maybe UTCTime)]
        pure $ case rows of
          [(aid, em, pw, mVer)] -> Just (OAuthLocalAccount aid em pw mVer)
          _ -> Nothing
      TxSqlite ->
        flip runReaderT txEnv.sqlBackend $ do
          rows <-
            rawSql
              "SELECT id, email, password_hash, email_verified_at FROM account_record WHERE id = ?"
              [PersistInt64 acctId] ::
              ReaderT SqlBackend IO [(Single Int64, Single Text, Single Text, Single (Maybe UTCTime))]
          pure $ case rows of
            [(Single aid, Single em, Single pw, Single mVer)] -> Just (OAuthLocalAccount aid em pw mVer)
            _ -> Nothing

sqlCreateOAuthAccountTx :: Text -> Text -> Maybe UTCTime -> UTCTime -> TxM Int64
sqlCreateOAuthAccountTx email displayName mVerifiedAt now =
  TxM . ReaderT $ \txEnv ->
    let normEmail = T.toLower (T.strip email)
        cleanName = if T.null (T.strip displayName) then normEmail else T.strip displayName
     in case txEnv.backendHandle of
          TxPostgres conn -> do
            rows <-
              PG.query
                conn
                "INSERT INTO account_record (email, display_name, role_tag, password_hash, email_verified_at, created_at, updated_at) \
                \VALUES (?, ?, 'author', '', ?, ?, ?) \
                \RETURNING id"
                (normEmail, cleanName, mVerifiedAt, now, now) ::
                IO [Only Int64]
            case rows of
              [Only aid] -> pure aid
              _ -> fail "Failed to create OAuth account_record in PostgreSQL"
          TxSqlite ->
            flip runReaderT txEnv.sqlBackend $ do
              rawExecute
                "INSERT INTO account_record (email, display_name, role_tag, password_hash, email_verified_at, created_at, updated_at) \
                \VALUES (?, ?, 'author', '', ?, ?, ?)"
                [ PersistText normEmail
                , PersistText cleanName
                , maybe PersistNull PersistUTCTime mVerifiedAt
                , PersistUTCTime now
                , PersistUTCTime now
                ]
              rows <- rawSql "SELECT last_insert_rowid()" [] :: ReaderT SqlBackend IO [Single Int64]
              case rows of
                [Single aid] -> pure aid
                _ -> fail "Failed to create OAuth account_record in SQLite"

sqlClearAccountPasswordHashTx :: Int64 -> UTCTime -> TxM ()
sqlClearAccountPasswordHashTx acctId now =
  TxM . ReaderT $ \txEnv ->
    case txEnv.backendHandle of
      TxPostgres conn ->
        void $
          PG.execute
            conn
            "UPDATE account_record SET password_hash = '', updated_at = ? WHERE id = ?"
            (now, acctId)
      TxSqlite ->
        flip runReaderT txEnv.sqlBackend $
          rawExecute
            "UPDATE account_record SET password_hash = '', updated_at = ? WHERE id = ?"
            [PersistUTCTime now, PersistInt64 acctId]

status419 :: Status
status419 = mkStatus 419 "Authentication Timeout"

jsonStatusResponse :: Status -> [Header] -> Text -> Text -> Wai.Response
jsonStatusResponse st extraHdrs codeTxt msg =
  Wai.responseLBS
    st
    ([(hContentType, "application/json; charset=utf-8"), ("Cache-Control", "no-store")] <> extraHdrs)
    (encode (object ["code" .= codeTxt, "error" .= msg]))

redirectResponse :: Status -> Text -> [Header] -> Wai.Response
redirectResponse st target extraHdrs =
  Wai.responseLBS
    st
    ([(hLocation, TE.encodeUtf8 target), ("Cache-Control", "no-store")] <> extraHdrs)
    LBS.empty

queryParamText :: Wai.Request -> ByteString -> Maybe Text
queryParamText req key =
  case find (\(k, _) -> k == key) (Wai.queryString req) of
    Just (_, Just v) -> Just (TE.decodeUtf8Lenient v)
    _ -> Nothing

readFormCsrfToken :: Wai.Request -> IO (Maybe Text)
readFormCsrfToken req = do
  let mCt = fmap (T.toLower . TE.decodeUtf8Lenient) (lookup hContentType (Wai.requestHeaders req))
  case mCt of
    Just ct | "application/x-www-form-urlencoded" `T.isInfixOf` ct -> do
      body <- readSmallBody req 65536
      let pairs = parseSimpleQuery body
      pure (TE.decodeUtf8Lenient <$> lookup "_token" pairs)
    _ -> pure Nothing

readSmallBody :: Wai.Request -> Int -> IO ByteString
readSmallBody req maxLen = go [] 0
  where
    go acc total = do
      chunk <- Wai.getRequestBodyChunk req
      if BS.null chunk
        then pure (BS.concat (reverse acc))
        else
          let nextTotal = total + BS.length chunk
           in if nextTotal > maxLen
                then pure (BS.concat (reverse acc))
                else go (chunk : acc) nextTotal

sessionHashFromId :: SessionId -> Text
sessionHashFromId sid = hashOAuthSecretText sid.unSessionId

resolveOAuthProxyContext :: AppEnv -> Wai.Request -> (Maybe Text, Bool, SessionConfig)
resolveOAuthProxyContext env req =
  let parsedCidrs = either (const []) id (parseTrustedProxyCidrs env.config.server.trustedProxyCidrs)
      proxyRes = resolveProxyContext env.config.server.trustProxyHeaders parsedCidrs req
      isSecure = effectiveSecureCookies env.config.appEnv proxyRes.resolvedIsHttps
      sessCfg = (sessionConfigFromCore env.config) {secureCookies = isSecure}
   in (Just proxyRes.resolvedClientIp, isSecure, sessCfg)

renderPublicProviderError :: OAuthProviderError -> Text
renderPublicProviderError OAuthFrontChannelIdTokenRejected =
  "Front-channel id_token parameters are strictly rejected."
renderPublicProviderError (OAuthInsecureEndpointRejected _) =
  "OAuth provider endpoint configuration is not secure."
renderPublicProviderError (OAuthHttpExchangeFailed _) =
  "Unable to communicate with the OAuth provider."
renderPublicProviderError (OAuthInvalidTokenResponse _) =
  "OAuth authorization code exchange failed."
renderPublicProviderError (OAuthInvalidIdTokenClaims _) =
  "OAuth identity verification failed."
renderPublicProviderError (OAuthUnknownIdTokenKey _) =
  "OAuth identity verification failed."
renderPublicProviderError (OAuthGitHubProfileError _) =
  "Unable to verify profile with OAuth provider."

-- | Throws the error of 'checkOAuthProviders' when it is evaluated.
requireDistinctProviders :: OAuthConfig -> ()
requireDistinctProviders =
  either (throw . userError . T.unpack . renderConfigErrors) id . checkOAuthProviders

{- | Mounts the OAuth2/OIDC WAI sub-application via 'mountWai' (excluded from @routes.ts@).
The mount throws an 'IOError' when it is evaluated if two providers have the same name.
'Haskavel.Routing.validateMountedPrefixes', which generated applications call at startup,
evaluates it. Otherwise this happens at the first request.
-}
oauthWaiMount :: OAuthRuntime -> MountedWai
oauthWaiMount rt =
  requireDistinctProviders rt.oauthRuntimeConfig `seq`
    mountWai rt.oauthRuntimeConfig.oauthMountPath "oauth-social-login" (oauthWaiApp rt)

{- | Multiplexed OAuth2/OIDC WAI sub-application mounted at @/auth/oauth@. It does not
check the configuration. If you use it without 'oauthWaiMount' and with a runtime of your
own, call 'checkOAuthProviders' at startup.
-}
oauthWaiApp :: OAuthRuntime -> Wai.Application
oauthWaiApp rt req respond
  | not rt.oauthRuntimeConfig.oauthEnabled =
      respond (jsonStatusResponse status404 [] "oauth_disabled" "OAuth is disabled.")
  | otherwise =
      case Wai.pathInfo req of
        [provSlug, "redirect"] ->
          if Wai.requestMethod req /= methodGet
            then respond (jsonStatusResponse status405 [] "method_not_allowed" "Method not allowed.")
            else handleStartFlow rt OAuthIntentLogin provSlug req respond
        [provSlug, "callback"] ->
          if Wai.requestMethod req /= methodGet
            then respond (jsonStatusResponse status405 [] "method_not_allowed" "Method not allowed.")
            else handleCallbackFlow rt provSlug req respond
        [provSlug, "link"] ->
          if Wai.requestMethod req /= methodPost
            then respond (jsonStatusResponse status405 [] "method_not_allowed" "Method not allowed.")
            else handleLinkFlow rt provSlug req respond
        [provSlug, "unlink"] ->
          if Wai.requestMethod req /= methodPost
            then respond (jsonStatusResponse status405 [] "method_not_allowed" "Method not allowed.")
            else handleUnlinkFlow rt provSlug req respond
        _ ->
          respond (jsonStatusResponse status404 [] "not_found" "Not found.")

withDbPool ::
  AppEnv ->
  (Wai.Response -> IO Wai.ResponseReceived) ->
  (Pool SqlBackend -> IO Wai.ResponseReceived) ->
  IO Wai.ResponseReceived
withDbPool env respond action =
  case env.dbPool of
    Nothing -> respond (jsonStatusResponse status503 [] "db_unavailable" "Database pool unavailable.")
    Just pool -> action pool

handleStartFlow ::
  OAuthRuntime ->
  OAuthIntent ->
  Text ->
  Wai.Request ->
  (Wai.Response -> IO Wai.ResponseReceived) ->
  IO Wai.ResponseReceived
handleStartFlow rt intent provSlug req respond =
  case lookupOAuthProvider provSlug rt.oauthRuntimeConfig of
    Nothing -> respond (jsonStatusResponse status404 [] "unknown_provider" "Unknown OAuth provider.")
    Just prov -> do
      let env = rt.oauthRuntimeAppEnv
          (mClientIp, isSecure, sCfg) = resolveOAuthProxyContext env req
      (sh, _) <- resolveOrInitSession env.sessionStore env.config.sessionSecret sCfg mClientIp req
      startFlowWithSession rt intent prov sh isSecure req respond

startFlowWithSession ::
  OAuthRuntime ->
  OAuthIntent ->
  OAuthProviderConfig ->
  SessionHandle ->
  Bool ->
  Wai.Request ->
  (Wai.Response -> IO Wai.ResponseReceived) ->
  IO Wai.ResponseReceived
startFlowWithSession rt intent prov sh isSecure req respond =
  withDbPool rt.oauthRuntimeAppEnv respond $ \pool -> do
    let env = rt.oauthRuntimeAppEnv
    st <- currentSessionState sh
    (verifier, challenge) <- generatePkcePair
    oauthState <- generateOAuthState
    mNonce <-
      case prov.providerKind of
        OAuthProviderGitHub -> pure Nothing
        _ -> Just <$> generateOAuthNonce
    ctVerifier <- encryptCodeVerifier env.config.sessionSecret verifier.unPkceVerifier
    now <- env.clock.nowUtc
    let expiresAt = addUTCTime rt.oauthRuntimeConfig.oauthAttemptTtlSeconds now
        mReturnTo = queryParamText req "return_to" >>= sanitizeSafeRelativeUrl
        attemptRec =
          OAuthAttemptRecord
            { attemptStateHash = hashOAuthSecretText oauthState.unOAuthState
            , attemptSessionHash = sessionHashFromId st.activeSessionId
            , attemptProvider = prov.providerName
            , attemptCodeVerifierCiphertext = ctVerifier
            , attemptNonceHash = fmap (hashOAuthSecretText . (.unOAuthNonce)) mNonce
            , attemptIntent = intent
            , attemptAccountId = if intent == OAuthIntentLink then st.activeAccountId else Nothing
            , attemptReturnTo = mReturnTo
            , attemptExpiresAt = expiresAt
            , attemptConsumedAt = Nothing
            , attemptCreatedAt = now
            }
    _ <- runTxPool pool (Right @() <$> insertOAuthAttemptTx attemptRec)
    cookieHdrs <- sessionSetCookieHeadersFromHandle isSecure sh
    let authUrl = buildAuthorizationUrl rt.oauthRuntimeConfig prov challenge oauthState mNonce
        redirStatus = if intent == OAuthIntentLink then status303 else status302
    respond (redirectResponse redirStatus authUrl cookieHdrs)

handleLinkFlow ::
  OAuthRuntime ->
  Text ->
  Wai.Request ->
  (Wai.Response -> IO Wai.ResponseReceived) ->
  IO Wai.ResponseReceived
handleLinkFlow rt provSlug req respond =
  case lookupOAuthProvider provSlug rt.oauthRuntimeConfig of
    Nothing -> respond (jsonStatusResponse status404 [] "unknown_provider" "Unknown OAuth provider.")
    Just prov -> do
      let env = rt.oauthRuntimeAppEnv
          (mClientIp, isSecure, sCfg) = resolveOAuthProxyContext env req
      (sh, _) <- resolveSessionLazy env.sessionStore env.config.sessionSecret sCfg mClientIp req
      st <- currentSessionState sh
      mFormCsrf <- readFormCsrfToken req
      csrfOk <- checkRequestOrFormCsrf sh req mFormCsrf
      if not csrfOk
        then respond (jsonStatusResponse status419 [] "csrf_mismatch" "Invalid or missing CSRF token.")
        else case st.activeAccountId of
          Nothing ->
            respond
              (jsonStatusResponse status401 [] "unauthenticated" "Authentication required to link OAuth provider.")
          Just _ -> startFlowWithSession rt OAuthIntentLink prov sh isSecure req respond

handleUnlinkFlow ::
  OAuthRuntime ->
  Text ->
  Wai.Request ->
  (Wai.Response -> IO Wai.ResponseReceived) ->
  IO Wai.ResponseReceived
handleUnlinkFlow rt provSlug req respond =
  case lookupOAuthProvider provSlug rt.oauthRuntimeConfig of
    Nothing -> respond (jsonStatusResponse status404 [] "unknown_provider" "Unknown OAuth provider.")
    Just prov ->
      withDbPool rt.oauthRuntimeAppEnv respond $ \pool -> do
        let env = rt.oauthRuntimeAppEnv
            (mClientIp, isSecure, sCfg) = resolveOAuthProxyContext env req
        (sh, _) <- resolveSessionLazy env.sessionStore env.config.sessionSecret sCfg mClientIp req
        st <- currentSessionState sh
        mFormCsrf <- readFormCsrfToken req
        csrfOk <- checkRequestOrFormCsrf sh req mFormCsrf
        if not csrfOk
          then respond (jsonStatusResponse status419 [] "csrf_mismatch" "Invalid or missing CSRF token.")
          else case st.activeAccountId of
            Nothing ->
              respond
                ( jsonStatusResponse
                    status401
                    []
                    "unauthenticated"
                    "Authentication required to unlink OAuth provider."
                )
            Just acctId -> do
              mSessRec <- env.sessionStore.loadSession st.activeSessionId
              now <- env.clock.nowUtc
              reauthOk <-
                case mSessRec of
                  Nothing -> pure False
                  Just rec -> rt.oauthRuntimeCheckRecentReauth rec now
              if not reauthOk
                then
                  respond
                    ( jsonStatusResponse
                        status403
                        []
                        "recent_reauth_required"
                        "Recent re-authentication is required before unlinking an OAuth provider."
                    )
                else do
                  let store = rt.oauthRuntimeAccountStore
                  res <- runTxPool pool $ do
                    mAcct <- store.findAccountByIdTx acctId
                    idents <- store.listIdentitiesForAccountTx acctId
                    case mAcct of
                      Nothing -> pure (Left OAuthIdentityNotFound)
                      Just acct ->
                        let hasThisProv = any (\i -> i.identityProvider == prov.providerName) idents
                            hasPassword = not (T.null (T.strip acct.localAccountPasswordHash))
                            otherProvidersCount = length (filter (\i -> i.identityProvider /= prov.providerName) idents)
                         in if not hasThisProv
                              then pure (Left OAuthIdentityNotFound)
                              else
                                if not hasPassword && otherProvidersCount == 0
                                  then pure (Left OAuthCannotUnlinkLastLoginMethod)
                                  else do
                                    deleted <- store.deleteIdentityTx acctId prov.providerName
                                    if deleted then pure (Right ()) else pure (Left OAuthIdentityNotFound)
                  case res of
                    Left OAuthIdentityNotFound ->
                      respond (jsonStatusResponse status404 [] "identity_not_found" "Linked OAuth identity not found.")
                    Left OAuthCannotUnlinkLastLoginMethod ->
                      respond
                        ( jsonStatusResponse
                            status409
                            []
                            "cannot_unlink_last_method"
                            "Cannot unlink your only login method while no local password is set."
                        )
                    Left _ ->
                      respond (jsonStatusResponse status400 [] "unlink_failed" "Failed to unlink OAuth identity.")
                    Right () -> do
                      rt.oauthRuntimeOnSecurityEvent (OAuthIdentityUnlinked acctId prov.providerName)
                      cookieHdrs <- sessionSetCookieHeadersFromHandle isSecure sh
                      respond (redirectResponse status303 rt.oauthRuntimeConfig.oauthPostUnlinkRedirect cookieHdrs)

handleCallbackFlow ::
  OAuthRuntime ->
  Text ->
  Wai.Request ->
  (Wai.Response -> IO Wai.ResponseReceived) ->
  IO Wai.ResponseReceived
handleCallbackFlow rt provSlug req respond =
  case lookupOAuthProvider provSlug rt.oauthRuntimeConfig of
    Nothing -> respond (jsonStatusResponse status404 [] "unknown_provider" "Unknown OAuth provider.")
    Just prov
      | Just _ <- queryParamText req "id_token" ->
          respond
            ( jsonStatusResponse
                status400
                []
                "front_channel_id_token_rejected"
                "Front-channel id_token parameters are strictly rejected."
            )
      | Just _ <- queryParamText req "access_token" ->
          respond
            ( jsonStatusResponse
                status400
                []
                "front_channel_token_rejected"
                "Front-channel access_token parameters are strictly rejected."
            )
      | Just errCode <- queryParamText req "error" ->
          respond
            (jsonStatusResponse status400 [] "provider_error" ("OAuth provider returned error: " <> errCode))
      | otherwise ->
          case (queryParamText req "code", queryParamText req "state") of
            (Just code, Just rawState)
              | not (T.null (T.strip code)) && not (T.null (T.strip rawState)) ->
                  withDbPool rt.oauthRuntimeAppEnv respond $ \pool -> do
                    let env = rt.oauthRuntimeAppEnv
                        (mClientIp, isSecure, sCfg) = resolveOAuthProxyContext env req
                    (sh, _) <- resolveSessionLazy env.sessionStore env.config.sessionSecret sCfg mClientIp req
                    st <- currentSessionState sh
                    if not st.activeMaterialized
                      then
                        respond
                          ( jsonStatusResponse
                              status400
                              []
                              "invalid_or_replayed_state"
                              "OAuth state is invalid, expired, mismatched to session, or already consumed."
                          )
                      else do
                        now <- env.clock.nowUtc
                        let stateHash = hashOAuthSecretText rawState
                            sessHash = sessionHashFromId st.activeSessionId
                        eAttempt <-
                          runTxPool
                            pool
                            (Right @() <$> consumeOAuthAttemptTx stateHash sessHash prov.providerName now)
                        case eAttempt of
                          Right (Just attempt) ->
                            case decryptCodeVerifier env.config.sessionSecret attempt.attemptCodeVerifierCiphertext of
                              Left decErr ->
                                respond (jsonStatusResponse status400 [] "pkce_decrypt_failed" decErr)
                              Right plainVerifier -> do
                                -- Verify link-intent account binding BEFORE exchanging code if session changed
                                if attempt.attemptIntent == OAuthIntentLink
                                  && (st.activeAccountId /= attempt.attemptAccountId || attempt.attemptAccountId == Nothing)
                                  then
                                    respond
                                      ( jsonStatusResponse
                                          status403
                                          []
                                          "link_account_mismatch"
                                          "Active session account does not match OAuth link attempt."
                                      )
                                  else do
                                    eIdent <-
                                      exchangeAuthorizationCode
                                        rt.oauthRuntimeHttpManager
                                        rt.oauthRuntimeJwksCache
                                        rt.oauthRuntimeConfig
                                        prov
                                        code
                                        (PkceVerifier plainVerifier)
                                        attempt.attemptNonceHash
                                        now
                                    case eIdent of
                                      Left provErr -> do
                                        logWithLevel
                                          env.logger
                                          LogWarn
                                          Nothing
                                          "oauth.provider.exchange_failed"
                                          ( Map.fromList
                                              [ ("provider", toJSON prov.providerName)
                                              , ("reason", toJSON (T.pack (show provErr)))
                                              ]
                                          )
                                        respond
                                          ( jsonStatusResponse
                                              status400
                                              []
                                              "oauth_exchange_failed"
                                              (renderPublicProviderError provErr)
                                          )
                                      Right ident -> do
                                        warnPaddedSubject env ident
                                        case attempt.attemptIntent of
                                          OAuthIntentLink ->
                                            completeLinkCallback rt pool sh isSecure attempt ident now respond
                                          OAuthIntentLogin ->
                                            completeLoginCallback rt pool sh isSecure attempt ident now respond
                          _ ->
                            respond
                              ( jsonStatusResponse
                                  status400
                                  []
                                  "invalid_or_replayed_state"
                                  "OAuth state is invalid, expired, mismatched to session, or already consumed."
                              )
            _ ->
              respond
                (jsonStatusResponse status400 [] "missing_callback_params" "Missing code or state parameter.")

{- | OpenID Connect compares subject IDs exactly. Versions before 0.4.0.0 trimmed them,
so an account from then can have another ID than the provider now gives.
-}
warnPaddedSubject :: AppEnv -> OAuthUserIdentity -> IO ()
warnPaddedSubject env ident =
  when (T.strip ident.oiSubject /= ident.oiSubject) $
    logWithLevel
      env.logger
      LogWarn
      Nothing
      "oauth.identity.subject_outer_whitespace"
      ( Map.fromList
          [ ("provider", toJSON ident.oiProvider)
          ,
            ( "reason"
            , "The subject ID starts or ends with whitespace and is used unchanged. An account that was stored before 0.4.0.0 has the trimmed ID and must be corrected."
            )
          ]
      )

completeLinkCallback ::
  OAuthRuntime ->
  Pool SqlBackend ->
  SessionHandle ->
  Bool ->
  OAuthAttemptRecord ->
  OAuthUserIdentity ->
  UTCTime ->
  (Wai.Response -> IO Wai.ResponseReceived) ->
  IO Wai.ResponseReceived
completeLinkCallback rt pool sh isSecure attempt ident now respond = do
  st <- currentSessionState sh
  case (attempt.attemptAccountId, st.activeAccountId) of
    (Just expectedAcctId, Just activeAcctId)
      | expectedAcctId == activeAcctId -> do
          let store = rt.oauthRuntimeAccountStore
          res <- runTxPool pool $ do
            mExisting <- store.findIdentityByProviderSubjectTx ident.oiProvider ident.oiSubject
            case mExisting of
              Just existing
                | existing.identityAccountId == activeAcctId -> pure (Right ())
                | otherwise -> pure (Left OAuthIdentityAlreadyBoundToOtherAccount)
              Nothing -> do
                _ <- store.insertIdentityTx activeAcctId ident now
                pure (Right ())
          case res of
            Left OAuthIdentityAlreadyBoundToOtherAccount ->
              respond
                ( jsonStatusResponse
                    status409
                    []
                    "identity_already_bound"
                    "This external identity is already linked to another account."
                )
            Left _ ->
              respond (jsonStatusResponse status400 [] "link_failed" "Failed to link external identity.")
            Right () -> do
              rt.oauthRuntimeOnSecurityEvent (OAuthIdentityLinked activeAcctId ident.oiProvider)
              cookieHdrs <- sessionSetCookieHeadersFromHandle isSecure sh
              let target = fromMaybe rt.oauthRuntimeConfig.oauthPostLinkRedirect attempt.attemptReturnTo
              respond (redirectResponse status303 target cookieHdrs)
    _ ->
      respond
        ( jsonStatusResponse
            status403
            []
            "link_account_mismatch"
            "Active session account does not match OAuth link attempt."
        )

completeLoginCallback ::
  OAuthRuntime ->
  Pool SqlBackend ->
  SessionHandle ->
  Bool ->
  OAuthAttemptRecord ->
  OAuthUserIdentity ->
  UTCTime ->
  (Wai.Response -> IO Wai.ResponseReceived) ->
  IO Wai.ResponseReceived
completeLoginCallback rt pool sh isSecure attempt ident now respond = do
  let store = rt.oauthRuntimeAccountStore
      policy = rt.oauthRuntimeConfig.oauthLinkingPolicy
  txRes <- runTxPool pool $ do
    mExistingIdent <- store.findIdentityByProviderSubjectTx ident.oiProvider ident.oiSubject
    case mExistingIdent of
      Just existing -> pure (Right (existing.identityAccountId, False))
      Nothing ->
        case ident.oiEmail >>= (\e -> let s = T.toLower (T.strip e) in if T.null s then Nothing else Just s) of
          Nothing -> pure (Left OAuthMissingProviderEmail)
          Just em -> do
            mLocalAcct <- store.findAccountByEmailTx em
            case mLocalAcct of
              Nothing -> do
                let verifiedAt = if ident.oiEmailVerified then Just now else Nothing
                    displayName = fromMaybe em ident.oiDisplayName
                newAcctId <- store.createOAuthAccountTx em displayName verifiedAt now
                _ <- store.insertIdentityTx newAcctId ident now
                pure (Right (newAcctId, False))
              Just localAcct ->
                -- Pre-registration account-hijack defence:
                -- NEVER auto-link if local account email_verified_at IS NULL, OR if provider email is unverified.
                case localAcct.localAccountEmailVerifiedAt of
                  Nothing -> pure (Left OAuthUnverifiedLocalAccountConflict)
                  Just _ ->
                    if not ident.oiEmailVerified
                      then pure (Left OAuthManualLinkingRequired)
                      else case policy of
                        OAuthManualLinkOnly ->
                          pure (Left OAuthManualLinkingRequired)
                        OAuthVerifiedEmailRequireReauth ->
                          pure (Left OAuthReauthRequiredForLink)
                        OAuthVerifiedEmailClearPassword -> do
                          store.clearAccountPasswordHashTx localAcct.localAccountId now
                          _ <- store.insertIdentityTx localAcct.localAccountId ident now
                          pure (Right (localAcct.localAccountId, True))
  case txRes of
    Left OAuthUnverifiedLocalAccountConflict ->
      respond
        ( jsonStatusResponse
            status409
            []
            "unverified_local_account_conflict"
            "An unverified local account already uses this email. Verify or sign in locally before linking."
        )
    Left OAuthManualLinkingRequired ->
      respond
        ( jsonStatusResponse
            status409
            []
            "manual_linking_required"
            "An account with this email already exists. Sign in locally and link this provider from security settings."
        )
    Left OAuthReauthRequiredForLink ->
      respond
        ( jsonStatusResponse
            status409
            []
            "reauth_required_for_link"
            "Re-authenticate with your local password before linking this OAuth provider."
        )
    Left OAuthMissingProviderEmail ->
      respond
        ( jsonStatusResponse
            status400
            []
            "missing_provider_email"
            "OAuth provider did not supply an email address required to create an account."
        )
    Left _ ->
      respond (jsonStatusResponse status400 [] "oauth_login_failed" "OAuth sign-in failed.")
    Right (acctId, clearedPassword) -> do
      -- Rotate session ID and CSRF token immediately on sign-in
      newState <- rotateHandleSession sh (Just acctId)
      if clearedPassword
        then do
          _ <- rt.oauthRuntimeAppEnv.sessionStore.revokeAccountSessions acctId (Just newState.activeSessionId)
          rt.oauthRuntimeOnSecurityEvent (OAuthPasswordClearedOnVerifiedLink acctId ident.oiProvider)
        else pure ()
      cookieHdrs <- sessionSetCookieHeadersFromHandle isSecure sh
      let target = fromMaybe rt.oauthRuntimeConfig.oauthPostLoginRedirect attempt.attemptReturnTo
      respond (redirectResponse status303 target cookieHdrs)
