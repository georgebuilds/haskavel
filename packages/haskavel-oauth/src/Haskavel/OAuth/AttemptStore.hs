{- |
Module      : Haskavel.OAuth.AttemptStore
Description : Single-use DB-backed OAuth2/OIDC login and link attempt storage (PostgreSQL 16 and SQLite 3).
License     : MIT

Stores ephemeral OAuth PKCE/state/nonce attempts in @oauth_login_attempt@
(migration @0011_create_oauth_identities.sql@) instead of @FlashBag@, bound to
the materialized session hash and consumed atomically exactly once.
-}
module Haskavel.OAuth.AttemptStore (
  OAuthIntent (..),
  OAuthAttemptRecord (..),
  intentToText,
  intentFromText,
  insertOAuthAttemptTx,
  consumeOAuthAttemptTx,
  pruneExpiredOAuthAttemptsTx,
) where

import Control.Monad.Reader (ReaderT (..), runReaderT)
import Data.Int (Int64)
import Data.Text (Text)
import Data.Time (UTCTime)
import Database.Persist.Sql (
  PersistValue (..),
  Single (..),
  SqlBackend,
  rawExecute,
  rawExecuteCount,
  rawSql,
 )
import Database.PostgreSQL.Simple qualified as PG
import Haskavel.Data.Tx (TxM)
import Haskavel.Data.Tx.Internal (TxBackendHandle (..), TxEnv (..), TxM (..))

data OAuthIntent
  = OAuthIntentLogin
  | OAuthIntentLink
  deriving stock (Eq, Ord, Show)

intentToText :: OAuthIntent -> Text
intentToText OAuthIntentLogin = "login"
intentToText OAuthIntentLink = "link"

intentFromText :: Text -> Maybe OAuthIntent
intentFromText "login" = Just OAuthIntentLogin
intentFromText "link" = Just OAuthIntentLink
intentFromText _ = Nothing

data OAuthAttemptRecord = OAuthAttemptRecord
  { attemptStateHash :: !Text
  , attemptSessionHash :: !Text
  , attemptProvider :: !Text
  , attemptCodeVerifierCiphertext :: !Text
  , attemptNonceHash :: !(Maybe Text)
  , attemptIntent :: !OAuthIntent
  , attemptAccountId :: !(Maybe Int64)
  , attemptReturnTo :: !(Maybe Text)
  , attemptExpiresAt :: !UTCTime
  , attemptConsumedAt :: !(Maybe UTCTime)
  , attemptCreatedAt :: !UTCTime
  }
  deriving stock (Eq, Show)

-- | Inserts a fresh single-use OAuth attempt row inside 'TxM'.
insertOAuthAttemptTx :: OAuthAttemptRecord -> TxM ()
insertOAuthAttemptTx rec =
  TxM . ReaderT $ \txEnv ->
    case txEnv.backendHandle of
      TxPostgres conn -> do
        _ <-
          PG.execute
            conn
            "INSERT INTO oauth_login_attempt \
            \(state_hash, session_hash, provider, code_verifier_ciphertext, nonce_hash, intent, account_id, return_to, expires_at, consumed_at, created_at) \
            \VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, NULL, ?)"
            ( rec.attemptStateHash
            , rec.attemptSessionHash
            , rec.attemptProvider
            , rec.attemptCodeVerifierCiphertext
            , rec.attemptNonceHash
            , intentToText rec.attemptIntent
            , rec.attemptAccountId
            , rec.attemptReturnTo
            , rec.attemptExpiresAt
            , rec.attemptCreatedAt
            )
        pure ()
      TxSqlite ->
        flip runReaderT txEnv.sqlBackend $
          rawExecute
            "INSERT INTO oauth_login_attempt \
            \(state_hash, session_hash, provider, code_verifier_ciphertext, nonce_hash, intent, account_id, return_to, expires_at, consumed_at, created_at) \
            \VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, NULL, ?)"
            [ PersistText rec.attemptStateHash
            , PersistText rec.attemptSessionHash
            , PersistText rec.attemptProvider
            , PersistText rec.attemptCodeVerifierCiphertext
            , maybe PersistNull PersistText rec.attemptNonceHash
            , PersistText (intentToText rec.attemptIntent)
            , maybe PersistNull PersistInt64 rec.attemptAccountId
            , maybe PersistNull PersistText rec.attemptReturnTo
            , PersistUTCTime rec.attemptExpiresAt
            , PersistUTCTime rec.attemptCreatedAt
            ]

{- | Atomically consumes an unexpired, unconsumed OAuth attempt matching
@(state_hash, session_hash, provider)@. A second callback replaying the same
state returns 'Nothing'.
-}
consumeOAuthAttemptTx ::
  Text ->
  Text ->
  Text ->
  UTCTime ->
  TxM (Maybe OAuthAttemptRecord)
consumeOAuthAttemptTx stateHash sessionHash provider now =
  TxM . ReaderT $ \txEnv ->
    case txEnv.backendHandle of
      TxPostgres conn -> do
        rows <-
          PG.query
            conn
            "UPDATE oauth_login_attempt \
            \SET consumed_at = ? \
            \WHERE state_hash = ? \
            \  AND session_hash = ? \
            \  AND provider = ? \
            \  AND consumed_at IS NULL \
            \  AND expires_at > ? \
            \RETURNING state_hash, session_hash, provider, code_verifier_ciphertext, \
            \          nonce_hash, intent, account_id, return_to, expires_at, consumed_at, created_at"
            (now, stateHash, sessionHash, provider, now) ::
            IO
              [ ( Text
                , Text
                , Text
                , Text
                , Maybe Text
                , Text
                , Maybe Int64
                , Maybe Text
                , UTCTime
                , Maybe UTCTime
                , UTCTime
                )
              ]
        pure $ case rows of
          [(sh, sessH, prov, ct, mNonce, intentTxt, mAcct, mRet, expAt, mCons, createdAt)] ->
            case intentFromText intentTxt of
              Just intentVal ->
                Just
                  OAuthAttemptRecord
                    { attemptStateHash = sh
                    , attemptSessionHash = sessH
                    , attemptProvider = prov
                    , attemptCodeVerifierCiphertext = ct
                    , attemptNonceHash = mNonce
                    , attemptIntent = intentVal
                    , attemptAccountId = mAcct
                    , attemptReturnTo = mRet
                    , attemptExpiresAt = expAt
                    , attemptConsumedAt = mCons
                    , attemptCreatedAt = createdAt
                    }
              Nothing -> Nothing
          _ -> Nothing
      TxSqlite ->
        flip runReaderT txEnv.sqlBackend $ do
          affected <-
            rawExecuteCount
              "UPDATE oauth_login_attempt \
              \SET consumed_at = ? \
              \WHERE state_hash = ? \
              \  AND session_hash = ? \
              \  AND provider = ? \
              \  AND consumed_at IS NULL \
              \  AND expires_at > ?"
              [ PersistUTCTime now
              , PersistText stateHash
              , PersistText sessionHash
              , PersistText provider
              , PersistUTCTime now
              ]
          if affected /= 1
            then pure Nothing
            else do
              rows <-
                rawSql
                  "SELECT state_hash, session_hash, provider, code_verifier_ciphertext, \
                  \       nonce_hash, intent, account_id, return_to, expires_at, consumed_at, created_at \
                  \FROM oauth_login_attempt \
                  \WHERE state_hash = ?"
                  [PersistText stateHash] ::
                  ReaderT
                    SqlBackend
                    IO
                    [ ( Single Text
                      , Single Text
                      , Single Text
                      , Single Text
                      , Single (Maybe Text)
                      , Single Text
                      , Single (Maybe Int64)
                      , Single (Maybe Text)
                      , Single UTCTime
                      , Single (Maybe UTCTime)
                      , Single UTCTime
                      )
                    ]
              pure $ case rows of
                [ ( Single sh
                    , Single sessH
                    , Single prov
                    , Single ct
                    , Single mNonce
                    , Single intentTxt
                    , Single mAcct
                    , Single mRet
                    , Single expAt
                    , Single mCons
                    , Single createdAt
                    )
                  ] ->
                    case intentFromText intentTxt of
                      Just intentVal ->
                        Just
                          OAuthAttemptRecord
                            { attemptStateHash = sh
                            , attemptSessionHash = sessH
                            , attemptProvider = prov
                            , attemptCodeVerifierCiphertext = ct
                            , attemptNonceHash = mNonce
                            , attemptIntent = intentVal
                            , attemptAccountId = mAcct
                            , attemptReturnTo = mRet
                            , attemptExpiresAt = expAt
                            , attemptConsumedAt = mCons
                            , attemptCreatedAt = createdAt
                            }
                      Nothing -> Nothing
                _ -> Nothing

-- | Deletes expired or already-consumed login attempts older than the given cutoff.
pruneExpiredOAuthAttemptsTx :: UTCTime -> TxM Int64
pruneExpiredOAuthAttemptsTx cutoff =
  TxM . ReaderT $ \txEnv ->
    case txEnv.backendHandle of
      TxPostgres conn ->
        PG.execute
          conn
          "DELETE FROM oauth_login_attempt WHERE expires_at < ? OR (consumed_at IS NOT NULL AND consumed_at < ?)"
          (cutoff, cutoff)
      TxSqlite ->
        flip runReaderT txEnv.sqlBackend $
          rawExecuteCount
            "DELETE FROM oauth_login_attempt WHERE expires_at < ? OR (consumed_at IS NOT NULL AND consumed_at < ?)"
            [PersistUTCTime cutoff, PersistUTCTime cutoff]
