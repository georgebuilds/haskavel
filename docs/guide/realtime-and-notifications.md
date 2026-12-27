# Realtime SSE channels and notifications

Haskavel provides stream-safe Server-Sent Events (SSE) broadcasting aligned with `@inertiajs/core 3.11.0` `liveProps`, alongside transactional multi-channel notifications backed by SQL migration `0010_create_notifications.sql`.

## Architecture overview

- **Default dependency hygiene:** Broadcasting and notifications live in `haskavel-core` with zero WebSocket stacks, zero external HTTP/TLS clients, and zero extra Hackage dependencies in default `cabal.project`.
- **Single multiplexed stream per browser tab:** `starter/resources/js/generated/sseLiveTransport.ts` implements `@inertiajs/core 3.11.0`'s `LiveChannelTransport` over one `EventSource` connection at `GET /broadcasting/stream`, avoiding HTTP/1.1's six-connections-per-origin browser limit.
- **Public and private channels:** `ChannelType` models `PublicChannel` (`public`) and `PrivateChannel` (`private`) matching Inertia 3.11's `LiveChannel`. Cross-node presence channels require distributed heartbeat and eviction state and are deferred from v1.
- **Pluggable transports:**
  - `BroadcastInMemory`: process-local fan-out for development, tests, and single-node SQLite.
  - `BroadcastPgNotify`: dedicated PostgreSQL 16 `LISTEN/NOTIFY` connection outside `Pool SqlBackend` with automatic reconnect backoff, re-`LISTEN`, and client resync events.
  - `BroadcastExternal "redis"`: thin Valkey 8/9 / Redis 7 Pub/Sub adapter in `Haskavel.Driver.Redis.Broadcast` (`cabal.project.drivers`, `+with-redis`).

## Configuring broadcasting

| Variable | Default | Purpose |
| --- | --- | --- |
| `BROADCAST_DRIVER` | `memory` (dev/test/SQLite), `pgnotify` (Production + PostgreSQL) | Selects `memory`, `pgnotify`, or `redis`. `pgnotify` is rejected at startup on SQLite; `memory` is rejected in Production unless `ALLOW_LOCAL_STATE_IN_PRODUCTION=true`. |
| `BROADCAST_HEARTBEAT_SECONDS` | `15` | SSE keepalive comment interval (`1..15` seconds). |
| `BROADCAST_REVOCATION_CHECK_SECONDS` | `30` | Private-stream session re-validation interval (`1..30` seconds). |
| `BROADCAST_AUTH_TIMEOUT_MS` | `3000` | Bounded deadline (`50..30000` ms) for async `AppM` channel authorizers. |
| `BROADCAST_MAX_PAYLOAD_BYTES` | `7168` | Maximum serialized envelope size (`256..7168` bytes, safely below PostgreSQL's 8000-byte `NOTIFY` cap). |

### Middleware safety and graceful drain

Long-lived SSE connections must not be killed by normal HTTP request timeouts or distort latency histograms:

1. Use `withRequestTimeoutExcept isBroadcastStreamRequest` from `Haskavel.Core.Lifecycle` so normal routes keep their `HTTP_REQUEST_TIMEOUT_SECONDS` deadline while `/broadcasting/stream` survives indefinitely.
2. Connect admission is rate-limited once via `defaultBroadcastRateLimitRule`; heartbeats and delivered events over an open stream never consume additional rate-limit quota.
3. `withRequestObservabilityMiddleware` detects `text/event-stream` responses and omits their multi-hour open duration from `http.request.duration_ms`.
4. Every open SSE response emits `Content-Type: text/event-stream; charset=utf-8`, `Cache-Control: no-cache, no-transform`, `X-Accel-Buffering: no`, and a `retry:` hint without permissive CORS headers, and closes immediately when `ShutdownHandle` enters graceful drain.

## Fail-closed channel authorization and revocation

Mount `/broadcasting/stream` through `mountSubApp` using `broadcastStreamMount` (which wraps `broadcastStreamWaiApp`) so it stays outside `routes.ts`:

```haskell
import Haskavel.Auth.Policy (PolicyError (..))
import Haskavel.Broadcast (
  Channel (..),
  ChannelRegistry,
  broadcastStreamMount,
  defaultBroadcastStreamConfig,
  emptyChannelRegistry,
  registerPrivateChannel,
  registerPublicChannel,
 )

appChannels :: ChannelRegistry
appChannels =
  registerPrivateChannel
    ("accounts." `T.isPrefixOf`)
    ( \principal ch ->
        if ch.channelName == "accounts." <> principal.principalId
          then pure (Right ())
          else pure (Left (PolicyForbidden "broadcast.subscribe" "Not authorized for channel."))
    )
    (registerPublicChannel (== "announcements") emptyChannelRegistry)
```

- Unauthenticated guests requesting any `private:*` channel receive `401 Unauthorized`.
- Unauthorized principals, unregistered channel names, or unsupported channel types (such as `presence:*`) receive `403 Forbidden`.
- Open private SSE streams re-check `SessionStore.loadSession` at least every `30s`. After logout, password reset, or `revokeAccountSessions`, the server emits `event: revoked` and closes the stream immediately.

## Inertia 3.11 `liveProps` and `sseLiveTransport.ts`

Attach `liveProps` metadata to any Inertia envelope using `liveProp` / `withLivePropsEnvelope` from `Haskavel.Inertia`:

```haskell
import Data.Map.Strict qualified as Map
import Haskavel.Broadcast (ChannelType (..), mkChannel)
import Haskavel.Inertia (liveProp, withLivePropsEnvelope)
```

On the client (Vue 3 or React 19), pass `createSseLiveTransport()` from `resources/js/generated/sseLiveTransport.ts` to Inertia's `live` option:

```ts
import { createSseLiveTransport } from './generated/sseLiveTransport'

const live = {
  transport: createSseLiveTransport({
    endpoint: '/broadcasting/stream',
    onRevoked: () => window.location.assign('/login'),
  }),
}
```

- `event: connected` provides the server-minted `socketId` so Inertia sends `X-Socket-Id` on requests, allowing `broadcastExcludeSocketId` (`toOthers`) to skip echoing updates back to the originating tab.
- `event: resync` (emitted automatically when PG `LISTEN` or Valkey Pub/Sub reconnects) cycles `onStatusChange(false)` then `onStatusChange(true)` so Inertia refreshes all active live props without server-side event replay.

## PostgreSQL 16 `LISTEN/NOTIFY` and Valkey Pub/Sub

- `newPgNotifyBroadcastBroker` opens a dedicated `postgresql-simple` connection strictly outside `Pool SqlBackend` and verifies `LISTEN` session persistence at startup, rejecting PgBouncer transaction pooling (`pgbouncer=true` or `pool_mode=transaction`) with `BroadcastPgBouncerUnsupported`.
- `broadcastTx` executes `SELECT pg_notify('haskavel_broadcast', ?)` directly inside `TxM` on PostgreSQL so notifications are delivered atomically only on `COMMIT` and discarded on `ROLLBACK`.
- On in-memory, SQLite, or Valkey (`acquireRedisBroadcastBroker` from `Haskavel.Driver.Redis.Broadcast`) transports, `broadcastTx` queues a post-commit hook that publishes only after `COMMIT` succeeds and rolls back cleanly with savepoints.

## Multi-channel `TxM` notifications (`0010`)

Migration `0010_create_notifications.sql` (with its SQLite 3 companion) adds the framework-owned `notification_record` table with `notification_version INTEGER NOT NULL DEFAULT 1`.

Use `enqueueNotificationTx` from `Haskavel.Notifications` inside any `TxM` transaction:

- **Atomic rollback:** Rolling back `TxM` guarantees zero `notification_record` rows, zero mail jobs, and zero broadcast jobs.
- **Idempotent email delivery:** `NotifyMail` enqueues a versioned `mail.send` job carrying deterministic idempotency key `notif:<id>:mail` (propagated to `MailMessage.mailIdempotencyKey` and SMTP `X-Idempotency-Key`) so worker retries never send duplicate emails.
- **Broadcast fan-out:** `NotifyBroadcast ch` enqueues a versioned `notification.broadcast` durable job consumed by `notificationBroadcastJobDefinition`.
- **Cross-user IDOR protection:** `markNotificationReadTx` scopes updates with `WHERE id = ? AND recipient_id = ?`, and `markNotificationReadOr404` throws `NotFoundError` (`404 Not Found`, never `403`) on zero matching rows.
- **Retention pruning:** Schedule `pruneReadNotificationsTx` to delete read rows older than your retention cutoff.

## Testing helpers

`Haskavel.Test.Broadcast` and `Haskavel.Test.Notifications` (re-exported by `Haskavel.Test`) provide `CapturingBroadcastBroker` (`assertBroadcastCount`, `assertBroadcastOnChannel`, `assertNoBroadcasts`) and `CapturingNotificationSpy` (`assertNotificationCount`, `assertNotificationSentTo`, `assertNotificationChannels`).
