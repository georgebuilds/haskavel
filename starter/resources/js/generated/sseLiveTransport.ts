import type {
  LiveChannel,
  LiveChannelTransport,
  LiveEnvelope,
  LiveEventHandler,
} from '@inertiajs/core'

export interface SseEventSourceLike {
  addEventListener(type: string, listener: (event: { data?: string }) => void): void
  removeEventListener?(type: string, listener: (event: { data?: string }) => void): void
  close(): void
}

export interface SseLiveTransportOptions {
  /** Base SSE endpoint path (defaults to "/broadcasting/stream"). */
  endpoint?: string
  /** Optional hook invoked when the server closes a private stream with event: revoked. */
  onRevoked?: () => void
  /** Injectable EventSource factory for deterministic unit tests. */
  eventSourceFactory?: (url: string) => SseEventSourceLike
}

interface WireBroadcastFrame extends LiveEnvelope {
  channel?: {
    name?: string
    type?: string
  }
  payload?: unknown
}

export function channelWireKey(channel: LiveChannel): string {
  return `${channel.type}:${channel.name}`
}

/**
 * Framework-agnostic @inertiajs/core 3.11.0 LiveChannelTransport multiplexing
 * every live prop channel over ONE EventSource per browser tab.
 *
 * - Captures the server-minted socketId from `event: connected` and exposes it
 *   to Inertia so requests carry `X-Socket-Id` for `toOthers` exclusion.
 * - Cycles `onStatusChange(false) -> onStatusChange(true)` on `event: resync`
 *   so Inertia immediately refreshes every live prop after transport reconnect.
 * - Closes the stream permanently on `event: revoked` (no reconnect storm after
 *   logout or `revokeAccountSessions`).
 */
export function createSseLiveTransport(
  options: SseLiveTransportOptions = {},
): LiveChannelTransport {
  const endpoint = options.endpoint ?? '/broadcasting/stream'
  const createEventSource: (url: string) => SseEventSourceLike =
    options.eventSourceFactory ??
    ((url: string) => new EventSource(url, { withCredentials: true }))

  const handlersByChannel = new Map<string, Set<LiveEventHandler>>()
  const statusListeners = new Set<(connected: boolean) => void>()

  let activeSource: SseEventSourceLike | null = null
  let activeChannelsKey: string | null = null
  let currentSocketId: string | null = null
  let revoked = false

  const emitStatus = (connected: boolean): void => {
    for (const cb of statusListeners) {
      cb(connected)
    }
  }

  const closeSource = (): void => {
    if (activeSource !== null) {
      activeSource.close()
      activeSource = null
      activeChannelsKey = null
    }
  }

  const getChannelsKey = (): string | null => {
    const keys = Array.from(handlersByChannel.keys()).sort()
    return keys.length === 0 ? null : keys.join(',')
  }

  const buildStreamUrl = (channelsKey: string): string => {
    const params = new URLSearchParams()
    params.set('channels', channelsKey)
    if (currentSocketId !== null) {
      params.set('socketId', currentSocketId)
    }
    return `${endpoint}?${params.toString()}`
  }

  const syncConnection = (): void => {
    if (revoked) {
      closeSource()
      return
    }
    const nextChannelsKey = getChannelsKey()
    if (nextChannelsKey === null) {
      closeSource()
      currentSocketId = null
      return
    }
    if (nextChannelsKey === activeChannelsKey && activeSource !== null) {
      return
    }

    const nextUrl = buildStreamUrl(nextChannelsKey)
    closeSource()
    const source = createEventSource(nextUrl)
    activeSource = source
    activeChannelsKey = nextChannelsKey

    source.addEventListener('connected', (ev) => {
      if (activeSource !== source) {
        return
      }
      if (typeof ev.data === 'string') {
        try {
          const parsed = JSON.parse(ev.data) as { socketId?: unknown }
          if (typeof parsed.socketId === 'string' && parsed.socketId.length > 0) {
            currentSocketId = parsed.socketId
          }
        } catch {
          // Ignore malformed connected frame
        }
      }
      emitStatus(true)
    })

    source.addEventListener('inertia.live', (ev) => {
      if (activeSource !== source || typeof ev.data !== 'string') {
        return
      }
      try {
        const frame = JSON.parse(ev.data) as WireBroadcastFrame
        const chanType = frame.channel?.type
        const chanName = frame.channel?.name
        if (typeof chanType !== 'string' || typeof chanName !== 'string') {
          return
        }
        const key = `${chanType}:${chanName}`
        const listeners = handlersByChannel.get(key)
        if (!listeners) {
          return
        }
        for (const handler of listeners) {
          handler(frame)
        }
      } catch {
        // Ignore malformed broadcast payload
      }
    })

    source.addEventListener('resync', () => {
      if (activeSource !== source) {
        return
      }
      emitStatus(false)
      emitStatus(true)
    })

    source.addEventListener('revoked', () => {
      if (activeSource !== source) {
        return
      }
      revoked = true
      closeSource()
      currentSocketId = null
      emitStatus(false)
      options.onRevoked?.()
    })

    source.addEventListener('error', () => {
      if (activeSource !== source) {
        return
      }
      emitStatus(false)
    })
  }

  let syncScheduled = false

  const scheduleSync = (): void => {
    if (syncScheduled) {
      return
    }
    syncScheduled = true
    queueMicrotask(() => {
      syncScheduled = false
      syncConnection()
    })
  }

  return {
    subscribeToChannel(channel: LiveChannel, handler: LiveEventHandler): VoidFunction {
      revoked = false
      const key = channelWireKey(channel)
      let set = handlersByChannel.get(key)
      if (!set) {
        set = new Set<LiveEventHandler>()
        handlersByChannel.set(key, set)
      }
      set.add(handler)
      scheduleSync()

      return () => {
        const existing = handlersByChannel.get(key)
        if (existing) {
          existing.delete(handler)
          if (existing.size === 0) {
            handlersByChannel.delete(key)
          }
        }
        scheduleSync()
      }
    },

    socketId(): string | null {
      return currentSocketId
    },

    onStatusChange(callback: (connected: boolean) => void): VoidFunction {
      statusListeners.add(callback)
      return () => {
        statusListeners.delete(callback)
      }
    },
  }
}
