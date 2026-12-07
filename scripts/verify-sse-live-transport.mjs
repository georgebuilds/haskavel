#!/usr/bin/env node
/**
 * Verifies starter/resources/js/generated/sseLiveTransport.ts against
 * @inertiajs/core 3.11.0 LiveChannelTransport semantics:
 *   - Multiplexes multiple channels onto ONE EventSource per browser tab
 *   - Captures socketId from `event: connected` and exposes it for X-Socket-Id
 *   - Routes `event: inertia.live` frames to subscribed channel handlers
 *   - Cycles onStatusChange(false) -> onStatusChange(true) on `event: resync`
 *   - Permanently closes stream and clears socketId on `event: revoked`
 */
import assert from 'node:assert/strict'
import { readFileSync } from 'node:fs'
import { resolve, dirname } from 'node:path'
import { fileURLToPath } from 'node:url'
import { createRequire } from 'node:module'

const __dirname = dirname(fileURLToPath(import.meta.url))
const repoRoot = resolve(__dirname, '..')
const starterRequire = createRequire(resolve(repoRoot, 'starter/package.json'))
const ts = starterRequire('typescript')

const tsPath = resolve(repoRoot, 'starter/resources/js/generated/sseLiveTransport.ts')
const sourceText = readFileSync(tsPath, 'utf8')
const transpiled = ts.transpileModule(sourceText, {
  compilerOptions: {
    module: ts.ModuleKind.ESNext,
    target: ts.ScriptTarget.ES2022,
  },
})

const dataUrl = `data:text/javascript;base64,${Buffer.from(transpiled.outputText, 'utf8').toString('base64')}`
const mod = await import(dataUrl)

class FakeEventSource {
  constructor(url) {
    this.url = url
    this.closed = false
    this.listeners = new Map()
  }
  addEventListener(type, fn) {
    if (!this.listeners.has(type)) this.listeners.set(type, new Set())
    this.listeners.get(type).add(fn)
  }
  close() {
    this.closed = true
  }
  emit(type, data) {
    const fns = this.listeners.get(type)
    if (!fns) return
    for (const fn of fns) fn({ data })
  }
}

const createdSources = []
const statuses = []
let revokedCount = 0

const transport = mod.createSseLiveTransport({
  endpoint: '/broadcasting/stream',
  onRevoked: () => {
    revokedCount += 1
  },
  eventSourceFactory: (url) => {
    const src = new FakeEventSource(url)
    createdSources.push(src)
    return src
  },
})

const stopStatus = transport.onStatusChange((connected) => statuses.push(connected))

const receivedA = []
const receivedB = []
const receivedC = []

// Synchronous multi-channel subscriptions in the same turn coalesce into ONE EventSource
const unsubA = transport.subscribeToChannel({ type: 'public', name: 'announcements' }, (p) => receivedA.push(p))
const unsubB = transport.subscribeToChannel({ type: 'private', name: 'posts.42' }, (p) => receivedB.push(p))
assert.equal(createdSources.length, 0)
await Promise.resolve()
assert.equal(createdSources.length, 1)
assert.equal(createdSources[0].closed, false)
assert.equal(createdSources[0].url, '/broadcasting/stream?channels=private%3Aposts.42%2Cpublic%3Aannouncements')

// Adding another channel in a later turn replaces the single multiplexed EventSource
const unsubC = transport.subscribeToChannel({ type: 'public', name: 'status' }, (p) => receivedC.push(p))
await Promise.resolve()
assert.equal(createdSources.length, 2)
assert.equal(createdSources[0].closed, true)
assert.equal(createdSources[1].closed, false)
assert.equal(
  createdSources[1].url,
  '/broadcasting/stream?channels=private%3Aposts.42%2Cpublic%3Aannouncements%2Cpublic%3Astatus',
)
unsubC()
await Promise.resolve()
assert.equal(createdSources.length, 3)
assert.equal(createdSources[1].closed, true)
assert.equal(createdSources[2].closed, false)
assert.equal(createdSources[2].url, '/broadcasting/stream?channels=private%3Aposts.42%2Cpublic%3Aannouncements')

// event: connected populates socketId() for Inertia X-Socket-Id header
createdSources[2].emit('connected', JSON.stringify({ socketId: 'sock_test_123' }))
assert.equal(transport.socketId(), 'sock_test_123')
assert.deepEqual(statuses, [true])

// Subscribing a duplicate handler to an already-open channel after socketId is set must NOT reopen EventSource
const receivedDup = []
const unsubDup = transport.subscribeToChannel({ type: 'public', name: 'announcements' }, (p) => receivedDup.push(p))
await Promise.resolve()
assert.equal(createdSources.length, 3)
assert.equal(createdSources[2].closed, false)
unsubDup()
await Promise.resolve()
assert.equal(createdSources.length, 3)
assert.equal(createdSources[2].closed, false)

// event: inertia.live routes strictly to the matching channel
createdSources[2].emit(
  'inertia.live',
  JSON.stringify({
    channel: { type: 'private', name: 'posts.42' },
    __inertia: { event: 'post.updated', props: { title: 'Updated' }, socketId: 'sock_other' },
  }),
)
assert.equal(receivedA.length, 0)
assert.equal(receivedB.length, 1)
assert.equal(receivedB[0].__inertia.event, 'post.updated')
assert.equal(receivedB[0].__inertia.props.title, 'Updated')

// event: resync cycles onStatusChange(false) -> onStatusChange(true) so Inertia refreshes live props
createdSources[2].emit('resync', JSON.stringify({ reason: 'transport_reconnected' }))
assert.deepEqual(statuses, [true, false, true])

// event: revoked closes EventSource permanently, clears socketId, and notifies onRevoked
createdSources[2].emit('revoked', JSON.stringify({ reason: 'session_revoked' }))
assert.equal(createdSources[2].closed, true)
assert.equal(transport.socketId(), null)
assert.equal(revokedCount, 1)
assert.deepEqual(statuses, [true, false, true, false])

unsubA()
unsubB()
await Promise.resolve()
stopStatus()
console.log('sseLiveTransport.ts contract verification: PASS')
