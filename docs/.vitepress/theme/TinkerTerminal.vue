<script setup lang="ts">
import { computed, onBeforeUnmount, onMounted, ref } from 'vue'
import { data as pins } from '../toolchain.data'

interface CodeToken {
  text: string
  cls?: string
}

interface TimelineStep {
  delayMs: number
  apply: () => void
}

const STEP1_TOKENS: CodeToken[] = [
  { text: 'haskavel', cls: 'lh-tk-cmd' },
  { text: ' ' },
  { text: 'tinker', cls: 'lh-tk-arg' },
]

const STEP2_TOKENS: CodeToken[] = [
  { text: 'Dev', cls: 'lh-tk-mod' },
  { text: '.', cls: 'lh-tk-op' },
  { text: 'runTinkerTx', cls: 'lh-tk-fn' },
  { text: ' $ ', cls: 'lh-tk-op' },
  { text: 'Haskavel.Data', cls: 'lh-tk-mod' },
  { text: '.', cls: 'lh-tk-op' },
  { text: 'runSql', cls: 'lh-tk-fn' },
  { text: ' $ ', cls: 'lh-tk-op' },
  { text: 'Database.Persist', cls: 'lh-tk-mod' },
  { text: '.', cls: 'lh-tk-op' },
  { text: 'selectFirst', cls: 'lh-tk-fn' },
  { text: ' ' },
  { text: '[]', cls: 'lh-tk-punc' },
  { text: ' [', cls: 'lh-tk-punc' },
  { text: 'Database.Persist', cls: 'lh-tk-mod' },
  { text: '.', cls: 'lh-tk-op' },
  { text: 'Asc', cls: 'lh-tk-ctor' },
  { text: ' ' },
  { text: 'AccountRecordId', cls: 'lh-tk-ctor' },
  { text: ']', cls: 'lh-tk-punc' },
]

const OUTPUT_LINES: CodeToken[][] = [
  [
    { text: 'Just', cls: 'lh-tk-ctor' },
    { text: ' (', cls: 'lh-tk-punc' },
    { text: 'Entity', cls: 'lh-tk-ctor' },
  ],
  [
    { text: '  { ', cls: 'lh-tk-punc' },
    { text: 'entityKey', cls: 'lh-tk-field' },
    { text: ' = ', cls: 'lh-tk-op' },
    { text: 'AccountRecordKey', cls: 'lh-tk-ctor' },
  ],
  [
    { text: '      { ', cls: 'lh-tk-punc' },
    { text: 'unAccountRecordKey', cls: 'lh-tk-field' },
    { text: ' = ', cls: 'lh-tk-op' },
    { text: 'SqlBackendKey', cls: 'lh-tk-ctor' },
    { text: ' { ', cls: 'lh-tk-punc' },
    { text: 'unSqlBackendKey', cls: 'lh-tk-field' },
    { text: ' = ', cls: 'lh-tk-op' },
    { text: '1', cls: 'lh-tk-num' },
    { text: ' } }', cls: 'lh-tk-punc' },
  ],
  [
    { text: '  , ', cls: 'lh-tk-punc' },
    { text: 'entityVal', cls: 'lh-tk-field' },
    { text: ' = ', cls: 'lh-tk-op' },
    { text: 'AccountRecord', cls: 'lh-tk-ctor' },
  ],
  [
    { text: '      { ', cls: 'lh-tk-punc' },
    { text: 'accountRecordEmail', cls: 'lh-tk-field' },
    { text: ' = ', cls: 'lh-tk-op' },
    { text: '"editor@example.test"', cls: 'lh-tk-str' },
  ],
  [
    { text: '      , ', cls: 'lh-tk-punc' },
    { text: 'accountRecordDisplayName', cls: 'lh-tk-field' },
    { text: ' = ', cls: 'lh-tk-op' },
    { text: '"Ada Editor"', cls: 'lh-tk-str' },
  ],
  [
    { text: '      , ', cls: 'lh-tk-punc' },
    { text: 'accountRecordRoleTag', cls: 'lh-tk-field' },
    { text: ' = ', cls: 'lh-tk-op' },
    { text: '"editor"', cls: 'lh-tk-str' },
  ],
  [
    { text: '      , ', cls: 'lh-tk-punc' },
    { text: 'accountRecordPasswordHash', cls: 'lh-tk-field' },
    { text: ' = ', cls: 'lh-tk-op' },
    { text: '<REDACTED:PasswordHash>', cls: 'lh-tk-redacted' },
  ],
  [
    { text: '      , ', cls: 'lh-tk-punc' },
    { text: 'accountRecordEmailVerifiedAt', cls: 'lh-tk-field' },
    { text: ' = ', cls: 'lh-tk-op' },
    { text: 'Just', cls: 'lh-tk-ctor' },
    { text: ' ' },
    { text: '2026-04-12 09:00:00 UTC', cls: 'lh-tk-num' },
  ],
  [
    { text: '      , ', cls: 'lh-tk-punc' },
    { text: 'accountRecordUpdatedAt', cls: 'lh-tk-field' },
    { text: ' = ', cls: 'lh-tk-op' },
    { text: '2026-04-12 09:00:00 UTC', cls: 'lh-tk-num' },
  ],
  [
    { text: '      , ', cls: 'lh-tk-punc' },
    { text: 'accountRecordCreatedAt', cls: 'lh-tk-field' },
    { text: ' = ', cls: 'lh-tk-op' },
    { text: '2026-04-12 09:00:00 UTC', cls: 'lh-tk-num' },
  ],
  [{ text: '      }', cls: 'lh-tk-punc' }],
  [{ text: '  })', cls: 'lh-tk-punc' }],
]

const STEP1_TEXT = STEP1_TOKENS.map((t) => t.text).join('')
const STEP2_TEXT = STEP2_TOKENS.map((t) => t.text).join('')
const GHCI_BANNER = `GHCi, version ${pins.ghc}: https://www.haskell.org/ghc/  :? for help`
const MODULES_LOADED = 'Ok, 33 modules loaded.'

const ACCESSIBLE_TRANSCRIPT = [
  `$ ${STEP1_TEXT}`,
  GHCI_BANNER,
  MODULES_LOADED,
  `ghci> ${STEP2_TEXT}`,
  ...OUTPUT_LINES.map((line) => line.map((t) => t.text).join('')),
  'ghci>',
].join('\n')

function sliceTokens(tokens: CodeToken[], charLimit: number): CodeToken[] {
  if (charLimit <= 0) return []
  const out: CodeToken[] = []
  let remaining = charLimit
  for (const token of tokens) {
    if (remaining <= 0) break
    if (token.text.length <= remaining) {
      out.push(token)
      remaining -= token.text.length
    } else {
      out.push({ text: token.text.slice(0, remaining), cls: token.cls })
      remaining = 0
    }
  }
  return out
}

function organicKeystrokeDelay(text: string, index: number, baseMs: number): number {
  const ch = text[index] ?? ''
  const prev = index > 0 ? (text[index - 1] ?? '') : ''
  // Deterministic subtle human cadence variation (-8ms..+10ms)
  const jitter = ((index * 17 + ch.charCodeAt(0) * 7) % 19) - 8
  let delay = baseMs + jitter
  if (prev === ' ' || prev === '$') delay += 22
  else if (ch === '.' || ch === '[' || ch === ']') delay += 12
  else if (/[a-z]/.test(ch) && /[a-z]/.test(prev)) delay -= 5
  return Math.max(32, delay)
}

const rootEl = ref<HTMLElement | null>(null)
const hydrated = ref(false)
const reducedMotion = ref(false)
const status = ref<'waiting' | 'playing' | 'paused' | 'done'>('waiting')

const step1Chars = ref(0)
const step1Submitted = ref(false)
const bootStage = ref<0 | 1 | 2>(0)
const step2Chars = ref(0)
const step2Submitted = ref(false)
const outputLinesShown = ref(0)
const showFinalPrompt = ref(false)

const visibleStep1Tokens = computed(() => sliceTokens(STEP1_TOKENS, step1Chars.value))
const visibleStep2Tokens = computed(() => sliceTokens(STEP2_TOKENS, step2Chars.value))
const visibleOutputLines = computed(() => OUTPUT_LINES.slice(0, outputLinesShown.value))

const activeStep = computed<1 | 2 | 3>(() => {
  if (outputLinesShown.value > 0 || showFinalPrompt.value) return 3
  if (bootStage.value === 2) return 2
  return 1
})

const showStep1Cursor = computed(() => !step1Submitted.value && !reducedMotion.value)
const showStep2Cursor = computed(
  () => bootStage.value === 2 && !step2Submitted.value && !reducedMotion.value,
)
const showFinalCursor = computed(() => showFinalPrompt.value && !reducedMotion.value)

let timerId: ReturnType<typeof setTimeout> | null = null
let observer: IntersectionObserver | null = null
let mediaQuery: MediaQueryList | null = null
let timelineIndex = 0
let inViewport = false
let pageVisible = true
let userPaused = false

function buildTimeline(): TimelineStep[] {
  const steps: TimelineStep[] = []

  // Step 1: initial landing hold so the visitor's eye settles before motion begins.
  for (let i = 1; i <= STEP1_TEXT.length; i += 1) {
    const delayMs = i === 1 ? 520 : organicKeystrokeDelay(STEP1_TEXT, i - 1, 54)
    steps.push({
      delayMs,
      apply: () => {
        step1Chars.value = i
      },
    })
  }

  // Enter beat + realistic GHCi boot banner and module load.
  steps.push({
    delayMs: 250,
    apply: () => {
      step1Submitted.value = true
    },
  })
  steps.push({
    delayMs: 210,
    apply: () => {
      bootStage.value = 1
    },
  })
  steps.push({
    delayMs: 150,
    apply: () => {
      bootStage.value = 2
    },
  })

  // Step 2: comprehension pause inside GHCi, then type the User::first() equivalent.
  for (let i = 1; i <= STEP2_TEXT.length; i += 1) {
    const delayMs = i === 1 ? 660 : organicKeystrokeDelay(STEP2_TEXT, i - 1, 46)
    steps.push({
      delayMs,
      apply: () => {
        step2Chars.value = i
      },
    })
  }

  // Enter beat + brief query execution beat.
  steps.push({
    delayMs: 230,
    apply: () => {
      step2Submitted.value = true
    },
  })

  // Step 3: crisp structured output reveal, line by line.
  for (let line = 1; line <= OUTPUT_LINES.length; line += 1) {
    steps.push({
      delayMs: line === 1 ? 220 : 42,
      apply: () => {
        outputLinesShown.value = line
      },
    })
  }

  // Return to a calm idle GHCi prompt.
  steps.push({
    delayMs: 140,
    apply: () => {
      showFinalPrompt.value = true
      status.value = 'done'
    },
  })

  return steps
}

const timeline = buildTimeline()

function clearPendingTimer() {
  if (timerId !== null) {
    clearTimeout(timerId)
    timerId = null
  }
}

function resetTranscript() {
  step1Chars.value = 0
  step1Submitted.value = false
  bootStage.value = 0
  step2Chars.value = 0
  step2Submitted.value = false
  outputLinesShown.value = 0
  showFinalPrompt.value = false
  timelineIndex = 0
}

function showFullTranscript() {
  clearPendingTimer()
  step1Chars.value = STEP1_TEXT.length
  step1Submitted.value = true
  bootStage.value = 2
  step2Chars.value = STEP2_TEXT.length
  step2Submitted.value = true
  outputLinesShown.value = OUTPUT_LINES.length
  showFinalPrompt.value = true
  timelineIndex = timeline.length
  status.value = 'done'
}

function scheduleNext() {
  clearPendingTimer()
  if (reducedMotion.value || userPaused || !inViewport || !pageVisible) return
  if (timelineIndex >= timeline.length) {
    status.value = 'done'
    return
  }
  status.value = 'playing'
  const current = timeline[timelineIndex]
  timerId = setTimeout(() => {
    timerId = null
    if (reducedMotion.value || userPaused || !inViewport || !pageVisible) return
    current.apply()
    timelineIndex += 1
    if (timelineIndex < timeline.length) {
      scheduleNext()
    } else {
      status.value = 'done'
    }
  }, current.delayMs)
}

function handleTogglePause() {
  if (reducedMotion.value || status.value === 'done') return
  if (userPaused) {
    userPaused = false
    scheduleNext()
  } else {
    userPaused = true
    clearPendingTimer()
    status.value = 'paused'
  }
}

function handleSkip() {
  userPaused = false
  showFullTranscript()
}

function handleReplay() {
  if (reducedMotion.value) return
  clearPendingTimer()
  userPaused = false
  resetTranscript()
  inViewport = true
  scheduleNext()
}

function onVisibilityChange() {
  pageVisible = typeof document !== 'undefined' ? !document.hidden : true
  if (!pageVisible) {
    clearPendingTimer()
  } else if (!userPaused && inViewport && status.value !== 'done' && !reducedMotion.value) {
    scheduleNext()
  }
}

function onReducedMotionChange(event: MediaQueryListEvent) {
  reducedMotion.value = event.matches
  if (event.matches) {
    showFullTranscript()
  } else {
    userPaused = false
    resetTranscript()
    if (inViewport && pageVisible) {
      scheduleNext()
    } else {
      status.value = 'waiting'
    }
  }
}

onMounted(() => {
  hydrated.value = true
  pageVisible = !document.hidden

  mediaQuery = window.matchMedia('(prefers-reduced-motion: reduce)')
  reducedMotion.value = mediaQuery.matches
  mediaQuery.addEventListener('change', onReducedMotionChange)
  document.addEventListener('visibilitychange', onVisibilityChange)

  if (reducedMotion.value) {
    showFullTranscript()
    return
  }

  if (typeof IntersectionObserver !== 'undefined' && rootEl.value) {
    observer = new IntersectionObserver(
      (entries) => {
        const entry = entries[0]
        if (!entry) return
        inViewport = entry.isIntersecting
        if (inViewport) {
          if (!userPaused && status.value !== 'done') {
            scheduleNext()
          }
        } else {
          clearPendingTimer()
        }
      },
      { threshold: 0.25 },
    )
    observer.observe(rootEl.value)
  } else {
    inViewport = true
    scheduleNext()
  }
})

onBeforeUnmount(() => {
  clearPendingTimer()
  if (observer) {
    observer.disconnect()
    observer = null
  }
  if (mediaQuery) {
    mediaQuery.removeEventListener('change', onReducedMotionChange)
    mediaQuery = null
  }
  if (typeof document !== 'undefined') {
    document.removeEventListener('visibilitychange', onVisibilityChange)
  }
})
</script>

<template>
  <section
    ref="rootEl"
    class="lh-tinker"
    :data-hydrated="hydrated ? 'true' : undefined"
    aria-label="Haskavel Tinker interactive REPL session"
  >
    <header class="lh-tinker-bar">
      <div class="lh-tinker-title-group">
        <span class="lh-tinker-dots" aria-hidden="true">
          <span />
          <span />
          <span />
        </span>
        <span class="lh-tinker-title">haskavel tinker</span>
        <span class="lh-tinker-target">lib:application</span>
      </div>

      <div v-if="!reducedMotion" class="lh-tinker-controls">
        <button
          v-if="status !== 'done'"
          type="button"
          class="lh-tinker-btn"
          :aria-label="status === 'paused' ? 'Resume terminal animation' : 'Pause terminal animation'"
          @click="handleTogglePause"
        >
          {{ status === 'paused' ? 'Resume' : 'Pause' }}
        </button>
        <button
          v-if="status !== 'done'"
          type="button"
          class="lh-tinker-btn"
          aria-label="Skip to completed terminal output"
          @click="handleSkip"
        >
          Skip
        </button>
        <button
          v-else
          type="button"
          class="lh-tinker-btn lh-tinker-btn-replay"
          aria-label="Replay tinker terminal animation"
          @click="handleReplay"
        >
          Replay
        </button>
      </div>
    </header>

    <div class="lh-tinker-viewport">
      <div class="lh-tinker-stage">
        <!-- Invisible full-transcript sizer reserves exact height at every viewport and font size for zero CLS -->
        <div class="lh-tinker-body lh-tinker-sizer" aria-hidden="true">
          <div class="lh-tinker-cmd-row">
            <span class="lh-tk-shell">$</span>
            <span class="lh-tinker-cmd-text">
              <span v-for="(tok, idx) in STEP1_TOKENS" :key="`s1-${idx}`" :class="tok.cls">{{ tok.text }}</span>
            </span>
          </div>
          <div class="lh-tinker-line lh-tk-meta">{{ GHCI_BANNER }}</div>
          <div class="lh-tinker-line lh-tk-ok">{{ MODULES_LOADED }}</div>
          <div class="lh-tinker-cmd-row lh-tinker-gap">
            <span class="lh-tk-ghci">ghci&gt;</span>
            <span class="lh-tinker-cmd-text">
              <span v-for="(tok, idx) in STEP2_TOKENS" :key="`s2-${idx}`" :class="tok.cls">{{ tok.text }}</span>
            </span>
          </div>
          <div class="lh-tinker-output">
            <div v-for="(line, lIdx) in OUTPUT_LINES" :key="`so-${lIdx}`" class="lh-tinker-out-line">
              <span v-for="(tok, tIdx) in line" :key="`so-${lIdx}-${tIdx}`" :class="tok.cls">{{ tok.text }}</span>
            </div>
          </div>
          <div class="lh-tinker-cmd-row lh-tinker-gap">
            <span class="lh-tk-ghci">ghci&gt;</span>
            <span class="lh-tinker-cmd-text"><span class="lh-tinker-cursor lh-tinker-cursor-static" /></span>
          </div>
        </div>

        <!-- Animated live transcript layered onto the exact same CSS grid area -->
        <div class="lh-tinker-body lh-tinker-live" aria-hidden="true">
          <div class="lh-tinker-cmd-row">
            <span class="lh-tk-shell">$</span>
            <span class="lh-tinker-cmd-text">
              <span v-for="(tok, idx) in visibleStep1Tokens" :key="`l1-${idx}`" :class="tok.cls">{{ tok.text }}</span>
              <span v-if="showStep1Cursor" class="lh-tinker-cursor" :class="{ 'lh-tinker-cursor-paused': status === 'paused' }" />
            </span>
          </div>

          <div v-if="bootStage >= 1" class="lh-tinker-line lh-tk-meta">{{ GHCI_BANNER }}</div>
          <div v-if="bootStage >= 2" class="lh-tinker-line lh-tk-ok">{{ MODULES_LOADED }}</div>

          <div v-if="bootStage >= 2" class="lh-tinker-cmd-row lh-tinker-gap">
            <span class="lh-tk-ghci">ghci&gt;</span>
            <span class="lh-tinker-cmd-text">
              <span v-for="(tok, idx) in visibleStep2Tokens" :key="`l2-${idx}`" :class="tok.cls">{{ tok.text }}</span>
              <span v-if="showStep2Cursor" class="lh-tinker-cursor" :class="{ 'lh-tinker-cursor-paused': status === 'paused' }" />
            </span>
          </div>

          <div v-if="outputLinesShown > 0" class="lh-tinker-output">
            <div v-for="(line, lIdx) in visibleOutputLines" :key="`lo-${lIdx}`" class="lh-tinker-out-line">
              <span v-for="(tok, tIdx) in line" :key="`lo-${lIdx}-${tIdx}`" :class="tok.cls">{{ tok.text }}</span>
            </div>
          </div>

          <div v-if="showFinalPrompt" class="lh-tinker-cmd-row lh-tinker-gap">
            <span class="lh-tk-ghci">ghci&gt;</span>
            <span class="lh-tinker-cmd-text">
              <span v-if="showFinalCursor" class="lh-tinker-cursor lh-tinker-cursor-idle" />
            </span>
          </div>
        </div>
      </div>

      <!-- Complete static semantic transcript for screen readers -->
      <pre class="lh-sr-only"><code>{{ ACCESSIBLE_TRANSCRIPT }}</code></pre>
    </div>

    <footer class="lh-tinker-footer">
      <ol class="lh-tinker-steps" aria-label="Session steps">
        <li :class="{ 'is-active': activeStep === 1, 'is-done': activeStep > 1 }">
          <span class="lh-tinker-step-dot" aria-hidden="true" />
          <span>Open tinker</span>
        </li>
        <li :class="{ 'is-active': activeStep === 2, 'is-done': activeStep > 2 }">
          <span class="lh-tinker-step-dot" aria-hidden="true" />
          <span>Query first account</span>
        </li>
        <li :class="{ 'is-active': activeStep === 3 && status !== 'done', 'is-done': status === 'done' }">
          <span class="lh-tinker-step-dot" aria-hidden="true" />
          <span>Redacted record</span>
        </li>
      </ol>
      <span class="lh-tinker-hint"><code>TxM</code> · Laravel <code>User::first()</code> equivalent</span>
    </footer>
  </section>
</template>
