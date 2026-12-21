// Dependency-free actionOutcome.ts tests — same transpile + data-URL
// import pattern as publicLink.test.mjs (this host's Node 22 lacks
// native TS stripping). Run:
//   npm run test:action-outcome
import assert from 'node:assert/strict'
import fs from 'node:fs'
import path from 'node:path'
import url from 'node:url'
import ts from 'typescript'

const here = path.dirname(url.fileURLToPath(import.meta.url))
const src = fs.readFileSync(
  path.join(here, 'actionOutcome.ts'), 'utf8')
const out = ts.transpileModule(src, {
  compilerOptions: {
    module: ts.ModuleKind.ESNext,
    target: ts.ScriptTarget.ES2020
  }
}).outputText
const mod = await import(
  'data:text/javascript;base64,'
  + Buffer.from(out).toString('base64'))
const { actionOutcome } = mod

let passed = 0
function ok(name, fn) {
  fn()
  passed++
  console.log(`ok - ${name}`)
}

// The envelope shapes the backend sends (lisp/rest.lisp render-output
// over be-action's result).
const completeKeepOpen = {
  status: 'success',
  result: { status: 'complete', 'keep-open': true }
}
const failedKeepOpen = {
  status: 'success',
  result: { status: 'failed', message: 'model text is empty',
            'keep-open': true }
}

// ---- keep-open ----

ok('sync complete with keep-open keeps the form open', () => {
  assert.deepEqual(actionOutcome(true, completeKeepOpen),
    { kind: 'keep-open', nextStatus: 'complete' })
})

ok('sync failed with keep-open keeps the form open, failed spelling',
  () => {
    assert.deepEqual(actionOutcome(true, failedKeepOpen),
      { kind: 'keep-open', nextStatus: 'failed: model text is empty' })
  })

ok('keep-open failed without a message still says failed: ', () => {
  assert.deepEqual(
    actionOutcome(true, { result: { status: 'failed', 'keep-open': true } }),
    { kind: 'keep-open', nextStatus: 'failed: ' })
})

ok('keep-open failed with a null message still says failed: ', () => {
  assert.deepEqual(
    actionOutcome(true,
      { result: { status: 'failed', message: null, 'keep-open': true } }),
    { kind: 'keep-open', nextStatus: 'failed: ' })
})

ok('keep-open failed with the plist-to-json nil shape ([])', () => {
  // A nil :message serializes as [] — truthy in JS, but stringifies
  // to the empty string.
  assert.deepEqual(
    actionOutcome(true,
      { result: { status: 'failed', message: [], 'keep-open': true } }),
    { kind: 'keep-open', nextStatus: 'failed: ' })
})

ok('keep-open with any other status passes the status through', () => {
  assert.deepEqual(
    actionOutcome(true,
      { result: { status: 'accepted', 'keep-open': true } }),
    { kind: 'keep-open', nextStatus: 'accepted' })
  // A missing status is the empty string, never "undefined"
  assert.deepEqual(
    actionOutcome(true, { result: { 'keep-open': true } }),
    { kind: 'keep-open', nextStatus: '' })
})

ok('keep-open keeps the whole result, message included, untouched',
  () => {
    // The helper decides; it never mutates the body the alert reads.
    const body = { status: 'success',
      result: { status: 'failed', message: 'x', 'keep-open': true } }
    actionOutcome(true, body)
    assert.deepEqual(body,
      { status: 'success',
        result: { status: 'failed', message: 'x', 'keep-open': true } })
  })

// ---- close (the pre-existing sync-complete path) ----

ok('sync complete without keep-open closes', () => {
  assert.deepEqual(actionOutcome(true, { result: { status: 'complete' } }),
    { kind: 'close' })
})

ok('sync complete with keep-open false closes', () => {
  assert.deepEqual(
    actionOutcome(true, { result: { status: 'complete', 'keep-open': false } }),
    { kind: 'close' })
})

ok('sync complete with keep-open [] (a nil value) closes', () => {
  assert.deepEqual(
    actionOutcome(true, { result: { status: 'complete', 'keep-open': [] } }),
    { kind: 'close' })
})

ok('sync complete with keep-open "true" (a string) closes', () => {
  // Only the JSON boolean is the flag.
  assert.deepEqual(
    actionOutcome(true,
      { result: { status: 'complete', 'keep-open': 'true' } }),
    { kind: 'close' })
})

ok('sync complete with keep-open 1 closes', () => {
  assert.deepEqual(
    actionOutcome(true, { result: { status: 'complete', 'keep-open': 1 } }),
    { kind: 'close' })
})

// ---- reopen ----

ok('sync failed without keep-open re-opens', () => {
  assert.deepEqual(
    actionOutcome(true, { result: { status: 'failed', message: 'boom' } }),
    { kind: 'reopen' })
})

ok('async accepted re-opens', () => {
  assert.deepEqual(
    actionOutcome(true, { result: { status: 'accepted', async: true } }),
    { kind: 'reopen' })
})

ok('async true strips keep-open: the pre-existing rule decides', () => {
  // accepted + async re-opens, as before
  assert.deepEqual(
    actionOutcome(true,
      { result: { status: 'accepted', async: true, 'keep-open': true } }),
    { kind: 'reopen' })
  // A complete-shaped async body is not a shape the backend sends
  // (an async hook answers "accepted"); it takes the pre-existing
  // complete rule (close), never keep-open
  assert.deepEqual(
    actionOutcome(true,
      { result: { status: 'complete', async: true, 'keep-open': true } }),
    { kind: 'close' })
})

ok('an HTTP error re-opens, whatever the body carries', () => {
  assert.deepEqual(
    actionOutcome(false, { status: 'fail', status: 400, error: 'nope' }),
    { kind: 'reopen' })
  assert.deepEqual(actionOutcome(false, completeKeepOpen),
    { kind: 'reopen' })
  assert.deepEqual(actionOutcome(false, failedKeepOpen),
    { kind: 'reopen' })
  assert.deepEqual(actionOutcome(false, null), { kind: 'reopen' })
})

ok('a null body re-opens', () => {
  assert.deepEqual(actionOutcome(true, null), { kind: 'reopen' })
})

ok('a body with no result re-opens', () => {
  assert.deepEqual(actionOutcome(true, {}), { kind: 'reopen' })
  assert.deepEqual(actionOutcome(true, { result: null }), { kind: 'reopen' })
  assert.deepEqual(actionOutcome(true, { result: [] }), { kind: 'reopen' })
})

ok('an unknown status re-opens', () => {
  assert.deepEqual(
    actionOutcome(true, { result: { status: 'accepted' } }),
    { kind: 'reopen' })
})

// ---- the three-way contract ----

ok('every outcome is one of the three kinds', () => {
  const bodies = [completeKeepOpen, failedKeepOpen, null, {},
    { result: { status: 'complete' } },
    { result: { status: 'failed' } },
    { result: { async: true } }]
  for (const okFlag of [true, false]) {
    for (const body of bodies) {
      const outcome = actionOutcome(okFlag, body)
      assert.ok(['keep-open', 'close', 'reopen'].includes(outcome.kind))
      if (outcome.kind === 'keep-open') {
        assert.equal(typeof outcome.nextStatus, 'string')
      }
    }
  }
})

console.log(`\n${passed} tests passed`)
