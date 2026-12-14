// Dependency-free dateTime.ts tests — same transpile + data-URL
// import pattern as columns.test.mjs (this host's Node 22 lacks
// native TS stripping). Run: npm run test:date-time
import assert from 'node:assert/strict'
import fs from 'node:fs'
import path from 'node:path'
import url from 'node:url'
import ts from 'typescript'

const here = path.dirname(url.fileURLToPath(import.meta.url))
const src = fs.readFileSync(
  path.join(here, 'dateTime.ts'), 'utf8')
const out = ts.transpileModule(src, {
  compilerOptions: {
    module: ts.ModuleKind.ESNext,
    target: ts.ScriptTarget.ES2020
  }
}).outputText
const mod = await import(
  'data:text/javascript;base64,'
  + Buffer.from(out).toString('base64'))
const { toWireDateTime, toPickerValue, dismissCommit } = mod

let passed = 0
function ok(name, fn) {
  fn()
  passed++
  console.log(`ok - ${name}`)
}

const wireShape = /^\d{4}-\d{2}-\d{2}T\d{2}:\d{2}:\d{2}$/

// ---- toWireDateTime ----
ok('toWireDateTime: pads minute-only value with :00', () => {
  assert.equal(
    toWireDateTime('2026-08-29T15:53'),
    '2026-08-29T15:53:00')
})
ok('toWireDateTime: passes non-zero seconds through unchanged', () => {
  assert.equal(
    toWireDateTime('2026-08-29T15:53:12'),
    '2026-08-29T15:53:12')
})
ok('toWireDateTime: passes explicit :00 seconds through unchanged', () => {
  assert.equal(
    toWireDateTime('2026-08-29T15:53:00'),
    '2026-08-29T15:53:00')
})
ok('toWireDateTime: leaves empty string blank', () => {
  assert.equal(toWireDateTime(''), '')
})
ok('toWireDateTime: pads year-1 minute-only value', () => {
  assert.equal(
    toWireDateTime('0001-01-01T00:00'),
    '0001-01-01T00:00:00')
})
ok('toWireDateTime: every non-empty picker input matches backend wire shape', () => {
  const inputs = [
    '2026-08-29T15:53',
    '2026-08-29T15:53:00',
    '2026-08-29T15:53:12',
    '2026-01-01T00:00',
    '2026-12-31T23:59:59',
    '0001-01-01T00:00'
  ]
  for (const input of inputs) {
    const wire = toWireDateTime(input)
    assert.match(wire, wireShape, `expected wire shape for ${input}, got ${wire}`)
  }
})

// ---- toPickerValue ----
ok('toPickerValue: drops trailing :00 seconds', () => {
  assert.equal(
    toPickerValue('2026-08-29T15:53:00'),
    '2026-08-29T15:53')
})
ok('toPickerValue: keeps non-zero seconds', () => {
  assert.equal(
    toPickerValue('2026-08-29T15:53:12'),
    '2026-08-29T15:53:12')
})
ok('toPickerValue: returns empty string for non-string or blank values', () => {
  assert.equal(toPickerValue(null), '')
  assert.equal(toPickerValue([]), '')
  assert.equal(toPickerValue(undefined), '')
  assert.equal(toPickerValue(''), '')
})

// ---- round trip ----
ok('round trip: zero-seconds wire value round-trips identically', () => {
  const w = '2026-08-29T15:53:00'
  assert.equal(toWireDateTime(toPickerValue(w)), w)
})
ok('round trip: non-zero-seconds wire value round-trips identically', () => {
  const w = '2026-08-29T15:53:37'
  assert.equal(toWireDateTime(toPickerValue(w)), w)
})

// ---- dismissCommit ----
// A dismiss (outside click, the trigger again) keeps a finished
// pick, padded to the wire shape ...
ok('dismissCommit: a finished pick commits, padded to the wire shape', () => {
  assert.equal(
    dismissCommit('2026-08-29T15:53', '2026-08-28T10:00:00'),
    '2026-08-29T15:53:00')
})
ok('dismissCommit: a finished pick with seconds commits unchanged', () => {
  assert.equal(
    dismissCommit('2026-08-29T15:53:37', ''),
    '2026-08-29T15:53:37')
})
// ... and over a non-string standing value (null is the wire's
// empty; a bare nil arrives as []).
ok('dismissCommit: a finished pick over null / [] / undefined commits', () => {
  for (const empty of [null, [], undefined]) {
    assert.equal(
      dismissCommit('2026-08-29T15:53', empty),
      '2026-08-29T15:53:00',
      `expected a commit over ${JSON.stringify(empty)}`)
  }
})
// An untouched draft is no change: the Edit diff must not send it.
ok('dismissCommit: an untouched draft is no change (null)', () => {
  assert.equal(
    dismissCommit('2026-08-29T15:53', '2026-08-29T15:53:00'), null)
  assert.equal(
    dismissCommit('2026-08-29T15:53:37', '2026-08-29T15:53:37'), null)
})
// An empty draft is OK's alone: the control reports a cleared
// field and a half-typed one the same way, so a dismiss never
// clears — whatever stood.
ok('dismissCommit: an empty draft never clears the standing value', () => {
  assert.equal(dismissCommit('', '2026-08-29T15:53:00'), null)
  assert.equal(dismissCommit('', ''), null)
  assert.equal(dismissCommit('', null), null)
})
ok('dismissCommit: every commit matches the backend wire shape', () => {
  const inputs = [
    '2026-08-29T15:53',
    '2026-08-29T15:53:00',
    '2026-12-31T23:59:59',
    '0001-01-01T00:00'
  ]
  for (const input of inputs) {
    const wire = dismissCommit(input, '')
    assert.notEqual(wire, null, `expected a commit for ${input}`)
    assert.match(wire, wireShape,
      `expected wire shape for ${input}, got ${wire}`)
  }
})

console.log(`\n${passed} tests passed`)
