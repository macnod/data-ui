// Dependency-free submitOutcome.ts tests — same transpile + data-URL
// import pattern as actionOutcome.test.mjs (this host's Node 22 lacks
// native TS stripping). Run:
//   npm run test:submit-outcome
import assert from 'node:assert/strict'
import fs from 'node:fs'
import path from 'node:path'
import url from 'node:url'
import ts from 'typescript'

const here = path.dirname(url.fileURLToPath(import.meta.url))
const src = fs.readFileSync(
  path.join(here, 'submitOutcome.ts'), 'utf8')
const out = ts.transpileModule(src, {
  compilerOptions: {
    module: ts.ModuleKind.ESNext,
    target: ts.ScriptTarget.ES2020
  }
}).outputText
const mod = await import(
  'data:text/javascript;base64,'
  + Buffer.from(out).toString('base64'))
const { submitOutcome } = mod

let passed = 0
function ok(name, fn) {
  fn()
  passed++
  console.log(`ok - ${name}`)
}

// ---- reopen-view ----

ok('an update on a type with a view form reopens the view form', () => {
  assert.equal(submitOutcome(
    { settings: false, updated: true, hasViewForm: true }),
    'reopen-view')
})

// ---- close ----

ok("Add's Submit closes to the list, with a view form declared and without",
  () => {
    assert.equal(submitOutcome(
      { settings: false, updated: false, hasViewForm: true }), 'close')
    assert.equal(submitOutcome(
      { settings: false, updated: false, hasViewForm: false }), 'close')
  })

ok('the file path on an edit form closes: it inserts, updates nothing',
  () => {
    // The two-phase upload posts /api/insert on either form, so
    // submitForm passes updated: false even with the edit form on
    // screen — the record on it is one the request never touched.
    assert.equal(submitOutcome(
      { settings: false, updated: false, hasViewForm: true }), 'close')
  })

ok('an update on a type with no view form closes to the list', () => {
  // The timestamp-override-test shape: an :update-form declared and
  // no :view-form — no view surface to land on.
  assert.equal(submitOutcome(
    { settings: false, updated: true, hasViewForm: false }), 'close')
})

// ---- landing ----

ok('settings lands after an update', () => {
  assert.equal(submitOutcome(
    { settings: true, updated: true, hasViewForm: true }), 'landing')
})

ok('settings lands after an insert too, and with no view form', () => {
  assert.equal(submitOutcome(
    { settings: true, updated: false, hasViewForm: true }), 'landing')
  assert.equal(submitOutcome(
    { settings: true, updated: true, hasViewForm: false }), 'landing')
  assert.equal(submitOutcome(
    { settings: true, updated: false, hasViewForm: false }), 'landing')
})

// ---- the three-way contract ----

ok('the whole table: eight inputs, the expected name of each', () => {
  // Every combination of the three facts, the expected name spelled
  // out for each, and every answer one of the three names.
  const table = [
    // settings, updated, hasViewForm → expected
    [false, false, false, 'close'],
    [false, false, true, 'close'],
    [false, true, false, 'close'],
    [false, true, true, 'reopen-view'],
    [true, false, false, 'landing'],
    [true, false, true, 'landing'],
    [true, true, false, 'landing'],
    [true, true, true, 'landing']
  ]
  assert.equal(table.length, 8)
  for (const [settings, updated, hasViewForm, expected] of table) {
    const outcome = submitOutcome({ settings, updated, hasViewForm })
    assert.equal(outcome, expected,
      `settings=${settings} updated=${updated} hasViewForm=${hasViewForm}`)
    assert.ok(['landing', 'reopen-view', 'close'].includes(outcome))
  }
})

console.log(`\n${passed} tests passed`)
