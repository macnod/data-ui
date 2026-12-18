// Dependency-free columns.ts tests — same transpile + data-URL
// import pattern as chipNav.test.mjs (this host's Node 22 lacks
// native TS stripping). Run: npm run test:columns
import assert from 'node:assert/strict'
import fs from 'node:fs'
import path from 'node:path'
import url from 'node:url'
import ts from 'typescript'

const here = path.dirname(url.fileURLToPath(import.meta.url))
const src = fs.readFileSync(
  path.join(here, 'columns.ts'), 'utf8')
const out = ts.transpileModule(src, {
  compilerOptions: {
    module: ts.ModuleKind.ESNext,
    target: ts.ScriptTarget.ES2020
  }
}).outputText
const mod = await import(
  'data:text/javascript;base64,'
  + Buffer.from(out).toString('base64'))
const { columnsStorageKey, deleteColumnStorageKey,
        parseHiddenColumns, visibleListFields,
        defaultHiddenColumns, effectiveHiddenColumns,
        supportsColumnVisibility } = mod

let passed = 0
function ok(name, fn) {
  fn()
  passed++
  console.log(`ok - ${name}`)
}

// ---- key builders ----
ok('key: hidden-columns key shape', () => {
  assert.equal(
    columnsStorageKey('scenebook', 'scenes'),
    'data-ui-hidden-columns:scenebook:scenes')
})
ok('key: delete-column key shape', () => {
  assert.equal(
    deleteColumnStorageKey('todos', 'todo'),
    'data-ui-delete-column:todos:todo')
})
ok('key: hidden and delete keys differ for one type', () => {
  assert.notEqual(
    columnsStorageKey('m', 't'),
    deleteColumnStorageKey('m', 't'))
})

// ---- parseHiddenColumns ----
ok('parse: absent (null) → []', () => {
  assert.deepEqual(parseHiddenColumns(null), [])
})
ok('parse: empty string → []', () => {
  assert.deepEqual(parseHiddenColumns(''), [])
})
ok('parse: malformed JSON → []', () => {
  assert.deepEqual(parseHiddenColumns('["created",'), [])
})
ok('parse: non-array value → []', () => {
  assert.deepEqual(parseHiddenColumns('{"created":1}'), [])
})
ok('parse: non-string members filtered out', () => {
  assert.deepEqual(
    parseHiddenColumns('["created", 42, null, true, "name"]'),
    ['created', 'name'])
})
ok('parse: happy path', () => {
  assert.deepEqual(
    parseHiddenColumns('["created","updated"]'),
    ['created', 'updated'])
})
ok('parse: duplicates pass through', () => {
  // The render's Set makes them harmless; the parse does not
  // de-duplicate (a write computed from the parsed array would
  // otherwise silently drop what storage claimed to hold).
  assert.deepEqual(
    parseHiddenColumns('["a","a","b"]'),
    ['a', 'a', 'b'])
})

// ---- visibleListFields ----
ok('visible: no hidden → all, order kept', () => {
  assert.deepEqual(
    visibleListFields(['name', 'created', 'updated'], []),
    ['name', 'created', 'updated'])
})
ok('visible: subset hidden', () => {
  assert.deepEqual(
    visibleListFields(['name', 'created', 'updated'],
      ['created', 'updated']),
    ['name'])
})
ok('visible: unknown stored names ignored (schema drift)', () => {
  assert.deepEqual(
    visibleListFields(['name', 'created'], ['gone', 'name']),
    ['created'])
})
ok('visible: all hidden → []', () => {
  assert.deepEqual(
    visibleListFields(['name', 'created'], ['name', 'created']),
    [])
})
ok('visible: duplicates in hidden are harmless', () => {
  assert.deepEqual(
    visibleListFields(['a', 'b'], ['a', 'a']),
    ['b'])
})

// ---- supportsColumnVisibility ----
const formsResponse = {
  'list-form': { name: {} },
  'add-form': { name: {} },
  'update-form': { name: {} },
  'view-form': { name: {} },
  records: []
}
ok('support: ordinary response with forms → true', () => {
  assert.equal(supportsColumnVisibility(formsResponse), true)
})
ok('support: view-form alone → true', () => {
  assert.equal(supportsColumnVisibility(
    { 'list-form': {}, 'view-form': {}, records: [] }), true)
})
ok('support: list-form-only → false (rollup AND form-less ordinary)', () => {
  // The rollup shape and an ordinary type declaring no forms
  // are wire-identical — both are excluded, the accepted v1
  // scope (the escape is declaring a :view-form). No response
  // key distinguishes them; the test documents the collision
  // rather than pretending to tell them apart.
  assert.equal(supportsColumnVisibility(
    { 'list-form': {}, records: [] }), false)
})
ok('support: undefined → false', () => {
  assert.equal(supportsColumnVisibility(undefined), false)
})
ok('support: empty object → false', () => {
  assert.equal(supportsColumnVisibility({}), false)
})
ok('support: forms-bearing page shape → true (unreachable on the list path)', () => {
  // A page response carries view-form but has no list-form,
  // so the dead-shell return renders it before the list path
  // ever consults this predicate — documented, not guarded.
  assert.equal(supportsColumnVisibility(
    { 'view-form': {}, records: [] }), true)
})

// ---- defaultHiddenColumns / effectiveHiddenColumns ----
// One list form carrying every shape the default read must
// tell apart: a flagged field (two, so form order is a real
// claim), an explicit false, an absent key, the [] an
// unregistered nil would arrive as, and the form-level
// 'hide-list' key (never a field).
const flaggedForm = {
  'hide-list': true,
  'updated-at': { label: 'Updated', 'hidden-by-default': true },
  title: { label: 'Title' },
  body: { label: 'Body', 'hidden-by-default': false },
  status: { label: 'Status' },
  'created-at': { label: 'Created', 'hidden-by-default': true },
  extra: { label: 'Extra', 'hidden-by-default': [] }
}

ok('default: no list-form → []', () => {
  assert.deepEqual(defaultHiddenColumns(undefined), [])
})
ok('default: the flagged fields, in form order', () => {
  // 'updated-at' precedes 'created-at' in the form on
  // purpose: the default follows the form, never a canonical
  // order of its own.
  assert.deepEqual(defaultHiddenColumns(flaggedForm),
    ['updated-at', 'created-at'])
})
ok("default: 'hide-list' is never a field", () => {
  const form = { 'hide-list': true,
    title: { 'hidden-by-default': true } }
  assert.deepEqual(defaultHiddenColumns(form), ['title'])
})
ok('default: false, an absent key and [] are not flags', () => {
  const form = {
    a: { 'hidden-by-default': false },
    b: {},
    c: { 'hidden-by-default': [] }
  }
  assert.deepEqual(defaultHiddenColumns(form), [])
})

ok('effective: null (no entry) → the model default', () => {
  assert.deepEqual(effectiveHiddenColumns(null, flaggedForm),
    ['updated-at', 'created-at'])
})
ok("effective: '' (no entry) → the model default", () => {
  assert.deepEqual(effectiveHiddenColumns('', flaggedForm),
    ['updated-at', 'created-at'])
})
ok('effective: a stored list is the complete answer', () => {
  // It omits both default-hidden names, and still wins: only a
  // browser with no entry gets the default.
  assert.deepEqual(effectiveHiddenColumns('["title"]', flaggedForm),
    ['title'])
})
ok("effective: '[]' → [], never the default", () => {
  // The write paths store "[]" for nothing-hidden, so an emptied
  // entry must not fall back to the default it replaced.
  assert.deepEqual(effectiveHiddenColumns('[]', flaggedForm), [])
})
ok('effective: a corrupt entry keeps its all-visible reading', () => {
  assert.deepEqual(effectiveHiddenColumns('["created",', flaggedForm),
    [])
})
ok('effective: a non-array entry keeps its all-visible reading', () => {
  assert.deepEqual(effectiveHiddenColumns('{"created":1}', flaggedForm),
    [])
})
ok('effective: no entry and no list-form → []', () => {
  // The App.tsx gate: an undefined list-form is "no default
  // here" — the Columns control does not render (a rollup, or an
  // ordinary type declaring no forms, could not bring a column
  // back).
  assert.deepEqual(effectiveHiddenColumns(null, undefined), [])
})
ok('effective: a stored entry with no list-form → the stored set', () => {
  assert.deepEqual(
    effectiveHiddenColumns('["title","body"]', undefined),
    ['title', 'body'])
})

// ---- the chain App.tsx calls ----
ok('chain: no stored entry drops the flagged fields', () => {
  const keys = Object.keys(flaggedForm)
    .filter(k => k !== 'hide-list')
  assert.deepEqual(
    visibleListFields(keys, effectiveHiddenColumns(null, flaggedForm)),
    ['title', 'body', 'status', 'extra'])
})
ok("chain: a stored '[]' keeps every key", () => {
  const keys = Object.keys(flaggedForm)
    .filter(k => k !== 'hide-list')
  assert.deepEqual(
    visibleListFields(keys, effectiveHiddenColumns('[]', flaggedForm)),
    keys)
})

console.log(`\n${passed} tests passed`)
