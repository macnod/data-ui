// Dependency-free hideLabel.ts tests — same transpile + data-URL
// import pattern as formRoles.test.mjs (this host's Node 22 lacks
// native TS stripping). Run: npm run test:hide-label
//
// The complete value × form matrix of the :hide-label wire contract,
// mirroring label-hidden-on-form-p's own matrix in
// tests/scoped-hide-label-tests.lisp: true and 'everywhere' hide on
// every form, each scoped string hides on its own form alone, and
// every other wire value — absent, false, null, a legacy [], junk, a
// misspelling — reads as SHOWN.
import assert from 'node:assert/strict'
import fs from 'node:fs'
import path from 'node:path'
import url from 'node:url'
import ts from 'typescript'

const here = path.dirname(url.fileURLToPath(import.meta.url))
const src = fs.readFileSync(
  path.join(here, 'hideLabel.ts'), 'utf8')
const out = ts.transpileModule(src, {
  compilerOptions: {
    module: ts.ModuleKind.ESNext,
    target: ts.ScriptTarget.ES2020
  }
}).outputText
const mod = await import(
  'data:text/javascript;base64,'
  + Buffer.from(out).toString('base64'))
const { labelHidden } = mod

let passed = 0
function ok(name, fn) {
  fn()
  passed++
  console.log(`ok - ${name}`)
}

const FORMS = ['add-form', 'update-form', 'view-form']

// Every wire value that must read as shown, on every form.
const SHOWN_VALUES = [
  false, null, undefined, 0, 1, '', 'true',
  [], ['view'], ['add', 'update'],
  { hide: true }, { 0: 'view' },
  'View', 'VIEW', ' view', 'view ', 'add-form', 'update-form',
  'everywhere ', 'EVERYWHERE', 'alwayz', 'yes', 'all'
]

// ---- the legacy boolean ----

ok('true hides on every form (the legacy :hide-label t)', () => {
  for (const form of FORMS) {
    assert.equal(labelHidden({ 'hide-label': true }, form), true)
  }
})

ok('false shows on every form (an explicit :hide-label nil)', () => {
  for (const form of FORMS) {
    assert.equal(labelHidden({ 'hide-label': false }, form), false)
  }
})

// ---- the scopes: one form each ----

ok("'add' hides on the Add form alone", () => {
  assert.equal(labelHidden({ 'hide-label': 'add' }, 'add-form'), true)
  assert.equal(labelHidden({ 'hide-label': 'add' }, 'update-form'), false)
  assert.equal(labelHidden({ 'hide-label': 'add' }, 'view-form'), false)
})

ok("'update' hides on the Edit form alone", () => {
  assert.equal(labelHidden({ 'hide-label': 'update' }, 'add-form'), false)
  assert.equal(labelHidden({ 'hide-label': 'update' }, 'update-form'), true)
  assert.equal(labelHidden({ 'hide-label': 'update' }, 'view-form'), false)
})

ok("'view' hides on the View form alone", () => {
  assert.equal(labelHidden({ 'hide-label': 'view' }, 'add-form'), false)
  assert.equal(labelHidden({ 'hide-label': 'view' }, 'update-form'), false)
  assert.equal(labelHidden({ 'hide-label': 'view' }, 'view-form'), true)
})

ok("'everywhere' hides on every form", () => {
  for (const form of FORMS) {
    assert.equal(labelHidden({ 'hide-label': 'everywhere' }, form), true)
  }
})

// ---- everything else reads as shown ----

ok('an absent key shows on every form', () => {
  for (const form of FORMS) {
    assert.equal(labelHidden({}, form), false)
  }
})

ok('a field that is null or undefined shows on every form', () => {
  for (const form of FORMS) {
    assert.equal(labelHidden(null, form), false)
    assert.equal(labelHidden(undefined, form), false)
  }
})

ok('a legacy [] shows on every form (Lisp nil on the wire)', () => {
  for (const form of FORMS) {
    assert.equal(labelHidden({ 'hide-label': [] }, form), false)
  }
})

ok('the whole shown-on-every-form sweep', () => {
  for (const value of SHOWN_VALUES) {
    for (const form of FORMS) {
      assert.equal(labelHidden({ 'hide-label': value }, form), false,
        `${JSON.stringify(value) ?? String(value)} on ${form}`)
    }
  }
})

ok('a scoped value is a string, never truthy by shape', () => {
  // The truthiness trap the plan names: 'add' and 'update' are
  // non-empty strings, so a bare `if (field['hide-label'])` would
  // hide on every form. Each hides on exactly one of the three.
  for (const scope of ['add', 'update', 'view']) {
    const hiddenOn = FORMS.filter(form =>
      labelHidden({ 'hide-label': scope }, form))
    assert.deepEqual(hiddenOn, [`${scope}-form`])
  }
})

ok('the answer is a boolean on every cell', () => {
  for (const value of [true, false, undefined, null,
                       'add', 'update', 'view', 'everywhere', 'junk', []]) {
    for (const form of FORMS) {
      assert.equal(typeof labelHidden({ 'hide-label': value }, form),
        'boolean')
    }
  }
})

ok('the field object is never mutated', () => {
  const field = Object.freeze({ 'hide-label': 'view', label: 'Body' })
  assert.equal(labelHidden(field, 'view-form'), true)
  assert.equal(labelHidden(field, 'add-form'), false)
  assert.deepEqual(field, { 'hide-label': 'view', label: 'Body' })
})

console.log(`${passed} tests passed`)
