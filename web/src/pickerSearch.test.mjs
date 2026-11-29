// Dependency-free pickerSearch.ts tests — same transpile +
// data-URL import pattern as columns.test.mjs (this host's
// Node 22 lacks native TS stripping). Run: npm run
// test:picker-search
import assert from 'node:assert/strict'
import fs from 'node:fs'
import path from 'node:path'
import url from 'node:url'
import ts from 'typescript'

const here = path.dirname(url.fileURLToPath(import.meta.url))
const src = fs.readFileSync(
  path.join(here, 'pickerSearch.ts'), 'utf8')
const out = ts.transpileModule(src, {
  compilerOptions: {
    module: ts.ModuleKind.ESNext,
    target: ts.ScriptTarget.ES2020
  }
}).outputText
const mod = await import(
  'data:text/javascript;base64,'
  + Buffer.from(out).toString('base64'))
const { showPickerSearch } = mod

let passed = 0
function ok(name, fn) {
  fn()
  passed++
  console.log(`ok - ${name}`)
}

// ---- today's constants: threshold 10, cap 8 ----
// The two clauses meet at 9: 8 is the biggest set that shows
// flat, 9 the smallest that earns the box. No real palette sits
// at exactly 8 and exactly 9 values, so only this test pins the
// boundary.
const T = 10
const CAP = 8

ok('10/8: empty set → false', () => {
  assert.equal(showPickerSearch(0, T, CAP), false)
})
ok('10/8: six values (a status palette) → false', () => {
  assert.equal(showPickerSearch(6, T, CAP), false)
})
ok('10/8: eight values, the cap itself → false', () => {
  assert.equal(showPickerSearch(8, T, CAP), false)
})
ok('10/8: nine values → true (cap clause, below the threshold)', () => {
  assert.equal(showPickerSearch(9, T, CAP), true)
})
ok('10/8: ten values → true (threshold clause)', () => {
  assert.equal(showPickerSearch(10, T, CAP), true)
})
ok('10/8: forty values → true', () => {
  assert.equal(showPickerSearch(40, T, CAP), true)
})

// ---- each clause binds on its own ----
ok('10/50: nine values → false (the cap does not bind)', () => {
  assert.equal(showPickerSearch(9, 10, 50), false)
})
ok('10/50: ten values → true (the threshold binds alone)', () => {
  assert.equal(showPickerSearch(10, 10, 50), true)
})
ok('3/8: four values → true (the threshold binds, cap slack)', () => {
  assert.equal(showPickerSearch(4, 3, 8), true)
})

console.log(`\n${passed} tests passed`)
