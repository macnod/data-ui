// Dependency-free rowLabel.ts tests — same transpile + data-URL
// import pattern as columns.test.mjs (this host's Node 22 lacks
// native TS stripping). Run: npm run test:row-label
import assert from 'node:assert/strict'
import fs from 'node:fs'
import path from 'node:path'
import url from 'node:url'
import ts from 'typescript'

const here = path.dirname(url.fileURLToPath(import.meta.url))
const src = fs.readFileSync(
  path.join(here, 'rowLabel.ts'), 'utf8')
const out = ts.transpileModule(src, {
  compilerOptions: {
    module: ts.ModuleKind.ESNext,
    target: ts.ScriptTarget.ES2020
  }
}).outputText
const mod = await import(
  'data:text/javascript;base64,'
  + Buffer.from(out).toString('base64'))
const { rowLabel } = mod

let passed = 0
function ok(name, fn) {
  fn()
  passed++
  console.log(`ok - ${name}`)
}

// A list-form shaped like the wire: field entries with the
// registered identity boolean, in wire order.
const form = (fields) => Object.fromEntries(
  fields.map(([k, identity]) => [k, { identity }]))

// ---- rung 1: identity ----
ok('identity wins over title and name', () => {
  assert.equal(
    rowLabel(form([['title', true], ['name', false]]),
      { title: 'T', name: 'N', id: 'i' }),
    'T')
})
ok('identity wins over a readable text column that precedes it', () => {
  // Wire order: the text column first, identity second — the
  // identity rung still wins (rungs are precedence, not order).
  assert.equal(
    rowLabel(form([['summary', false], ['title', true]]),
      { summary: 'S', title: 'T', id: 'i' }),
    'T')
})
ok('composite identity picks the first in wire order', () => {
  // Backlog notes declare :title and :item both :identity t;
  // :title compiles first, so the readable one wins.
  assert.equal(
    rowLabel(form([['title', true], ['item', true]]),
      { title: 'My note', item: 'Some item', id: 'i' }),
    'My note')
})
ok('blank identity value falls through to title', () => {
  assert.equal(
    rowLabel(form([['title', true], ['name', false]]),
      { title: '  ', name: 'N', id: 'i' }),
    'N')
})
ok('missing identity value falls through to title', () => {
  assert.equal(
    rowLabel(form([['title', true], ['name', false]]),
      { name: 'N', id: 'i' }),
    'N')
})
ok('non-string identity value falls through', () => {
  // The wire spells booleans / numbers as JSON booleans /
  // numbers; only a string value can name a row.
  assert.equal(
    rowLabel(form([['title', true], ['name', false]]),
      { title: 42, name: 'N', id: 'i' }),
    'N')
})

// ---- rungs 2-3: title before name ----
ok('title before name when neither is identity', () => {
  assert.equal(
    rowLabel(form([['title', false], ['name', false]]),
      { title: 'T', name: 'N', id: 'i' }),
    'T')
})
ok('name when title is absent from the form', () => {
  assert.equal(
    rowLabel(form([['name', false]]),
      { name: 'N', id: 'i' }),
    'N')
})
ok('blank title falls through to name', () => {
  assert.equal(
    rowLabel(form([['title', false], ['name', false]]),
      { title: '', name: 'N', id: 'i' }),
    'N')
})
ok('title / name absent from the form is not read from the record', () => {
  // The ladder walks the form's keys; a record carrying a
  // title the form does not list is not a naming source.
  assert.equal(
    rowLabel(form([['summary', false]]),
      { title: 'T', summary: 'S', id: 'i' }),
    'S')
})

// ---- rung 4: readable text column ----
ok('rung 4 skips id, created-at, updated-at', () => {
  assert.equal(
    rowLabel(
      form([['id', false], ['created-at', false],
            ['updated-at', false], ['summary', false]]),
      { id: 'i', 'created-at': '2026-12-13T00:00:00',
        'updated-at': '2026-12-13T00:00:00', summary: 'S' }),
    'S')
})
ok('rung 4 skips non-string values', () => {
  // Booleans and numbers never pass (the wire spells them JSON
  // booleans / numbers, not strings).
  assert.equal(
    rowLabel(form([['done', false], ['count', false],
                   ['summary', false]]),
      { done: true, count: 7, summary: 'S', id: 'i' }),
    'S')
})
ok('rung 4 takes the first wire-order readable column', () => {
  assert.equal(
    rowLabel(form([['slug', false], ['summary', false]]),
      { slug: 'sl', summary: 'S', id: 'i' }),
    'sl')
})
ok('rung 4 accepts a UUID-shaped value in an unmarked field', () => {
  // Accepted: RFC-4122 shape sniffing is more machinery than
  // the case deserves; the model author's answer is :identity t.
  assert.equal(
    rowLabel(form([['ref', false]]),
      { ref: 'a1b2c3d4-e5f6-7890-abcd-ef1234567890', id: 'i' }),
    'a1b2c3d4-e5f6-7890-abcd-ef1234567890')
})

// ---- rung 5: id ----
ok('id fallback when everything else is blank', () => {
  assert.equal(
    rowLabel(form([['title', false], ['name', false],
                   ['summary', false]]),
      { title: '', name: '   ', summary: null, id: 'row-1' }),
    'row-1')
})
ok('id fallback when the form has no usable field', () => {
  assert.equal(
    rowLabel(form([['created-at', false], ['updated-at', false]]),
      { 'created-at': '2026-12-13T00:00:00', id: 'row-2' }),
    'row-2')
})
ok('undefined form → id', () => {
  // The delete path renders past its data guard, so this is
  // unreachable in practice; the rung covers it regardless.
  assert.equal(rowLabel(undefined, { id: 'row-3' }), 'row-3')
})
ok('record without any id degrades to empty string', () => {
  assert.equal(rowLabel(form([['title', false]]), {}), '')
})

// ---- hide-list ----
ok('hide-list is never walked', () => {
  // A form-level declaration, not a field: it must not fire
  // any rung even if the record carries the key.
  const f = form([['title', false]])
  f['hide-list'] = { identity: true }
  assert.equal(
    rowLabel(f, { title: 'T', 'hide-list': 'HL', id: 'i' }),
    'T')
})
ok('hide-list-only form → id', () => {
  const f = { 'hide-list': true }
  assert.equal(rowLabel(f, { id: 'row-4' }), 'row-4')
})

// ---- the backlog-items shape the item reported ----
ok('backlog items shape: created-at-first wire leads to title', () => {
  // The reported bug: the items list-form arrives
  // ["created-at","updated-at","title","status",...] — the old
  // listFields[0] heuristic read the timestamp. The ladder's
  // identity rung (:title is :identity t on :items) names it.
  const itemsForm = {
    'created-at': { identity: false },
    'updated-at': { identity: false },
    title: { identity: true },
    status: { identity: false }
  }
  assert.equal(
    rowLabel(itemsForm,
      { 'created-at': '2026-11-30T06:33:14',
        'updated-at': '2026-11-30T06:33:14',
        title: 'Delete confirmation names rows by the first '
          + 'list column instead of the title',
        status: '40 Implementing', id: 'abc' }),
    'Delete confirmation names rows by the first list column '
      + 'instead of the title')
})

console.log(`\n${passed} tests passed`)