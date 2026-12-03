// Dependency-free imageCaptions.ts tests — same transpile +
// data-URL import pattern as pickerSearch.test.mjs (this host's
// Node 22 lacks native TS stripping). Run: npm run
// test:image-captions
import assert from 'node:assert/strict'
import fs from 'node:fs'
import path from 'node:path'
import url from 'node:url'
import ts from 'typescript'

const here = path.dirname(url.fileURLToPath(import.meta.url))
const src = fs.readFileSync(
  path.join(here, 'imageCaptions.ts'), 'utf8')
const out = ts.transpileModule(src, {
  compilerOptions: {
    module: ts.ModuleKind.ESNext,
    target: ts.ScriptTarget.ES2020
  }
}).outputText
const mod = await import(
  'data:text/javascript;base64,'
  + Buffer.from(out).toString('base64'))
const { captionFor, fieldCaptions } = mod

let passed = 0
function ok(name, fn) {
  fn()
  passed++
  console.log(`ok - ${name}`)
}

// The fixture's album A on the wire: one real caption; a
// whitespace-only caption and a null one never ride the wire, so
// the sibling is shorter than the gallery it captions.
const one = [{ name: '/a/one.png', caption: 'One' }]

// ---- captionFor ----

ok('a hit returns the caption', () => {
  assert.equal(captionFor(one, '/a/one.png'), 'One')
})

ok('a missing path → undefined', () => {
  assert.equal(captionFor(one, '/a/two.png'), undefined)
})

ok('a missing sibling (undefined / null) → undefined', () => {
  assert.equal(captionFor(undefined, '/a/one.png'), undefined)
  assert.equal(captionFor(null, '/a/one.png'), undefined)
})

ok('a non-array sibling → undefined', () => {
  assert.equal(captionFor({}, '/a/one.png'), undefined)
  assert.equal(captionFor('One', '/a/one.png'), undefined)
})

ok('an empty path → undefined', () => {
  assert.equal(captionFor(one, ''), undefined)
})

ok('a blank or whitespace-only caption → undefined', () => {
  // Decision 6, the frontend half: the backend drops blank
  // captions, and a stale or hand-built sibling is guarded here.
  const pairs = [
    { name: '/a/two.png', caption: '   ' },
    { name: '/a/three.png', caption: '' }
  ]
  assert.equal(captionFor(pairs, '/a/two.png'), undefined)
  assert.equal(captionFor(pairs, '/a/three.png'), undefined)
})

ok('a pair with a missing or non-string caption → undefined', () => {
  assert.equal(captionFor([{ name: '/a/one.png' }], '/a/one.png'),
    undefined)
  assert.equal(
    captionFor([{ name: '/a/one.png', caption: 7 }], '/a/one.png'),
    undefined)
})

ok('matched by exact name, never by position', () => {
  // The sibling is not "the first image's caption": a path that
  // sits only in the second pair reads its own caption, and the
  // list cell's sorted order cannot move a caption onto a
  // neighbour. A trailing space is another path.
  const pairs = [
    { name: '/a/two.png', caption: 'Two' },
    { name: '/a/one.png', caption: 'One' }
  ]
  assert.equal(captionFor(pairs, '/a/one.png'), 'One')
  assert.equal(captionFor(pairs, '/a/two.png'), 'Two')
  assert.equal(captionFor(pairs, '/a/one.png '), undefined)
})

ok('a non-blank caption is returned verbatim', () => {
  assert.equal(captionFor([{ name: '/a/one.png', caption: ' One ' }],
    '/a/one.png'), ' One ')
})

// ---- fieldCaptions ----

ok('a captioned field reads its "<field>-captions" sibling', () => {
  const record = { cover: '/a/cover.png', 'cover-captions': one }
  assert.deepEqual(fieldCaptions(record,
    { caption: 'cover-caption' }, 'cover'), one)
})

ok('no :caption wire key → undefined, even when the record holds ' +
  'a same-named key', () => {
  // Only a field that declares its own :caption reads the sibling:
  // a neighbouring image field must not borrow it.
  const record = { 'cover-captions': one }
  assert.equal(fieldCaptions(record, {}, 'cover'), undefined)
  assert.equal(fieldCaptions(record, { caption: '' }, 'cover'),
    undefined)
})

ok('no fieldKey or no record → undefined', () => {
  assert.equal(fieldCaptions({ 'cover-captions': one },
    { caption: 'cover-caption' }, undefined), undefined)
  assert.equal(fieldCaptions(undefined,
    { caption: 'cover-caption' }, 'cover'), undefined)
  assert.equal(fieldCaptions(null,
    { caption: 'cover-caption' }, 'cover'), undefined)
})

ok('a non-array sibling → undefined', () => {
  assert.equal(fieldCaptions({ 'cover-captions': null },
    { caption: 'cover-caption' }, 'cover'), undefined)
  assert.deepEqual(fieldCaptions({ 'cover-captions': [] },
    { caption: 'cover-caption' }, 'cover'), [])
})

console.log(`${passed} passed`)
