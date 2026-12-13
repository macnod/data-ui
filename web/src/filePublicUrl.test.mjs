// Dependency-free filePublicUrl.ts tests: transpile the TS source
// with the installed typescript package, import the ES module
// through a data URL, and run assertions with node:assert/strict.
// Leaves no generated file. Run:
//   npm run test:file-url
import assert from 'node:assert/strict'
import fs from 'node:fs'
import path from 'node:path'
import url from 'node:url'
import ts from 'typescript'

const here = path.dirname(url.fileURLToPath(import.meta.url))
const src = fs.readFileSync(
  path.join(here, 'filePublicUrl.ts'), 'utf8')
const out = ts.transpileModule(src, {
  compilerOptions: {
    module: ts.ModuleKind.ESNext,
    target: ts.ScriptTarget.ES2020
  }
}).outputText
const mod = await import(
  'data:text/javascript;base64,'
  + Buffer.from(out).toString('base64'))
const { publicFileUrl } = mod

let passed = 0
function ok(name, fn) {
  fn()
  passed++
  console.log(`ok - ${name}`)
}

// ---- the shape ----
ok('shape: the backend test vector (images / /pp-cover-one.png)', () => {
  assert.equal(
    publicFileUrl('images', '/pp-cover-one.png'),
    '/p/files/images/pp-cover-one.png')
})
ok('shape: root-relative, /p/files/<type>/<path>', () => {
  const u = publicFileUrl('photos', '/a.png')
  assert.ok(u.startsWith('/p/files/photos/'))
  assert.ok(!u.includes('://'))
})

// ---- the leading slash ----
ok('leading slash: stripped exactly once', () => {
  assert.equal(
    publicFileUrl('images', 'cover.png'),
    '/p/files/images/cover.png')
})
ok('leading slash: a second slash is an empty segment → null', () => {
  assert.equal(publicFileUrl('images', '//a.png'), null)
})
ok('leading slash: an interior double slash → null', () => {
  assert.equal(publicFileUrl('images', '/a//b.png'), null)
})

// ---- multi-segment paths ----
ok('multi-segment: joined with / , each segment encoded', () => {
  assert.equal(
    publicFileUrl('images', '/photos/2026/a b.png'),
    '/p/files/images/photos/2026/a%20b.png')
})

// ---- percent encoding ----
ok('encoding: space → %20', () => {
  assert.equal(
    publicFileUrl('images', '/a b.png'),
    '/p/files/images/a%20b.png')
})
ok('encoding: # → %23, ? → %3F', () => {
  assert.equal(
    publicFileUrl('images', '/a#b?c.png'),
    '/p/files/images/a%23b%3Fc.png')
})
ok('encoding: + → %2B', () => {
  assert.equal(
    publicFileUrl('images', '/a+b.png'),
    '/p/files/images/a%2Bb.png')
})
ok('encoding: the five encodeURIComponent leaves (!\'()*) are encoded', () => {
  // encodeURIComponent keeps !'()* literal; the route decoder's
  // spelling does not — a raw ")" would close a pasted Markdown
  // image early, so the builder encodes all five.
  assert.equal(
    publicFileUrl('images', "/a!b'c(d)e*f.png"),
    '/p/files/images/a%21b%27c%28d%29e%2Af.png')
})
ok('encoding: ASCII unreserved kept verbatim', () => {
  assert.equal(
    publicFileUrl('images', '/a-b_c.d~e.png'),
    '/p/files/images/a-b_c.d~e.png')
})
ok('encoding: hex digits uppercase (é → %C3%A9, not %c3%a9)', () => {
  assert.equal(
    publicFileUrl('images', '/caf\u00e9.png'),
    '/p/files/images/caf%C3%A9.png')
})
ok('encoding: UTF-8 bytes, not the backend encoder\'s Latin-1 mojibake', () => {
  // url-encode-segment (lisp/public-pages.lisp) runs
  // alphanumericp over each UTF-8 byte's code-char, so "café"
  // comes out "cafÃ%A9" — a raw Ã (U+00C3) that the route's own
  // decoder rejects (raw non-ASCII decodes to nil), not the
  // clean UTF-8 pair. Verified in the item's image.
  const u = publicFileUrl('images', '/\u00e9.png')
  assert.equal(u, '/p/files/images/%C3%A9.png')
  assert.ok(!u.includes('%C3%83'))
})

// ---- the type segment ----
ok('type: lowercased defensively (the wire value already is)', () => {
  assert.equal(
    publicFileUrl('IMAGES', '/a.png'),
    '/p/files/images/a.png')
})

// ---- no servable file URL ----
ok('path: null → null', () => {
  assert.equal(publicFileUrl('images', null), null)
})
ok('path: undefined → null', () => {
  assert.equal(publicFileUrl('images', undefined), null)
})
ok('path: empty string → null', () => {
  assert.equal(publicFileUrl('images', ''), null)
})
ok('path: [] (the plist-to-json nil shape) → null', () => {
  assert.equal(publicFileUrl('images', []), null)
})
ok('path: a number → null', () => {
  assert.equal(publicFileUrl('images', 42), null)
})
ok('table: null → null', () => {
  assert.equal(publicFileUrl(null, '/a.png'), null)
})
ok('table: undefined → null', () => {
  assert.equal(publicFileUrl(undefined, '/a.png'), null)
})
ok('table: empty string → null', () => {
  assert.equal(publicFileUrl('', '/a.png'), null)
})
ok('table: [] (the plist-to-json nil shape) → null', () => {
  assert.equal(publicFileUrl([], '/a.png'), null)
})
ok('table: a number → null', () => {
  assert.equal(publicFileUrl(42, '/a.png'), null)
})

// ---- directory-shaped paths ----
ok('directory: "/" → null', () => {
  assert.equal(publicFileUrl('images', '/'), null)
})
ok('directory: "/sub/" → null', () => {
  assert.equal(publicFileUrl('images', '/sub/'), null)
})
ok('directory: "sub/" (no leading slash) → null', () => {
  assert.equal(publicFileUrl('images', 'sub/'), null)
})
ok('directory: "//" → null', () => {
  assert.equal(publicFileUrl('images', '//'), null)
})

console.log(`\n${passed} tests passed`)