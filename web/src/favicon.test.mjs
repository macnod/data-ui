// Dependency-free favicon.ts tests: transpile the TS source with the
// installed typescript package, import the ES module through a data
// URL, and run assertions with node:assert/strict. Run:
//   npm run test:favicon
import assert from 'node:assert/strict'
import fs from 'node:fs'
import path from 'node:path'
import url from 'node:url'
import ts from 'typescript'

const here = path.dirname(url.fileURLToPath(import.meta.url))
const src = fs.readFileSync(path.join(here, 'favicon.ts'), 'utf8')
const out = ts.transpileModule(src, {
  compilerOptions: {
    module: ts.ModuleKind.ESNext,
    target: ts.ScriptTarget.ES2020
  }
}).outputText
const mod = await import(
  'data:text/javascript;base64,'
  + Buffer.from(out).toString('base64'))
const { faviconFromPublicInfo, faviconMimeType, applyFavicon } = mod

let passed = 0
function ok(name, fn) {
  fn()
  passed++
  console.log(`ok - ${name}`)
}

function makeLink(initialAttrs = {}) {
  const attrs = new Map(Object.entries(initialAttrs))
  return {
    attrs,
    setAttribute(k, v) { attrs.set(k, String(v)) },
    getAttribute(k) { return attrs.has(k) ? attrs.get(k) : null },
    removeAttribute(k) { attrs.delete(k) },
  }
}

function makeDoc(existingLink = null) {
  const appended = []
  let link = existingLink
  return {
    appended,
    head: {
      appendChild(el) {
        appended.push(el)
        if (el.getAttribute('rel') === 'icon') link = el
        return el
      }
    },
    querySelector(sel) {
      return sel === 'link[rel="icon"]' ? link : null
    },
    createElement(tag) {
      assert.equal(tag, 'link')
      return makeLink()
    }
  }
}

// ---- faviconFromPublicInfo ----

ok('faviconFromPublicInfo: returns trimmed non-empty favicon string', () => {
  assert.equal(
    faviconFromPublicInfo({ favicon: '/p/files/images/logo.png' }),
    '/p/files/images/logo.png')
  assert.equal(
    faviconFromPublicInfo({ favicon: '  /p/files/images/logo.webp  ' }),
    '/p/files/images/logo.webp')
})

ok('faviconFromPublicInfo: rejects absent, empty, blank, [], null, non-strings', () => {
  for (const val of [
    undefined, null, '', '   ', [], 42, { url: '/a.png' }, true
  ]) {
    assert.equal(faviconFromPublicInfo({ favicon: val }), null)
  }
  for (const res of [undefined, null, '', [], 42, {}]) {
    assert.equal(faviconFromPublicInfo(res), null)
  }
})

// ---- faviconMimeType ----

ok('faviconMimeType: maps supported extensions case-insensitively', () => {
  assert.equal(faviconMimeType('/p/files/images/logo.png'), 'image/png')
  assert.equal(faviconMimeType('/p/files/images/logo.jpg'), 'image/jpeg')
  assert.equal(faviconMimeType('/p/files/images/logo.jpeg'), 'image/jpeg')
  assert.equal(faviconMimeType('/p/files/images/logo.gif'), 'image/gif')
  assert.equal(faviconMimeType('/p/files/images/logo.webp'), 'image/webp')
  assert.equal(faviconMimeType('/favicon.ico'), 'image/x-icon')
  assert.equal(faviconMimeType('/p/files/images/LOGO.PNG'), 'image/png')
  assert.equal(faviconMimeType('/p/files/images/logo.png?v=2'), 'image/png')
})

ok('faviconMimeType: returns null for unknown, missing, dotfile, dir-dot', () => {
  assert.equal(faviconMimeType('/p/files/images/logo.svg'), null)
  assert.equal(faviconMimeType('/p/files/images/logo.pdf'), null)
  assert.equal(faviconMimeType('/p/files/images/logo'), null)
  assert.equal(faviconMimeType('/p/files/images/logo.'), null)
  assert.equal(faviconMimeType('/p/files/images/.png'), null)
  assert.equal(faviconMimeType('/p/files/v1.2/logo'), null)
  assert.equal(faviconMimeType(''), null)
})

// ---- applyFavicon ----

ok('applyFavicon: updates existing link[rel="icon"] with href and MIME type', () => {
  const existing = makeLink({ rel: 'icon', href: '/favicon.ico' })
  const doc = makeDoc(existing)
  applyFavicon(doc, '/p/files/images/logo.png')
  assert.equal(doc.appended.length, 0)
  assert.equal(existing.getAttribute('href'), '/p/files/images/logo.png')
  assert.equal(existing.getAttribute('type'), 'image/png')
})

ok('applyFavicon: creates and appends link[rel="icon"] when missing', () => {
  const doc = makeDoc(null)
  applyFavicon(doc, '/p/files/images/logo.webp')
  assert.equal(doc.appended.length, 1)
  assert.equal(doc.appended[0].getAttribute('rel'), 'icon')
  assert.equal(doc.appended[0].getAttribute('href'), '/p/files/images/logo.webp')
  assert.equal(doc.appended[0].getAttribute('type'), 'image/webp')
})

ok('applyFavicon: removes stale type attribute when extension has no MIME mapping', () => {
  const existing = makeLink({ rel: 'icon', href: '/a.png', type: 'image/png' })
  const doc = makeDoc(existing)
  applyFavicon(doc, '/p/files/images/icon-noext')
  assert.equal(existing.getAttribute('href'), '/p/files/images/icon-noext')
  assert.equal(existing.getAttribute('type'), null)
})

ok('applyFavicon: null href is a no-op', () => {
  const existing = makeLink({ rel: 'icon', href: '/favicon.ico' })
  const doc = makeDoc(existing)
  applyFavicon(doc, null)
  assert.equal(existing.getAttribute('href'), '/favicon.ico')
  assert.equal(doc.appended.length, 0)
})

console.log(`\n${passed} tests passed`)
