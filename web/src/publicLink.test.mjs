// Dependency-free publicLink.ts tests: transpile the TS source
// with the installed typescript package, import the ES module
// through a data URL, and run assertions with node:assert/strict.
// Leaves no generated file. Run:
//   npm run test:public-link
import assert from 'node:assert/strict'
import fs from 'node:fs'
import path from 'node:path'
import url from 'node:url'
import ts from 'typescript'

const here = path.dirname(url.fileURLToPath(import.meta.url))
const src = fs.readFileSync(
  path.join(here, 'publicLink.ts'), 'utf8')
const out = ts.transpileModule(src, {
  compilerOptions: {
    module: ts.ModuleKind.ESNext,
    target: ts.ScriptTarget.ES2020
  }
}).outputText
const mod = await import(
  'data:text/javascript;base64,'
  + Buffer.from(out).toString('base64'))
const { hashPermalink, bestLinkUrl, hasPublicUrl, linkLabel, linkFieldUrl } = mod

let passed = 0
function ok(name, fn) {
  fn()
  passed++
  console.log(`ok - ${name}`)
}

const UUID = 'c0ffee00-1234-5678-9abc-def012345678'

ok('link field preserves the full address used for Open and Copy', () => {
  for (const value of [
    'https://second-take.demo.data-ui.com/p/',
    'HTTP://localhost:8081/#/app?type=items&id=2',
    'https://demo.example/files/a%20b?a=1&b=2#part'
  ]) assert.equal(linkFieldUrl(`  ${value}  `), value)
})
ok('link field rejects non-web, credentialed and ambiguous targets', () => {
  for (const value of [
    null, undefined, 1, [], '', '   ', '/p/files/images/a.png',
    '//example.org/', 'mailto:me@example.org', 'javascript:alert(1)',
    'https://user@example.org', 'https:///missing-host',
    'https://example.org/a b', 'http://a\n.com', 'https://a\\b/'
  ]) assert.equal(linkFieldUrl(value), null)
})

// ---- hashPermalink ----
ok('hashPermalink: reproduces the exact old string', () => {
  assert.equal(
    hashPermalink('https://app.example', '/', 'posts', UUID),
    `https://app.example/#/app?type=posts&id=${UUID}`)
})
ok('hashPermalink: pathname with segments is preserved', () => {
  assert.equal(
    hashPermalink('https://app.example', '/some/base/', 'posts', UUID),
    `https://app.example/some/base/#/app?type=posts&id=${UUID}`)
})
ok('hashPermalink: type and id are encoded', () => {
  assert.equal(
    hashPermalink('http://x', '/', 'my type', 'a/b'),
    'http://x/#/app?type=my%20type&id=a%2Fb')
})
ok('hashPermalink: no mode and no list params', () => {
  const s = hashPermalink('http://x', '/', 'posts', UUID)
  assert.ok(!s.includes('mode='))
  assert.ok(!s.includes('page='))
  assert.ok(!s.includes('q='))
})

// ---- bestLinkUrl ----
ok('bestLinkUrl: public string wins', () => {
  assert.equal(
    bestLinkUrl('https://blog.example/p/posts/x', 'http://x/#/app'),
    'https://blog.example/p/posts/x')
})
ok('bestLinkUrl: undefined falls back', () => {
  assert.equal(bestLinkUrl(undefined, 'HASH'), 'HASH')
})
ok('bestLinkUrl: null falls back', () => {
  assert.equal(bestLinkUrl(null, 'HASH'), 'HASH')
})
ok('bestLinkUrl: empty string falls back', () => {
  assert.equal(bestLinkUrl('', 'HASH'), 'HASH')
})
ok('bestLinkUrl: [] (the plist-to-json nil shape) falls back', () => {
  assert.equal(bestLinkUrl([], 'HASH'), 'HASH')
})
ok('bestLinkUrl: a number falls back', () => {
  assert.equal(bestLinkUrl(42, 'HASH'), 'HASH')
})
ok('bestLinkUrl: an object falls back', () => {
  assert.equal(bestLinkUrl({ url: 'x' }, 'HASH'), 'HASH')
})

// ---- hasPublicUrl ----
const PUBLIC = 'https://backlog.demo.data-ui.com/p/items/x'
ok('hasPublicUrl: a nonempty string is a public URL', () => {
  assert.equal(hasPublicUrl(PUBLIC), true)
})
ok('hasPublicUrl: undefined is not', () => {
  assert.equal(hasPublicUrl(undefined), false)
})
ok('hasPublicUrl: null is not', () => {
  assert.equal(hasPublicUrl(null), false)
})
ok('hasPublicUrl: empty string is not', () => {
  assert.equal(hasPublicUrl(''), false)
})
ok('hasPublicUrl: [] (the plist-to-json nil shape) is not', () => {
  assert.equal(hasPublicUrl([]), false)
})
ok('hasPublicUrl: a number is not', () => {
  assert.equal(hasPublicUrl(42), false)
})
ok('hasPublicUrl: an object is not', () => {
  assert.equal(hasPublicUrl({ url: 'x' }), false)
})

// ---- linkLabel ----
// The button's label: Public Link when the click copies the public
// page URL, Link when it falls back to the hash permalink.
ok('linkLabel: a public URL reads Public Link', () => {
  assert.equal(linkLabel(PUBLIC), 'Public Link')
})
ok('linkLabel: undefined reads Link', () => {
  assert.equal(linkLabel(undefined), 'Link')
})
ok('linkLabel: null reads Link', () => {
  assert.equal(linkLabel(null), 'Link')
})
ok('linkLabel: empty string reads Link', () => {
  assert.equal(linkLabel(''), 'Link')
})
ok('linkLabel: [] (the plist-to-json nil shape) reads Link', () => {
  assert.equal(linkLabel([]), 'Link')
})
ok('linkLabel: a number reads Link', () => {
  assert.equal(linkLabel(42), 'Link')
})
ok('linkLabel: an object reads Link', () => {
  assert.equal(linkLabel({ url: 'x' }), 'Link')
})
// Label and copied URL share one predicate: the label says
// Public Link exactly when bestLinkUrl does not fall back.
ok('linkLabel agrees with bestLinkUrl on every shape', () => {
  const shapes = [PUBLIC, undefined, null, '', [], 42, { url: 'x' }]
  for (const v of shapes) {
    assert.equal(linkLabel(v) === 'Public Link',
      bestLinkUrl(v, 'HASH') !== 'HASH')
  }
})

console.log(`\n${passed} tests passed`)
