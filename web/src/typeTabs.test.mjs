import assert from 'node:assert/strict'
import fs from 'node:fs'
import ts from 'typescript'

const src = fs.readFileSync(new URL('./typeTabs.ts', import.meta.url), 'utf8')
const out = ts.transpileModule(src, {
  compilerOptions: {
    module: ts.ModuleKind.ESNext,
    target: ts.ScriptTarget.ES2020
  }
}).outputText
const { isHomeTab, landingType } = await import(
  'data:text/javascript;base64,' + Buffer.from(out).toString('base64'))

const privacy = { name: 'privacy', category: 'user', hideTab: true }
const pages = { name: 'pages', category: 'system' }
const posts = { name: 'posts', category: 'user' }
const about = { name: 'about', category: 'user', hideTab: false }
const types = [privacy, pages, posts, about]

assert.deepEqual(types.filter(isHomeTab), [posts, about])
for (const source of ['login', 'home']) {
  assert.equal(landingType(types, 'about', source), about)
  assert.equal(landingType(types, 'pages', source), pages)
  for (const stale of ['privacy', 'gone', null, undefined, []]) {
    assert.equal(landingType(types, stale, source), posts)
    assert.equal(landingType([privacy], stale, source), undefined)
  }
  assert.equal(landingType([], 'posts', source), undefined)
}
// Only login may fall back to another category without a landing.
assert.equal(landingType([privacy, pages], null, 'login'), pages)
assert.equal(landingType([privacy, pages], null, 'home'), undefined)
assert.equal(types[0], privacy)
console.log('ok - Home tabs and automatic landing choices')
