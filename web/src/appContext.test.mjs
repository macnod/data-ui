// Dependency-free appContext.ts tests: transpile the TS source with
// the installed typescript package, import through a data URL for the
// import-free module and through a CommonJS shim for the one that
// imports ./dui, and run assertions with node:assert/strict. Leaves no
// generated file. Run:
//   npm run test:app-context
import assert from 'node:assert/strict'
import fs from 'node:fs'
import path from 'node:path'
import url from 'node:url'
import ts from 'typescript'
import { createRequire } from 'node:module'

const here = path.dirname(url.fileURLToPath(import.meta.url))
const require = createRequire(import.meta.url)

function compile(file, module) {
  return ts.transpileModule(
    fs.readFileSync(path.join(here, file), 'utf8'), {
      compilerOptions: {
        module, target: ts.ScriptTarget.ES2020
      }
    }).outputText
}

// dui.ts is import-free: a data-URL import.
const dui = await import('data:text/javascript;base64,'
  + Buffer.from(compile('dui.ts', ts.ModuleKind.ESNext))
    .toString('base64'))
// appContext.ts imports ./dui: CommonJS with that one import shimmed.
function loadCjs(file, shim) {
  const mod = { exports: {} }
  new Function('require', 'module', 'exports',
    compile(file, ts.ModuleKind.CommonJS))(shim, mod, mod.exports)
  return mod.exports
}
const mod = loadCjs('appContext.ts', id => id === './dui' ? dui : require(id))
const { appContext, applyAppContext, clearAppContext, INIT_TYPE,
        DUI_ATTR } = { ...mod, ...dui }

let passed = 0
function ok(name, fn) {
  fn()
  passed++
  console.log(`ok - ${name}`)
}

const base = {
  loggedIn: true, type: 'todos', section: 'home', view: 'list',
  guest: false, landing: true, theme: null, safeMode: false
}

// ---- signed out ----
ok('signed out: the login view alone, plus the document\'s theme and safe mode', () => {
  const out = appContext({ ...base, loggedIn: false, theme: 'dark',
    safeMode: true })
  assert.deepEqual(out, {
    [DUI_ATTR.view]: 'login', [DUI_ATTR.theme]: 'dark',
    [DUI_ATTR.safeMode]: 'true' })
})
ok('signed out: type, section, guest and landing are never emitted', () => {
  const out = appContext({ ...base, loggedIn: false, type: 'todos',
    guest: true, landing: true })
  assert.equal(DUI_ATTR.type in out, false)
  assert.equal(DUI_ATTR.section in out, false)
  assert.equal(DUI_ATTR.guest in out, false)
  assert.equal(DUI_ATTR.landing in out, false)
})

// ---- signed in ----
ok('signed in: a resolved screen emits every attribute it knows', () => {
  const out = appContext(base)
  assert.deepEqual(out, {
    [DUI_ATTR.view]: 'list', [DUI_ATTR.type]: 'todos',
    [DUI_ATTR.section]: 'home', [DUI_ATTR.guest]: 'false',
    [DUI_ATTR.landing]: 'true' })
})
ok('signed in: the booleans are spelled "true" / "false"', () => {
  const out = appContext({ ...base, guest: true, landing: false })
  assert.equal(out[DUI_ATTR.guest], 'true')
  assert.equal(out[DUI_ATTR.landing], 'false')
})
ok('the pre-login placeholder type is never a type', () => {
  const out = appContext({ ...base, type: INIT_TYPE })
  assert.equal(DUI_ATTR.type in out, false)
})
ok('an unresolved type, view or section is an absent attribute', () => {
  const out = appContext({ ...base, type: null, view: null,
    section: null })
  assert.equal(DUI_ATTR.type in out, false)
  assert.equal(DUI_ATTR.view in out, false)
  assert.equal(DUI_ATTR.section in out, false)
})
ok('a landing not yet known is absent; known, it is spelled', () => {
  assert.equal(DUI_ATTR.landing in appContext({ ...base,
    landing: null }), false)
  assert.equal(appContext({ ...base, landing: false })[DUI_ATTR.landing],
    'false')
})
ok('edit and record follow the requested record state', () => {
  assert.equal(appContext({ ...base, view: 'edit' })[DUI_ATTR.view], 'edit')
  assert.equal(appContext({ ...base, view: 'record' })[DUI_ATTR.view],
    'record')
})
ok('a null theme emits no theme attribute (the caller owns it)', () => {
  assert.equal(DUI_ATTR.theme in appContext(base), false)
  assert.equal(appContext({ ...base, theme: 'light' })[DUI_ATTR.theme],
    'light')
})
ok('safe mode is true only while on', () => {
  assert.equal(DUI_ATTR.safeMode in appContext(base), false)
  assert.equal(appContext({ ...base, safeMode: true })[DUI_ATTR.safeMode],
    'true')
})

// ---- applying to an element ----
function target() {
  const attrs = new Map()
  const calls = []
  return {
    attrs, calls,
    setAttribute(name, value) {
      calls.push(['set', name, value]); attrs.set(name, value)
    },
    removeAttribute(name) {
      calls.push(['remove', name]); attrs.delete(name)
    }
  }
}
ok('applyAppContext sets a new attribute and leaves an equal one alone',
  () => {
    const t = target()
    const first = appContext(base)
    applyAppContext(t, first, {})
    assert.deepEqual([...t.attrs], [
      [DUI_ATTR.view, 'list'], [DUI_ATTR.type, 'todos'],
      [DUI_ATTR.section, 'home'], [DUI_ATTR.guest, 'false'],
      [DUI_ATTR.landing, 'true']])
    t.calls.length = 0
    applyAppContext(t, appContext(base), first)
    assert.deepEqual(t.calls, [], 'an unchanged map writes nothing')
    const next = appContext({ ...base, view: 'record' })
    applyAppContext(t, next, first)
    assert.deepEqual(t.calls, [['set', DUI_ATTR.view, 'record']])
    assert.equal(t.attrs.get(DUI_ATTR.type), 'todos')
  })
ok('applyAppContext removes what the next map no longer names', () => {
  const t = target()
  const list = appContext(base)
  applyAppContext(t, list, {})
  const landingUnknown = appContext({ ...base, landing: null })
  applyAppContext(t, landingUnknown, list)
  assert.equal(t.attrs.has(DUI_ATTR.landing), false)
  assert.equal(t.attrs.get(DUI_ATTR.view), 'list')
})
ok('clearAppContext removes exactly the previous map', () => {
  const t = target()
  const out = appContext(base)
  applyAppContext(t, out, {})
  t.attrs.set('data-not-ours', 'x')
  clearAppContext(t, out)
  assert.deepEqual([...t.attrs], [['data-not-ours', 'x']])
})

// ---- transitions ----
function walk(states) {
  const t = target()
  let previous = {}
  const snapshots = []
  for (const state of states) {
    const next = appContext(state)
    applyAppContext(t, next, previous)
    previous = next
    snapshots.push(Object.fromEntries(t.attrs))
  }
  return snapshots
}
ok('transition: list → record (loading) → logout → login again', () => {
  const [list, record, signedOut, again] = walk([
    base,
    { ...base, view: 'record' },
    { ...base, loggedIn: false, theme: 'light' },
    { ...base, type: 'notes', section: 'admin', view: 'page',
      guest: true, landing: false }])
  assert.equal(list[DUI_ATTR.view], 'list')
  assert.equal(record[DUI_ATTR.type], 'todos')
  assert.equal(record[DUI_ATTR.view], 'record')
  assert.deepEqual(signedOut, { [DUI_ATTR.view]: 'login',
    [DUI_ATTR.theme]: 'light' })
  assert.deepEqual(again, { [DUI_ATTR.view]: 'page',
    [DUI_ATTR.type]: 'notes', [DUI_ATTR.section]: 'admin',
    [DUI_ATTR.guest]: 'true', [DUI_ATTR.landing]: 'false' })
})
ok('transition: a history transition never reports the old type', () => {
  const [, unresolved, resolved] = walk([
    base,
    { ...base, type: null, view: null, landing: null },
    { ...base, type: 'notes', view: 'list', landing: false }])
  assert.equal(DUI_ATTR.type in unresolved, false)
  assert.equal(DUI_ATTR.view in unresolved, false)
  assert.equal(DUI_ATTR.landing in unresolved, false)
  assert.equal(resolved[DUI_ATTR.type], 'notes')
  assert.equal(resolved[DUI_ATTR.landing], 'false')
})
ok('transition: the theme flips on any screen and safe mode rides alone',
  () => {
    const [dark, safe] = walk([
      { ...base, theme: 'dark' },
      { ...base, theme: 'dark', safeMode: true }])
    assert.equal(dark[DUI_ATTR.theme], 'dark')
    assert.equal(DUI_ATTR.safeMode in dark, false)
    assert.equal(safe[DUI_ATTR.safeMode], 'true')
  })

console.log(`\n${passed} tests passed`)
