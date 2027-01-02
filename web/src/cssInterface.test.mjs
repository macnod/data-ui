// The selector contract, web side: the fixture
// (tests/fixtures/css-interface.json) and the constants (dui.ts) say
// the same thing, and the sources render every constant. dui.ts is
// import-free, so it is transpiled with the installed typescript
// package and imported through a data URL. The Lisp twin —
// tests/css-interface-tests.lisp — adds the documentation. Leaves no
// generated file. Run:
//   npm run test:css-interface
import assert from 'node:assert/strict'
import fs from 'node:fs'
import path from 'node:path'
import url from 'node:url'
import ts from 'typescript'

const here = path.dirname(url.fileURLToPath(import.meta.url))
const src = fs.readFileSync(path.join(here, 'dui.ts'), 'utf8')
const mod = await import('data:text/javascript;base64,'
  + Buffer.from(ts.transpileModule(src, {
    compilerOptions: {
      module: ts.ModuleKind.ESNext, target: ts.ScriptTarget.ES2020
    }
  }).outputText).toString('base64'))
const { DUI_ATTR, DUI_VIEW, DUI_SECTION, DUI_CONTROL, DUI_FORM, DUI_SORT,
        DUI_CLASS, DUI_STYLESHEET_ID, DUI_CONTEXT_ATTRS } = mod
const fixture = JSON.parse(fs.readFileSync(
  path.join(here, '..', '..', 'tests', 'fixtures', 'css-interface.json'),
  'utf8'))

let passed = 0
function ok(name, fn) {
  fn()
  passed++
  console.log(`ok - ${name}`)
}
const values = table => Object.values(table)

ok('the fixture is version 1', () => {
  assert.equal(fixture.version, 1)
})

ok('every body attribute of the fixture is a constant, in order', () => {
  const names = fixture.bodyAttributes.map(e => e.name)
  assert.deepEqual(names, DUI_CONTEXT_ATTRS)
  for (const entry of fixture.bodyAttributes) {
    assert.equal(DUI_ATTR[entry.const], entry.name)
  }
})
ok('the view and section values are the fixture\'s', () => {
  assert.deepEqual(values(DUI_VIEW),
    fixture.bodyAttributes.find(e => e.name === DUI_ATTR.view).values)
  assert.deepEqual(values(DUI_SECTION),
    fixture.bodyAttributes.find(e => e.name === DUI_ATTR.section).values)
})
ok('every structural attribute of the fixture is a constant', () => {
  for (const entry of fixture.structuralAttributes) {
    assert.ok(DUI_ATTR[entry.const] === entry.name, entry.name)
    if (entry.constTable) {
      assert.deepEqual(values(mod[entry.constTable]).sort(),
        [...entry.values].sort(), entry.constTable)
    }
  }
})
ok('every class of the fixture is a constant, and no constant is missing',
  () => {
    const names = fixture.classes.map(e => e.name)
    assert.deepEqual(values(DUI_CLASS).sort(), [...names].sort())
    for (const entry of fixture.classes) {
      assert.equal(DUI_CLASS[entry.const], entry.name)
    }
  })
ok('the control values are unique and the stylesheet id is the fixture\'s',
  () => {
    const controls = values(DUI_CONTROL)
    assert.equal(new Set(controls).size, controls.length)
    assert.equal(DUI_STYLESHEET_ID, fixture.stylesheetId)
    assert.deepEqual(values(DUI_SORT).sort(),
      [...fixture.structuralAttributes
        .find(e => e.name === DUI_ATTR.sort).values].sort())
  })
ok('no constant spells a name the fixture lacks', () => {
  const known = new Set([
    ...fixture.bodyAttributes.flatMap(e => [e.name, ...e.values]),
    ...fixture.structuralAttributes.flatMap(e => [e.name, ...e.values]),
    ...fixture.classes.map(e => e.name), fixture.stylesheetId])
  const literals = [...src.matchAll(/'([^']+)'/g)].map(m => m[1])
    .filter(text => text.startsWith('data-dui-') || text.startsWith('dui-'))
  for (const literal of literals) assert.ok(known.has(literal), literal)
})

// ---- every constant is rendered by a source other than dui.ts ----
const sources = fs.readdirSync(here)
  .filter(name => /\.tsx?$/.test(name) && name !== 'dui.ts')
  .map(name => fs.readFileSync(path.join(here, name), 'utf8'))
  .join('\n')
const used = token => sources.includes(token)
ok('every class constant is used by a component', () => {
  for (const entry of fixture.classes) {
    assert.ok(used(`DUI_CLASS.${entry.const}`), entry.name)
  }
})
ok('every generated action is rendered where the action is', () => {
  for (const value of values(DUI_CONTROL)) {
    const camel = value.replace(/-([a-z])/g, (_, c) => c.toUpperCase())
    assert.ok(used(`DUI_CONTROL.${camel}`), value)
  }
})
ok('the body attributes are written by the classifier or the app', () => {
  for (const entry of fixture.bodyAttributes) {
    assert.ok(used(`DUI_ATTR.${entry.const}`), entry.name)
  }
})
ok('the structural attributes are rendered', () => {
  for (const entry of fixture.structuralAttributes) {
    assert.ok(used(`DUI_ATTR.${entry.const}`) || used(`${entry.name}=`),
      entry.name)
  }
})

console.log(`\n${passed} tests passed`)
