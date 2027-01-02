// Dependency-free siteStylesheet.ts tests: transpile the TS source
// with the installed typescript package, import through a CommonJS
// shim (the module imports ./dui), and run assertions with
// node:assert/strict against a minimal fake document. Leaves no
// generated file. Run:
//   npm run test:site-stylesheet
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
const dui = await import('data:text/javascript;base64,'
  + Buffer.from(compile('dui.ts', ts.ModuleKind.ESNext))
    .toString('base64'))
function loadCjs(file, shim) {
  const mod = { exports: {} }
  new Function('require', 'module', 'exports',
    compile(file, ts.ModuleKind.CommonJS))(shim, mod, mod.exports)
  return mod.exports
}
const { parseNostyle, readNostyle, applySiteStylesheet,
        removeSiteStylesheet, NOSTYLE_PARAM, NOSTYLE_STORAGE_KEY }
  = loadCjs('siteStylesheet.ts', id => id === './dui' ? dui : require(id))
const { DUI_STYLESHEET_ID } = dui

let passed = 0
function ok(name, fn) {
  fn()
  passed++
  console.log(`ok - ${name}`)
}

// ---- the query switch ----
ok('parseNostyle: nostyle=1 is on, nostyle=0 is off', () => {
  assert.equal(parseNostyle('?nostyle=1'), true)
  assert.equal(parseNostyle('?nostyle=0'), false)
})
ok('parseNostyle: found among other parameters, by exact name', () => {
  assert.equal(parseNostyle('?type=examples&nostyle=1&page=2'), true)
  assert.equal(parseNostyle('?aNostyle=1'), null)
  assert.equal(parseNostyle('?nostylex=1'), null)
})
ok('parseNostyle: only the query before the # is read', () => {
  assert.equal(parseNostyle('?nostyle=1#/app?nostyle=0'), true)
  assert.equal(parseNostyle('?x=1#/app?nostyle=1'), null)
  assert.equal(parseNostyle('#/app?nostyle=1'), null)
})
ok('parseNostyle: any other value, an empty value and no switch are null',
  () => {
    assert.equal(parseNostyle('?nostyle=yes'), null)
    assert.equal(parseNostyle('?nostyle='), null)
    assert.equal(parseNostyle('?nostyle'), null)
    assert.equal(parseNostyle(''), null)
    assert.equal(parseNostyle('?type=examples'), null)
  })

// ---- the first read ----
function storage(initial = {}) {
  const data = new Map(Object.entries(initial))
  return {
    data,
    getItem: key => data.has(key) ? data.get(key) : null,
    setItem: (key, value) => { data.set(key, value) }
  }
}
ok('readNostyle: an explicit switch wins and is remembered for the tab',
  () => {
    const s = storage({ [NOSTYLE_STORAGE_KEY]: '0' })
    assert.equal(readNostyle('?nostyle=1', s), true)
    assert.equal(s.data.get(NOSTYLE_STORAGE_KEY), '1')
    assert.equal(readNostyle('?nostyle=0', s), false)
    assert.equal(s.data.get(NOSTYLE_STORAGE_KEY), '0')
  })
ok('readNostyle: without a switch the tab\'s remembered value decides',
  () => {
    assert.equal(readNostyle('', storage({ [NOSTYLE_STORAGE_KEY]: '1' })),
      true)
    assert.equal(readNostyle('', storage({ [NOSTYLE_STORAGE_KEY]: '0' })),
      false)
    assert.equal(readNostyle('', storage()), false)
    assert.equal(readNostyle('?type=examples', storage()), false)
  })
ok('readNostyle: no storage, or one that throws, never decides', () => {
  assert.equal(readNostyle('?nostyle=1', null), true)
  assert.equal(readNostyle('', null), false)
  const broken = {
    getItem() { throw new Error('blocked') },
    setItem() { throw new Error('blocked') }
  }
  assert.equal(readNostyle('?nostyle=1', broken), true)
  assert.equal(readNostyle('', broken), false)
})
ok('readNostyle: persistence — a tab that asked once stays off across reloads',
  () => {
    const s = storage()
    assert.equal(readNostyle('/?nostyle=1', s), true)
    // the hash navigations of a session, and a reload: no query
    assert.equal(readNostyle('', s), true)
    assert.equal(readNostyle('', s), true)
    assert.equal(readNostyle('/?nostyle=0', s), false)
    assert.equal(readNostyle('', s), false)
  })

// ---- installing ----
function doc() {
  const elements = []
  const head = { appended: [], appendChild(node) { this.appended.push(node) } }
  return {
    elements, head,
    createElement(tag) {
      const el = { tag, id: '', textContent: '', writes: [],
        removed: false,
        remove() { this.removed = true; elements.splice(elements.indexOf(this), 1) }
      }
      Object.defineProperty(el, 'innerHTML', {
        set() { throw new Error('never parsed as markup') }
      })
      elements.push(el)
      return el
    },
    getElementById(id) {
      return elements.find(el => el.id === id) ?? null
    }
  }
}
ok('applySiteStylesheet: installs one style element, last in head, by textContent',
  () => {
    const d = doc()
    assert.equal(applySiteStylesheet('a { color: red }', d), 'installed')
    const el = d.getElementById(DUI_STYLESHEET_ID)
    assert.equal(el, d.elements[0])
    assert.equal(el.tag, 'style')
    assert.equal(el.textContent, 'a { color: red }')
    assert.deepEqual(d.head.appended, [el])
  })
ok('applySiteStylesheet: a change replaces the text of the element already there',
  () => {
    const d = doc()
    applySiteStylesheet('a { color: red }', d)
    const el = d.getElementById(DUI_STYLESHEET_ID)
    assert.equal(applySiteStylesheet('a { color: blue }', d), 'replaced')
    assert.equal(d.elements.length, 1, 'still one element')
    assert.equal(d.getElementById(DUI_STYLESHEET_ID), el)
    assert.equal(el.textContent, 'a { color: blue }')
    assert.equal(d.head.appended.length, 1, 'nothing appended again')
  })
ok('applySiteStylesheet: the same CSS writes nothing', () => {
  const d = doc()
  applySiteStylesheet('a { color: red }', d)
  const el = d.getElementById(DUI_STYLESHEET_ID)
  assert.equal(applySiteStylesheet('a { color: red }', d), 'replaced')
  assert.equal(el.textContent, 'a { color: red }')
})
ok('applySiteStylesheet: null or blank CSS removes the element', () => {
  for (const blank of [null, undefined, '', '   ', '\n\t']) {
    const d = doc()
    applySiteStylesheet('a { color: red }', d)
    const el = d.getElementById(DUI_STYLESHEET_ID)
    assert.equal(applySiteStylesheet(blank, d), 'removed', String(blank))
    assert.equal(el.removed, true)
    assert.equal(d.getElementById(DUI_STYLESHEET_ID), null)
  }
})
ok('applySiteStylesheet: nothing to remove is "none"', () => {
  assert.equal(applySiteStylesheet(null, doc()), 'none')
  assert.equal(removeSiteStylesheet(doc()), 'none')
})
ok('removeSiteStylesheet: takes the element out whatever the CSS was', () => {
  const d = doc()
  applySiteStylesheet('* { display: none }', d)
  assert.equal(removeSiteStylesheet(d), 'removed')
  assert.equal(d.getElementById(DUI_STYLESHEET_ID), null)
  assert.equal(d.elements.length, 0)
})
ok('applySiteStylesheet: a clear after a save is one element, never two', () => {
  const d = doc()
  applySiteStylesheet('a { color: red }', d)
  applySiteStylesheet('b { color: blue }', d)
  applySiteStylesheet(null, d)
  applySiteStylesheet('c { color: green }', d)
  assert.equal(d.elements.length, 1)
  assert.equal(d.getElementById(DUI_STYLESHEET_ID).textContent,
    'c { color: green }')
})
ok('applySiteStylesheet: CSS that looks like markup stays text', () => {
  const d = doc()
  const css = 'a::before { content: "x" } </style><script>alert(1)</script>'
  applySiteStylesheet(css, d)
  assert.equal(d.getElementById(DUI_STYLESHEET_ID).textContent, css)
  assert.equal(d.elements.length, 1)
})

console.log(`\n${passed} tests passed`)
