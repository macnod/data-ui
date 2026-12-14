// DateTimePicker.tsx markup tests — a server render, no DOM. The
// house has no component-test harness, and react-dom/server is
// already a dependency, so these load the component the way a
// bundle would (a TypeScript transpile) under a require shim for
// its two imports and render it to static markup. They pin what a
// node test can: the closed trigger (its value, no panel), and the
// panel's anatomy — the native datetime-local input at step=1
// over a Cancel / OK footer. The draft rules are dateTime.ts's and
// dateTime.test.mjs covers them (dismissCommit). The listeners and
// focus handling need a real browser.
// Run: npm run test:date-time-picker
import assert from 'node:assert/strict'
import fs from 'node:fs'
import path from 'node:path'
import url from 'node:url'
import { createRequire } from 'node:module'
import ts from 'typescript'

const here = path.dirname(url.fileURLToPath(import.meta.url))
const require = createRequire(import.meta.url)
const React = require('react')
const { renderToStaticMarkup } = require('react-dom/server')

// Transpile to CommonJS and evaluate under a require shim, so the
// component's react and react/jsx-runtime resolve to the instances
// react-dom/server uses, and ./dateTime to its own transpiled
// module.
function load(file, shim) {
  const out = ts.transpileModule(
    fs.readFileSync(path.join(here, file), 'utf8'),
    { compilerOptions: {
        module: ts.ModuleKind.CommonJS,
        target: ts.ScriptTarget.ES2020,
        jsx: ts.JsxEmit.ReactJSX
      } }
  ).outputText
  const mod = { exports: {} }
  new Function('require', 'module', 'exports', out)(
    shim, mod, mod.exports)
  return mod.exports
}
const dateTime = load('dateTime.ts', require)
const picker = load('DateTimePicker.tsx',
  id => id === './dateTime' ? dateTime : require(id))

// CommonJS output without esModuleInterop: the default export
// sits under .default, the named one at the top level.
const DateTimePicker = picker.default
const { DateTimePanel } = picker
const noop = () => {}
const render = (component, props) =>
  renderToStaticMarkup(React.createElement(component, props))

let passed = 0
function ok(name, fn) {
  fn()
  passed++
  console.log(`ok - ${name}`)
}

// ---- closed: the trigger ----
const closed = render(DateTimePicker, {
  value: '2026-08-29T15:53:37', onChange: noop, label: 'Starts At'
})
ok('closed: the trigger shows the committed wire value verbatim', () => {
  assert.match(closed, /2026-08-29T15:53:37/)
})
ok('closed: no panel and no native input until opened', () => {
  assert.doesNotMatch(closed, /datetime-local/)
  assert.doesNotMatch(closed, /role="dialog"/)
  assert.match(closed, /aria-expanded="false"/)
  assert.match(closed, /aria-haspopup="dialog"/)
})
ok('closed: the trigger is named for its field, "not set" when empty', () => {
  assert.match(closed, /aria-label="Starts At: 2026-08-29T15:53:37"/)
  const empty = render(DateTimePicker, {
    value: null, onChange: noop, label: 'Starts At'
  })
  assert.match(empty, /aria-label="Starts At: not set"/)
})
ok('closed: null, [], undefined and "" read as unset, never "null"', () => {
  for (const unset of [null, [], undefined, '']) {
    const html = render(DateTimePicker, {
      value: unset, onChange: noop, label: 'Starts At'
    })
    const shown = JSON.stringify(unset)
    assert.match(html, /Pick a date and time…/,
      `placeholder for ${shown}`)
    assert.doesNotMatch(html, /null/,
      `no "null" text for ${shown}`)
  }
})

// ---- open: the panel ----
const panel = render(DateTimePanel, {
  label: 'Starts At — date and time',
  draft: '2026-08-29T15:53',
  onDraft: noop, onOk: noop, onCancel: noop
})
ok('open: a named dialog over the datetime-local input, step=1', () => {
  assert.match(panel, /role="dialog"/)
  assert.match(panel, /aria-label="Starts At — date and time"/)
  assert.match(panel, /<input type="datetime-local" step="1"/)
  assert.match(panel, /value="2026-08-29T15:53"/)
})
ok('open: a Cancel / OK footer, in that order, both type=button', () => {
  const cancel = panel.indexOf('>Cancel</button>')
  const okButton = panel.indexOf('>OK</button>')
  assert.notEqual(cancel, -1, 'a Cancel button')
  assert.notEqual(okButton, -1, 'an OK button')
  assert.ok(cancel < okButton, 'Cancel before OK')
  assert.match(panel, /<button type="button">Cancel<\/button>/)
  assert.match(panel, /<button type="button">OK<\/button>/)
})
ok('open: an emptied draft renders an empty input for OK to clear', () => {
  const cleared = render(DateTimePanel, {
    label: 'Starts At — date and time',
    draft: '',
    onDraft: noop, onOk: noop, onCancel: noop
  })
  assert.match(cleared, /<input type="datetime-local" step="1"/)
  assert.match(cleared, /value=""/)
})

console.log(`\n${passed} tests passed`)
