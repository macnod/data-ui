// Static markup checks for DateRangePicker. Interaction, focus return,
// and outside-dismiss behavior need a real browser; this pins the v1
// anatomy without adding a component-test harness.
import assert from 'node:assert/strict'
import fs from 'node:fs'
import path from 'node:path'
import url from 'node:url'
import ts from 'typescript'
import { createRequire } from 'node:module'

const here = path.dirname(url.fileURLToPath(import.meta.url))
const require = createRequire(import.meta.url)
const React = require('react')
const { renderToStaticMarkup } = require('react-dom/server')

function load(file, shim) {
  const out = ts.transpileModule(
    fs.readFileSync(path.join(here, file), 'utf8'), {
      compilerOptions: {
        module: ts.ModuleKind.CommonJS,
        target: ts.ScriptTarget.ES2020,
        jsx: ts.JsxEmit.ReactJSX
      }
    }).outputText
  const mod = { exports: {} }
  new Function('require', 'module', 'exports', out)(
    shim, mod, mod.exports)
  return mod.exports
}
const dateTime = load('dateTime.ts', require)
const picker = load('DateRangePicker.tsx',
  id => id === './dateTime' ? dateTime : require(id))
const DateRangePicker = picker.default
const noop = () => {}
const render = props => renderToStaticMarkup(
  React.createElement(DateRangePicker, {
    label: 'Starts At', value: null, open: false,
    onOpenChange: noop, onApply: noop, ...props
  }))

let passed = 0
function ok(name, fn) {
  fn()
  passed++
  console.log(`ok - ${name}`)
}

ok('closed: one icon trigger, named for the field, with no panel', () => {
  const html = render({})
  assert.match(html, /📅/)
  assert.match(html, /aria-label="Filter by Starts At"/)
  assert.match(html, /aria-expanded="false"/)
  assert.match(html, /aria-haspopup="dialog"/)
  assert.doesNotMatch(html, /role="dialog"/)
  assert.doesNotMatch(html, /Today|From|Last 7 days/)
})

ok('open: seven presets and two typed boxes, with no grid or footer', () => {
  const html = render({
    open: true,
    value: { from: '2026-12-01', to: '2026-12-31' }
  })
  assert.match(html, /role="dialog"/)
  assert.match(html, /aria-label="Starts At date range"/)
  for (const label of [
    'Today', 'This week', 'Next 7 days', 'Last 7 days', 'Last 30 days',
    'This month', 'Last month'
  ]) assert.match(html, new RegExp(`>${label}<`))
  assert.match(html, /aria-label="Starts At From"[^>]*value="2026-12-01"/)
  assert.match(html, /aria-label="Starts At To"[^>]*value="2026-12-31"/)
  assert.match(html, /aria-label="Close"/)
  assert.doesNotMatch(html, /dt-cal|type="date"|>OK<|>Cancel<|>Clear</)
})

ok('open: an active preset shows its computed dates as display values', () => {
  const html = render({
    open: true, today: '2026-12-30', value: { preset: 'last-7-days' }
  })
  assert.match(html, /aria-label="Starts At From"[^>]*value="2026-12-24"/)
  assert.match(html, /aria-label="Starts At To"[^>]*value="2026-12-30"/)
  assert.match(html, /class="chip chip-active"[^>]*>Last 7 days</)
})

ok('open: no active range leaves both boxes blank', () => {
  const html = render({ open: true })
  assert.match(html, /aria-label="Starts At From"[^>]*value=""/)
  assert.match(html, /aria-label="Starts At To"[^>]*value=""/)
})

console.log(`\n${passed} tests passed`)
