// DateTimePicker.tsx markup tests — a server render, no DOM. The
// house has no component-test harness, and react-dom/server is
// already a dependency, so these load the component the way a
// bundle would (a TypeScript transpile) under a require shim for
// its imports and render it to static markup. They pin what a
// node test can: the closed trigger (its value, no panel), and
// the panel's anatomy as it opens — a Date box, a month grid of
// day buttons, Hour / Minute / Second boxes on a twelve-hour
// clock with AM / PM, and a Clear / Cancel / OK footer, with no
// native date control anywhere. The draft rules are dateTime.ts's
// and dateTime.test.mjs covers them. The listeners, the typing and
// the focus handling need a real browser.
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
const { openingDraft } = dateTime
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
// The committed value reads in the user's Timestamp Format — the
// default until a settings read says otherwise — while the panel's
// boxes (below) stay in the wire's own terms.
const closed = render(DateTimePicker, {
  value: '2026-08-29T15:53:37', onChange: noop, label: 'Starts At'
})
ok('closed: the trigger shows the committed value in the default '
  + 'Timestamp Format', () => {
  assert.match(closed, /2026-08-29 3:53 PM/)
  assert.doesNotMatch(closed, /2026-08-29T15:53:37/)
})
ok('closed: no panel and no native input until opened', () => {
  assert.doesNotMatch(closed, /datetime-local/)
  assert.doesNotMatch(closed, /role="dialog"/)
  assert.match(closed, /aria-expanded="false"/)
  assert.match(closed, /aria-haspopup="dialog"/)
})
ok('closed: the trigger is named for its field, "not set" when empty', () => {
  assert.match(closed, /aria-label="Starts At: 2026-08-29 3:53 PM"/)
  const empty = render(DateTimePicker, {
    value: null, onChange: noop, label: 'Starts At'
  })
  assert.match(empty, /aria-label="Starts At: not set"/)
})
ok('closed: the 24-hour Timestamp Format shows the committed wire value '
  + 'verbatim, and null restores the default', () => {
  try {
    assert.equal(
      dateTime.setTimestampFormat(dateTime.FORMAT_24_HOUR), true)
    const iso = render(DateTimePicker, {
      value: '2026-08-29T15:53:37', onChange: noop, label: 'Starts At'
    })
    assert.match(iso, /2026-08-29T15:53:37/)
    assert.match(iso, /aria-label="Starts At: 2026-08-29T15:53:37"/)
    assert.doesNotMatch(iso, /3:53 PM/)
  } finally {
    // The default again, for this block's last check and the blocks
    // after it.
    dateTime.setTimestampFormat(null)
  }
  assert.equal(dateTime.getTimestampFormat(),
    dateTime.DEFAULT_TIMESTAMP_FORMAT)
  const back = render(DateTimePicker, {
    value: '2026-08-29T15:53:37', onChange: noop, label: 'Starts At'
  })
  assert.match(back, /2026-08-29 3:53 PM/)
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
// The clock as the panel "opened": four minutes and five seconds
// past three in the afternoon, so that what the boxes make of it
// can be pinned. Its date stands in for "today" in the tests that
// pass it unchanged; the tests of an unset field put the real
// today there (see `unset` below).
const props = {
  label: 'Starts At — date and time',
  draft: '2026-08-29T15:53',
  now: { date: '2026-08-29', hour: '15', minute: '04', second: '05' },
  onDraft: noop, onOk: noop, onCancel: noop
}
const panel = render(DateTimePanel, { ...props, clearable: true })
const count = (html, re) => (html.match(re) || []).length
const box = (name, value) =>
  new RegExp(`<span>${name}</span><input[^>]*value="${value}"`)
// A pressed button among the grid's days — AM / PM are pressed
// buttons too.
const pressedDays = html =>
  count(html, /class="dt-day[^"]*"[^>]*aria-pressed="true"/g)
// The opening markup of a time box, up to its value.
const boxOpen = (unit, name) =>
  `<label class="dt-unit"><span>${name}</span><input class="dt-unit" ` +
  `type="text" data-unit="${unit}" inputMode="numeric" maxLength="2"`

ok('open: a named dialog, and no native date control in it', () => {
  assert.match(panel, /role="dialog"/)
  assert.match(panel, /aria-label="Starts At — date and time"/)
  assert.doesNotMatch(panel, /datetime-local|type="date"|type="time"/)
})
ok('open: a labelled Date box holding the draft\'s date', () => {
  assert.match(panel, /<label class="dt-row"><span>Date<\/span><input/)
  assert.match(panel, /placeholder="YYYY-MM-DD"/)
  assert.match(panel, /class="dt-date"[^>]*value="2026-08-29"/)
})
ok('open: a month grid on the draft\'s month, every day of it a button', () => {
  assert.match(panel,
    /<span class="dt-cal-title" aria-live="polite">August 2026<\/span>/)
  assert.equal(count(panel, /aria-label="August \d+, 2026"/g), 31)
  // A Saturday start and 31 days: six cells before, five after —
  // each a neighbour's day: dimmed (aria-disabled, so that a press
  // on it still reaches the page) and no tab stop, and none of the
  // month's own days are.
  const greyed = new RegExp(
    '<button type="button" class="dt-day" aria-disabled="true" ' +
    'tabindex="-1" aria-label="', 'g')
  assert.equal(count(panel, greyed), 11)
  assert.equal(count(panel, /aria-disabled/g), 11)
  assert.doesNotMatch(panel, / disabled=""/)
  assert.match(panel, /<th scope="col" abbr="Sunday">Su<\/th>/)
  assert.match(panel, /<th scope="col" abbr="Saturday">Sa<\/th>/)
})
ok('open: the picked day is marked, and it is the grid\'s one tab stop', () => {
  const picked = new RegExp(
    'class="dt-day dt-day-selected" tabindex="0" data-date="2026-08-29" ' +
    'aria-label="August 29, 2026" aria-pressed="true"')
  assert.match(panel, picked)
  assert.equal(count(panel, /tabindex="0"/g), 1)
  assert.equal(pressedDays(panel), 1)
  // Every day of the month shown carries its date for the arrow
  // keys to pick; a neighbour's day carries none.
  assert.equal(count(panel, /data-date="2026-08-\d\d"/g), 31)
  assert.equal(count(panel, /data-date="2026-0[79]-\d\d"/g), 0)
})
ok('open: month and year navigation, each button named', () => {
  for (const name of ['Previous year', 'Previous month', 'Next month',
    'Next year']) {
    assert.match(panel, new RegExp(`aria-label="${name}"`))
  }
})
ok('open: Hour, Minute and Second boxes on a twelve-hour clock, '
  + 'holding the draft\'s time', () => {
  assert.match(panel, /role="group" aria-label="Time"/)
  assert.match(panel, /<span class="dt-time-title">Time<\/span>/)
  // 15:53 on the wire is 3:53 on the clock.
  for (const [unit, name, value] of [
    ['hour', 'Hour', '03'], ['minute', 'Minute', '53'],
    ['second', 'Second', '00']
  ]) {
    const shown = new RegExp(`${boxOpen(unit, name)}[^>]*value="${value}"`)
    assert.match(panel, shown)
  }
  assert.doesNotMatch(panel, /24-hour/)
})
ok('open: AM / PM, two buttons after the boxes, '
  + 'the half of the day in force pressed', () => {
  const meridiem = new RegExp(
    '<div class="dt-meridiem" role="group" aria-label="AM or PM">' +
    '<button type="button" class="dt-am" aria-pressed="false">AM</button>' +
    '<button type="button" class="dt-pm" aria-pressed="true">PM</button>' +
    '</div>')
  assert.match(panel, meridiem)
  // Inside the Time group, after the Second box, before the footer.
  const at = sel => panel.indexOf(sel)
  assert.ok(at('aria-label="Time"') < at('data-unit="second"')
    && at('data-unit="second"') < at('class="dt-meridiem"')
    && at('class="dt-meridiem"') < at('class="dt-footer"'),
  'Time group, Second box, AM / PM, footer')
})
ok('open: midnight and noon both show 12, '
  + 'the morning and the afternoon told apart', () => {
  const halves = [
    ['2026-08-29T00:00', '12', 'true', 'false'],
    ['2026-08-29T12:00', '12', 'false', 'true'],
    ['2026-08-29T01:05', '01', 'true', 'false'],
    ['2026-08-29T13:05', '01', 'false', 'true'],
    ['2026-08-29T11:05', '11', 'true', 'false'],
    ['2026-08-29T23:05', '11', 'false', 'true']
  ]
  for (const [draft, hour, am, pm] of halves) {
    const shown = render(DateTimePanel, { ...props, draft, clearable: true })
    assert.match(shown, box('Hour', hour), draft)
    assert.match(shown, new RegExp(`class="dt-am" aria-pressed="${am}"`),
      draft)
    assert.match(shown, new RegExp(`class="dt-pm" aria-pressed="${pm}"`),
      draft)
  }
})
ok('open: a footer of Clear, Cancel and OK, in that order, '
  + 'all type=button', () => {
  const clear = panel.indexOf('>Clear</button>')
  const cancel = panel.indexOf('>Cancel</button>')
  const okButton = panel.indexOf('>OK</button>')
  assert.notEqual(clear, -1, 'a Clear button')
  assert.notEqual(cancel, -1, 'a Cancel button')
  assert.notEqual(okButton, -1, 'an OK button')
  assert.ok(clear < cancel && cancel < okButton, 'Clear, Cancel, OK')
  assert.match(panel,
    /<button type="button" class="dt-clear">Clear<\/button>/)
  assert.match(panel, /<button type="button">Cancel<\/button>/)
  assert.match(panel, /<button type="button">OK<\/button>/)
})
ok('open: no Clear where the field must have a value', () => {
  const strict = render(DateTimePanel, { ...props, clearable: false })
  assert.doesNotMatch(strict, />Clear</)
  assert.match(strict, />Cancel<\/button>/)
  assert.match(strict, />OK<\/button>/)
})
ok('open: a draft with seconds shows them', () => {
  const seconds = render(DateTimePanel,
    { ...props, draft: '2026-08-29T15:53:37' })
  assert.match(seconds, /<span>Second<\/span><input[^>]*value="37"/)
})
// Today's date, as the value writes it. An unset field opens
// filled with it (openingDraft: the draft the wrapper hands the
// panel), so these renders depend on the day of the run.
const today = (() => {
  const n = new Date()
  const p = x => String(x).padStart(2, '0')
  return `${n.getFullYear()}-${p(n.getMonth() + 1)}-${p(n.getDate())}`
})()
const clock = { ...props.now, date: today }
const unset = {
  ...props, now: clock, draft: openingDraft(null, clock)
}

ok('open: an unset field is filled in — today\'s date, the clock\'s '
  + 'time — with Clear and OK live', () => {
  const filled = render(DateTimePanel, { ...unset, clearable: true })
  assert.match(filled, new RegExp(`class="dt-date"[^>]*value="${today}"`))
  // The clock as the panel opened: 15:04:05 on the wire is
  // 3:04:05 PM on the clock.
  assert.match(filled, box('Hour', '03'))
  assert.match(filled, box('Minute', '04'))
  assert.match(filled, box('Second', '05'))
  assert.match(filled, /class="dt-am" aria-pressed="false"/)
  assert.match(filled, /class="dt-pm" aria-pressed="true"/)
  // There is a date, so there is something to clear and something
  // for OK to apply: neither is greyed (and nothing is disabled).
  assert.match(filled,
    /<button type="button" class="dt-clear">Clear<\/button>/)
  assert.match(filled, /<button type="button">OK<\/button>/)
  assert.doesNotMatch(filled, / disabled=""/)
})
ok('open: filled in, today is the picked day — filled and outlined, '
  + 'and the grid\'s one tab stop — on today\'s month', () => {
  const filled = render(DateTimePanel, { ...unset, clearable: true })
  assert.equal(count(filled,
    /class="dt-day dt-day-today dt-day-selected" tabindex="0" /g), 1)
  assert.equal(pressedDays(filled), 1)
  assert.equal(count(filled, /tabindex="0"/g), 1)
  const now = new Date()
  const months = ['January', 'February', 'March', 'April', 'May', 'June',
    'July', 'August', 'September', 'October', 'November', 'December']
  const month = months[now.getMonth()]
  assert.match(filled,
    new RegExp(`aria-live="polite">${month} ${now.getFullYear()}<`))
})
ok('open: an unset field that must have a value is filled the same '
  + 'way — no Clear, OK live', () => {
  const strict = render(DateTimePanel, { ...unset, clearable: false })
  assert.match(strict, new RegExp(`class="dt-date"[^>]*value="${today}"`))
  assert.match(strict, box('Hour', '03'))
  assert.doesNotMatch(strict, />Clear</)
  assert.match(strict, /<button type="button">OK<\/button>/)
})

console.log(`\n${passed} tests passed`)
