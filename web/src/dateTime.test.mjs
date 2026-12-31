// Dependency-free dateTime.ts tests — same transpile + data-URL
// import pattern as columns.test.mjs (this host's Node 22 lacks
// native TS stripping). Run: npm run test:date-time
import assert from 'node:assert/strict'
import fs from 'node:fs'
import path from 'node:path'
import url from 'node:url'
import ts from 'typescript'

const here = path.dirname(url.fileURLToPath(import.meta.url))
const src = fs.readFileSync(
  path.join(here, 'dateTime.ts'), 'utf8')
const out = ts.transpileModule(src, {
  compilerOptions: {
    module: ts.ModuleKind.ESNext,
    target: ts.ScriptTarget.ES2020
  }
}).outputText
const mod = await import(
  'data:text/javascript;base64,'
  + Buffer.from(out).toString('base64'))
const {
  toWireDateTime, toPickerValue, dismissCommit,
  pickerParts, pickerDraft, openingDraft, parsePickerDate, parsePickerUnit,
  readPickerText,
  parseClockHour, clockHour, wireHour, isPm, stepClockHour, nowParts,
  daysInMonth, firstWeekday, monthGrid, shiftMonth, todayDate,
  FORMAT_12_HOUR, FORMAT_24_HOUR, DEFAULT_TIMESTAMP_FORMAT,
  normalizeTimestampFormat, formatTimestamp, getTimestampFormat,
  setTimestampFormat, onTimestampFormatChange
} = mod

let passed = 0
function ok(name, fn) {
  fn()
  passed++
  console.log(`ok - ${name}`)
}

const wireShape = /^\d{4}-\d{2}-\d{2}T\d{2}:\d{2}:\d{2}$/

// ---- toWireDateTime ----
ok('toWireDateTime: pads minute-only value with :00', () => {
  assert.equal(
    toWireDateTime('2026-08-29T15:53'),
    '2026-08-29T15:53:00')
})
ok('toWireDateTime: passes non-zero seconds through unchanged', () => {
  assert.equal(
    toWireDateTime('2026-08-29T15:53:12'),
    '2026-08-29T15:53:12')
})
ok('toWireDateTime: passes explicit :00 seconds through unchanged', () => {
  assert.equal(
    toWireDateTime('2026-08-29T15:53:00'),
    '2026-08-29T15:53:00')
})
ok('toWireDateTime: leaves empty string blank', () => {
  assert.equal(toWireDateTime(''), '')
})
ok('toWireDateTime: pads year-1 minute-only value', () => {
  assert.equal(
    toWireDateTime('0001-01-01T00:00'),
    '0001-01-01T00:00:00')
})
ok('toWireDateTime: every non-empty picker input matches backend wire shape', () => {
  const inputs = [
    '2026-08-29T15:53',
    '2026-08-29T15:53:00',
    '2026-08-29T15:53:12',
    '2026-01-01T00:00',
    '2026-12-31T23:59:59',
    '0001-01-01T00:00'
  ]
  for (const input of inputs) {
    const wire = toWireDateTime(input)
    assert.match(wire, wireShape, `expected wire shape for ${input}, got ${wire}`)
  }
})

// ---- toPickerValue ----
ok('toPickerValue: drops trailing :00 seconds', () => {
  assert.equal(
    toPickerValue('2026-08-29T15:53:00'),
    '2026-08-29T15:53')
})
ok('toPickerValue: keeps non-zero seconds', () => {
  assert.equal(
    toPickerValue('2026-08-29T15:53:12'),
    '2026-08-29T15:53:12')
})
ok('toPickerValue: returns empty string for non-string or blank values', () => {
  assert.equal(toPickerValue(null), '')
  assert.equal(toPickerValue([]), '')
  assert.equal(toPickerValue(undefined), '')
  assert.equal(toPickerValue(''), '')
})

// ---- round trip ----
ok('round trip: zero-seconds wire value round-trips identically', () => {
  const w = '2026-08-29T15:53:00'
  assert.equal(toWireDateTime(toPickerValue(w)), w)
})
ok('round trip: non-zero-seconds wire value round-trips identically', () => {
  const w = '2026-08-29T15:53:37'
  assert.equal(toWireDateTime(toPickerValue(w)), w)
})

// ---- dismissCommit ----
// A dismiss (outside click, the trigger again, a Tab out) keeps
// what was EDITED, padded to the wire shape ...
ok('dismissCommit: an edited pick commits, padded to the wire shape', () => {
  assert.equal(
    dismissCommit('2026-08-29T15:53', '2026-08-28T10:00:00', true),
    '2026-08-29T15:53:00')
})
ok('dismissCommit: an edited pick with seconds commits unchanged', () => {
  assert.equal(
    dismissCommit('2026-08-29T15:53:37', '', true),
    '2026-08-29T15:53:37')
})
// ... and over a non-string standing value (null is the wire's
// empty; a bare nil arrives as []).
ok('dismissCommit: an edited pick over null / [] / undefined commits', () => {
  for (const empty of [null, [], undefined]) {
    assert.equal(
      dismissCommit('2026-08-29T15:53', empty, true),
      '2026-08-29T15:53:00',
      `expected a commit over ${JSON.stringify(empty)}`)
  }
})
// A draft equal to the standing value is no change: the Edit diff
// must not send it.
ok('dismissCommit: a draft equal to the standing value is no change', () => {
  assert.equal(
    dismissCommit('2026-08-29T15:53', '2026-08-29T15:53:00', true), null)
  assert.equal(
    dismissCommit('2026-08-29T15:53:37', '2026-08-29T15:53:37', true), null)
})
// An empty draft is OK's alone: the control reports a cleared
// field and a half-typed one the same way, so a dismiss never
// clears — whatever stood, edited or not.
ok('dismissCommit: an empty draft never clears the standing value', () => {
  for (const edited of [true, false]) {
    assert.equal(dismissCommit('', '2026-08-29T15:53:00', edited), null)
    assert.equal(dismissCommit('', '', edited), null)
    assert.equal(dismissCommit('', null, edited), null)
  }
})
// A panel only opened and looked at commits nothing. It matters
// since an unset field opens filled with today's date and the
// current time: to look, and click away, must not fill the field.
ok('dismissCommit: a panel that was not edited commits nothing — '
  + 'even filled with now, even over an unset field', () => {
  const filled = `${todayDate()}T09:37`
  assert.equal(dismissCommit(filled, '', false), null)
  assert.equal(dismissCommit(filled, null, false), null)
  assert.equal(dismissCommit(filled, [], false), null)
  assert.equal(dismissCommit(filled, '2026-08-28T10:00:00', false), null)
  // The same draft, once edited, is kept.
  assert.equal(dismissCommit(filled, '', true), `${todayDate()}T09:37:00`)
})
ok('dismissCommit: every commit matches the backend wire shape', () => {
  const inputs = [
    '2026-08-29T15:53',
    '2026-08-29T15:53:00',
    '2026-12-31T23:59:59',
    '0001-01-01T00:00'
  ]
  for (const input of inputs) {
    const wire = dismissCommit(input, '', true)
    assert.notEqual(wire, null, `expected a commit for ${input}`)
    assert.match(wire, wireShape,
      `expected wire shape for ${input}, got ${wire}`)
  }
})

// ---- the draft's parts ----
ok('pickerParts / pickerDraft: a draft with seconds round-trips', () => {
  const parts = pickerParts('2026-08-29T15:53:37')
  assert.deepEqual(parts,
    { date: '2026-08-29', hour: '15', minute: '53', second: '37' })
  assert.equal(pickerDraft(parts), '2026-08-29T15:53:37')
})
ok('pickerParts / pickerDraft: zero seconds round-trip to the shortest '
  + 'draft', () => {
  const parts = pickerParts('2026-08-29T15:53')
  assert.deepEqual(parts,
    { date: '2026-08-29', hour: '15', minute: '53', second: '00' })
  assert.equal(pickerDraft(parts), '2026-08-29T15:53')
})
ok('pickerParts / pickerDraft: an empty draft has no date, and midnight '
  + 'for its time', () => {
  const parts = pickerParts('')
  assert.deepEqual(parts,
    { date: '', hour: '00', minute: '00', second: '00' })
  assert.equal(pickerDraft(parts), '')
  // A time alone is no value: the date is what makes a draft.
  assert.equal(pickerDraft({ ...parts, hour: '09', minute: '30' }), '')
})
ok('pickerParts / pickerDraft: a pick made in the panel is a wire value '
  + 'once padded', () => {
  assert.equal(
    toWireDateTime(pickerDraft({ ...pickerParts(''), date: '2026-12-21' })),
    '2026-12-21T00:00:00')
  assert.equal(
    toWireDateTime(pickerDraft({
      ...pickerParts('2026-12-14T09:37'), date: '2026-12-21', hour: '14'
    })),
    '2026-12-21T14:37:00')
})

ok('openingDraft: a set field opens on its value, an unset one on the '
  + 'clock — filled in', () => {
  const clock = {
    date: '2026-12-20', hour: '15', minute: '04', second: '05'
  }
  assert.equal(openingDraft('2026-08-29T15:53:00', clock),
    '2026-08-29T15:53')
  assert.equal(openingDraft('2026-08-29T15:53:37', clock),
    '2026-08-29T15:53:37')
  assert.equal(openingDraft('2026-08-29T00:00:00', clock),
    '2026-08-29T00:00')
  for (const unset of ['', null, [], undefined]) {
    assert.equal(openingDraft(unset, clock), '2026-12-20T15:04:05',
      JSON.stringify(unset))
  }
  // Zero seconds on the clock go out in the shortest form, as any
  // draft's do, and pad again on the wire.
  assert.equal(openingDraft(null, { ...clock, second: '00' }),
    '2026-12-20T15:04')
  assert.equal(toWireDateTime(openingDraft(null, clock)),
    '2026-12-20T15:04:05')
  // The draft is one a panel works from like any other.
  assert.deepEqual(pickerParts(openingDraft(null, clock)), clock)
})

// ---- the boxes ----
ok('parsePickerDate: one digit or two per field, back in the padded '
  + 'shape', () => {
  assert.equal(parsePickerDate('2026-08-29'), '2026-08-29')
  assert.equal(parsePickerDate('2026-8-9'), '2026-08-09')
  assert.equal(parsePickerDate(' 2027-01-05 '), '2027-01-05')
  assert.equal(parsePickerDate('0001-01-01'), '0001-01-01')
  assert.equal(parsePickerDate('2024-02-29'), '2024-02-29')
})
ok('parsePickerDate: blank is empty; an impossible date or another '
  + 'format is null', () => {
  assert.equal(parsePickerDate(''), '')
  assert.equal(parsePickerDate('   '), '')
  for (const bad of [
    '2026-02-29', '2026-02-30', '1900-02-29', '2026-13-01', '2026-00-10',
    '2026-12-32', '2026-12-00', '2026-12', '20261221', '12/21/2026',
    '2026-12-21T10:00', '21-12-2026', 'abc', '2026-08-2a'
  ]) {
    assert.equal(parsePickerDate(bad), null, `expected null for ${bad}`)
  }
})
ok('parsePickerUnit: pads, tops out at max, and blanks', () => {
  assert.equal(parsePickerUnit('9', 23), '09')
  assert.equal(parsePickerUnit('0', 59), '00')
  assert.equal(parsePickerUnit('23', 23), '23')
  assert.equal(parsePickerUnit('59', 59), '59')
  assert.equal(parsePickerUnit('', 23), '')
  assert.equal(parsePickerUnit(' 9 ', 23), '09', 'surrounding space is trimmed')
  for (const bad of ['24', '123', '-1', 'ab', '1.5']) {
    assert.equal(parsePickerUnit(bad, 23), null, `expected null for ${bad}`)
  }
  assert.equal(parsePickerUnit('60', 59), null)
})

// ---- the twelve-hour clock ----
ok('parseClockHour: 1–12, one digit or two, padded; a lone 0 and 13 up '
  + 'are not hours', () => {
  assert.equal(parseClockHour('1'), '01')
  assert.equal(parseClockHour('9'), '09')
  assert.equal(parseClockHour('09'), '09')
  assert.equal(parseClockHour('12'), '12')
  assert.equal(parseClockHour(' 11 '), '11')
  assert.equal(parseClockHour(''), '')
  for (const bad of ['0', '00', '13', '24', '123', '-1', 'ab', '1.5']) {
    assert.equal(parseClockHour(bad), null, `expected null for ${bad}`)
  }
})
ok('clockHour / wireHour / isPm: every hour of the day round-trips '
  + 'through the clock', () => {
  const seen = new Set()
  for (let h = 0; h < 24; h++) {
    const hour = String(h).padStart(2, '0')
    const onTheClock = clockHour(hour)
    assert.match(onTheClock, /^(0[1-9]|1[0-2])$/,
      `${hour} shows as ${onTheClock}`)
    assert.equal(isPm(hour), h >= 12, hour)
    assert.equal(wireHour(onTheClock, isPm(hour)), hour,
      `${hour} → ${onTheClock}`)
    seen.add(onTheClock + (isPm(hour) ? 'pm' : 'am'))
  }
  // Twelve hours, each met twice: once in the morning, once after noon.
  assert.equal(seen.size, 24)
})
ok('clockHour / wireHour: midnight and noon are both 12; 12 AM is hour '
  + '00, 12 PM is 12', () => {
  assert.deepEqual([clockHour('00'), isPm('00')], ['12', false])
  assert.deepEqual([clockHour('12'), isPm('12')], ['12', true])
  assert.deepEqual([clockHour('01'), isPm('01')], ['01', false])
  assert.deepEqual([clockHour('13'), isPm('13')], ['01', true])
  assert.deepEqual([clockHour('11'), isPm('11')], ['11', false])
  assert.deepEqual([clockHour('23'), isPm('23')], ['11', true])
  assert.equal(wireHour('12', false), '00')
  assert.equal(wireHour('12', true), '12')
  assert.equal(wireHour('01', true), '13')
  assert.equal(wireHour('01', false), '01')
  assert.equal(wireHour('11', false), '11')
  assert.equal(wireHour('11', true), '23')
})
ok('stepClockHour: round the clock; the half of the day turns between '
  + 'eleven and twelve', () => {
  for (let h = 1; h <= 12; h++) {
    const from = String(h).padStart(2, '0')
    const up = stepClockHour(from, 1)
    const down = stepClockHour(from, -1)
    assert.equal(up.hour, String(h === 12 ? 1 : h + 1).padStart(2, '0'),
      `up from ${from}`)
    assert.equal(down.hour, String(h === 1 ? 12 : h - 1).padStart(2, '0'),
      `down from ${from}`)
    // 11 AM up is 12 PM; 12 PM up is 1 PM. 12 PM down is 11 AM;
    // 1 AM down is 12 AM.
    assert.equal(up.turns, h === 11, `up from ${from}`)
    assert.equal(down.turns, h === 12, `down from ${from}`)
  }
})
ok('stepping the hour is an hour of time: the whole day up, then down', () => {
  // From midnight, each step up must land one hour later on the wire.
  let wire = '00'
  for (let i = 1; i <= 24; i++) {
    const step1 = stepClockHour(clockHour(wire), 1)
    wire = wireHour(step1.hour, step1.turns ? !isPm(wire) : isPm(wire))
    assert.equal(Number(wire), i % 24, `after ${i} steps up`)
  }
  for (let i = 23; i >= 0; i--) {
    const step1 = stepClockHour(clockHour(wire), -1)
    wire = wireHour(step1.hour, step1.turns ? !isPm(wire) : isPm(wire))
    assert.equal(Number(wire), i, `after ${24 - i} steps down`)
  }
})
ok('nowParts: the clock where the browser is, as the value writes it '
  + '— today and the time', () => {
  const t = nowParts()
  assert.deepEqual(Object.keys(t).sort(),
    ['date', 'hour', 'minute', 'second'])
  assert.equal(t.date, todayDate())
  assert.match(t.hour, /^[0-2]\d$/)
  assert.match(t.minute, /^[0-5]\d$/)
  assert.match(t.second, /^[0-5]\d$/)
  // A real draft, and a real wire value, come straight out of it.
  assert.match(pickerDraft(t), new RegExp(`^${t.date}T${t.hour}:${t.minute}`))
  assert.equal(toWireDateTime(pickerDraft(t)),
    `${t.date}T${t.hour}:${t.minute}:${t.second}`)
  // Against the clock read again at once: the same second, or one
  // or two on (the minute and the hour may have turned with it).
  const now = new Date()
  const secs = x => x.hour * 3600 + x.minute * 60 + x.second
  const read = {
    hour: Number(t.hour), minute: Number(t.minute), second: Number(t.second)
  }
  const clock = {
    hour: now.getHours(), minute: now.getMinutes(), second: now.getSeconds()
  }
  const by = (secs(clock) - secs(read) + 86400) % 86400
  assert.ok(by <= 2, `nowParts read ${JSON.stringify(t)}; `
    + `the clock then said ${JSON.stringify(clock)}`)
})

// ---- what a box holds, as the panel reads it ----
ok('readPickerText: blank is blank, in every box, space included', () => {
  for (const key of ['date', 'hour', 'minute', 'second']) {
    assert.equal(readPickerText(key, ''), 'blank', key)
    assert.equal(readPickerText(key, '  '), 'blank', key)
  }
})
ok('readPickerText: a real value is a value, one digit or two', () => {
  assert.equal(readPickerText('date', '2026-12-21'), 'value')
  assert.equal(readPickerText('date', '2026-8-9'), 'value')
  assert.equal(readPickerText('date', '2026-12-2'), 'value')
  assert.equal(readPickerText('date', '2026-2-2'), 'value')
  assert.equal(readPickerText('date', '2026-02-3'), 'value')
  assert.equal(readPickerText('hour', '1'), 'value')
  assert.equal(readPickerText('hour', '9'), 'value')
  assert.equal(readPickerText('hour', '09'), 'value')
  assert.equal(readPickerText('hour', '12'), 'value')
  assert.equal(readPickerText('minute', '59'), 'value')
  assert.equal(readPickerText('second', '5'), 'value')
})
ok('readPickerText: the start of a date is pending, never invalid', () => {
  // What is left once every one-digit form is a value: the year
  // so far, then the month's first digit, then a real month with
  // no day yet.
  for (const text of [
    '2', '20', '202', '2026', '2026-', '2026-1', '2026-0', '2026-12', '2026-12-'
  ]) {
    assert.equal(readPickerText('date', text), 'pending', text)
  }
})
ok('readPickerText: complete and not real is invalid, and so is another '
  + 'shape', () => {
  for (const text of [
    '2026-02-30', '2026-13-01', '2026-00-10', '2026-12-39', '2026-12-00',
    '2026-13', '2026-00', '20261', '20261221', '12/21/2026', '21-12-2026',
    '2026-12-21T10:00', 'abc', '2026-08-2a'
  ]) {
    assert.equal(readPickerText('date', text), 'invalid', text)
  }
})
ok('readPickerText: a time box is invalid past its top; the hour past '
  + '12', () => {
  for (const bad of ['13', '24', '00', '123', '-1', 'ab', '1.5', '1:5']) {
    assert.equal(readPickerText('hour', bad), 'invalid', `hour: ${bad}`)
  }
  assert.equal(readPickerText('minute', '60'), 'invalid')
  assert.equal(readPickerText('second', '60'), 'invalid')
  for (const bad of ['123', '-1', 'ab', '1.5', '1:5']) {
    for (const key of ['minute', 'second']) {
      assert.equal(readPickerText(key, bad), 'invalid', `${key}: ${bad}`)
    }
  }
  // Minute and Second have no pending state: one digit is a value.
  assert.equal(readPickerText('minute', '59'), 'value')
  assert.equal(readPickerText('minute', '61'), 'invalid')
  // The Hour box has one: a lone 0 is the start of 01–09.
  assert.equal(readPickerText('hour', '0'), 'pending')
})

// ---- calendar arithmetic ----
ok('daysInMonth: the lengths, leap years by the full rule', () => {
  assert.equal(daysInMonth(2026, 1), 31)
  assert.equal(daysInMonth(2026, 4), 30)
  assert.equal(daysInMonth(2026, 12), 31)
  assert.equal(daysInMonth(2026, 2), 28)
  assert.equal(daysInMonth(2024, 2), 29)    // by 4
  assert.equal(daysInMonth(1900, 2), 28)    // by 100, not by 400
  assert.equal(daysInMonth(2000, 2), 29)    // by 400
  assert.equal(daysInMonth(4, 2), 29)       // a year below 100
  assert.equal(daysInMonth(100, 2), 28)
})
ok('firstWeekday: known firsts, Sunday = 0', () => {
  assert.equal(firstWeekday(2026, 11), 0)   // 1 Nov 2026, a Sunday
  assert.equal(firstWeekday(2026, 12), 2)   // 1 Dec 2026, a Tuesday
  assert.equal(firstWeekday(2026, 1), 4)    // 1 Jan 2026, a Thursday
  assert.equal(firstWeekday(2026, 8), 6)    // 1 Aug 2026, a Saturday
  assert.equal(firstWeekday(2000, 1), 6)    // 1 Jan 2000, a Saturday
  assert.equal(firstWeekday(1, 1), 1)       // 1 Jan year 1, a Monday
  // 1 Jan 99 is a Thursday; 1 Jan 1999 is a Friday.
  assert.equal(firstWeekday(99, 1), 4)
})
ok('monthGrid: 42 cells, the month from its first weekday, neighbours '
  + 'around it', () => {
  const grid = monthGrid(2026, 12)
  assert.equal(grid.length, 42)
  const current = grid.filter(d => d.current)
  assert.deepEqual(current.map(d => d.day),
    Array.from({ length: 31 }, (_, i) => i + 1))
  assert.ok(current.every(d => d.year === 2026 && d.month === 12))
  // A Tuesday start: two cells before, 30 November.
  const cell = d => [d.year, d.month, d.day, d.current]
  assert.deepEqual(grid.slice(0, 2).map(cell),
    [[2026, 11, 29, false], [2026, 11, 30, false]])
  // Nine after the 31st: the start of January 2027.
  const tail = grid.slice(33)
  assert.equal(tail.length, 9)
  assert.deepEqual(tail.map(d => [d.year, d.month, d.day]),
    tail.map((_, i) => [2027, 1, i + 1]))
  assert.ok(tail.every(d => !d.current))
})
ok('monthGrid: a month starting on Sunday has nothing before it', () => {
  const grid = monthGrid(2026, 11)
  assert.deepEqual(grid[0], { year: 2026, month: 11, day: 1, current: true })
  // 30 days from a Sunday: the twelve cells after are 1–12 December.
  assert.deepEqual(grid.slice(30).map(d => [d.month, d.day]),
    Array.from({ length: 12 }, (_, i) => [12, i + 1]))
})
ok('monthGrid: January is flanked by the December before and the '
  + 'February after', () => {
  const grid = monthGrid(2027, 1)          // 1 Jan 2027, a Friday
  assert.deepEqual(grid[0], { year: 2026, month: 12, day: 27, current: false })
  assert.deepEqual(grid[41], { year: 2027, month: 2, day: 6, current: false })
})
ok('monthGrid: every cell a real, distinct date', () => {
  for (let year = 1; year <= 400; year++) {
    for (let month = 1; month <= 12; month++) {
      const cells = monthGrid(year, month)
      const key = d => `${d.year}-${d.month}-${d.day}`
      assert.equal(new Set(cells.map(key)).size, 42, `${year}-${month}`)
      for (const d of cells) {
        assert.ok(d.day >= 1 && d.day <= daysInMonth(d.year, d.month),
          `${key(d)}`)
      }
      // The month's own cells are a run, in order.
      const days = cells.filter(d => d.current).map(d => d.day)
      assert.deepEqual(days,
        Array.from({ length: daysInMonth(year, month) }, (_, i) => i + 1))
    }
  }
})
ok('monthGrid: consecutive cells are consecutive days', () => {
  // 1900 up: Date.UTC reads a year below 100 as 19xx, the trap
  // firstWeekday steps around.
  for (let year = 1900; year <= 2100; year++) {
    for (let month = 1; month <= 12; month++) {
      const ms = monthGrid(year, month)
        .map(d => Date.UTC(d.year, d.month - 1, d.day))
      for (let i = 1; i < 42; i++) {
        assert.equal(ms[i] - ms[i - 1], 86400000, `${year}-${month} cell ${i}`)
      }
    }
  }
})
ok('shiftMonth: steps and year jumps, across year ends', () => {
  assert.deepEqual(shiftMonth(2026, 3, -1), { year: 2026, month: 2 })
  assert.deepEqual(shiftMonth(2026, 1, -1), { year: 2025, month: 12 })
  assert.deepEqual(shiftMonth(2026, 12, 1), { year: 2027, month: 1 })
  assert.deepEqual(shiftMonth(2026, 7, -12), { year: 2025, month: 7 })
  assert.deepEqual(shiftMonth(2026, 7, 12), { year: 2027, month: 7 })
})
ok('todayDate: today where the browser is, in date shape', () => {
  const now = new Date()
  assert.equal(todayDate(),
    `${String(now.getFullYear()).padStart(4, '0')}`
    + `-${String(now.getMonth() + 1).padStart(2, '0')}`
    + `-${String(now.getDate()).padStart(2, '0')}`)
})

// ---- the display shape ----
// How a timestamp reads where it is only read: a pure string
// transform of the wire value, in one of two shapes.

ok('normalizeTimestampFormat: only the exact 24-hour string is itself; '
  + 'the 12-hour option, null, undefined, [], blank, an unknown and a '
  + 'lowercased value all read as the default', () => {
  assert.equal(DEFAULT_TIMESTAMP_FORMAT, FORMAT_12_HOUR)
  assert.equal(normalizeTimestampFormat(FORMAT_24_HOUR), FORMAT_24_HOUR)
  for (const v of [FORMAT_12_HOUR, null, undefined, [], '', '12-hour',
    'yyyy-mm-ddthh:mm:ss', 'YYYY-MM-DD h:mm am/pm']) {
    assert.equal(normalizeTimestampFormat(v), FORMAT_12_HOUR,
      `expected the default for ${JSON.stringify(v)}`)
  }
})

ok('formatTimestamp: the default shape — a space for the T, a '
  + 'twelve-hour clock with no leading zero, no seconds', () => {
  assert.equal(
    formatTimestamp('2026-12-29T12:41:05', DEFAULT_TIMESTAMP_FORMAT),
    '2026-12-29 12:41 PM')
  assert.equal(formatTimestamp('2026-12-29T00:05:09', FORMAT_12_HOUR),
    '2026-12-29 12:05 AM')
  assert.equal(formatTimestamp('2026-12-29T13:00:00', FORMAT_12_HOUR),
    '2026-12-29 1:00 PM')
  assert.equal(formatTimestamp('2026-12-29T23:59:59', FORMAT_12_HOUR),
    '2026-12-29 11:59 PM')
  // A stored value may arrive with a space between the parts.
  assert.equal(formatTimestamp('2026-12-29 04:07:30', FORMAT_12_HOUR),
    '2026-12-29 4:07 AM')
})

ok('formatTimestamp: only the 24-hour option returns the wire value '
  + 'byte for byte — with a T or with a space', () => {
  assert.equal(formatTimestamp('2026-12-29T12:41:05', FORMAT_24_HOUR),
    '2026-12-29T12:41:05')
  assert.equal(formatTimestamp('2026-12-29 12:41:05', FORMAT_24_HOUR),
    '2026-12-29 12:41:05')
})

ok('formatTimestamp: an unknown format is not a third shape — it reads '
  + 'as the default, with either separator', () => {
  // A blank or unknown stored value reads as the default (the Details
  // note); normalizeTimestampFormat decides, for the format as for
  // the setting.
  for (const format of ['12-hour', '', undefined]) {
    assert.equal(formatTimestamp('2026-12-29T12:41:05', format),
      '2026-12-29 12:41 PM', `format ${JSON.stringify(format)}`)
    assert.equal(formatTimestamp('2026-12-29 12:41:05', format),
      '2026-12-29 12:41 PM', `format ${JSON.stringify(format)}`)
  }
})

ok('formatTimestamp: a string outside the wire shape is shown as it '
  + 'stands, under either option', () => {
  for (const format of [FORMAT_12_HOUR, FORMAT_24_HOUR]) {
    // minute-only, and no date at all
    for (const wire of ['2026-08-29T15:53', 'yesterday']) {
      assert.equal(formatTimestamp(wire, format), wire,
        `${wire} under ${format}`)
    }
  }
})

ok('formatTimestamp: no calendar arithmetic — a date that names no '
  + 'real day keeps its own digits', () => {
  assert.equal(formatTimestamp('2026-02-30T10:00:00', FORMAT_12_HOUR),
    '2026-02-30 10:00 AM')
})

ok('formatTimestamp: a non-string gets the formatNumber projection '
  + '— blank for null, undefined and [], its text otherwise', () => {
  for (const empty of [null, undefined, []]) {
    assert.equal(formatTimestamp(empty, FORMAT_12_HOUR), '',
      JSON.stringify(empty))
  }
  assert.equal(formatTimestamp(42, FORMAT_12_HOUR), '42')
})

// ---- the Timestamp Format store ----
// The user's setting is module state. These come last, because they
// change it; each block leaves the default behind.

ok('the store: the default on a fresh module', () => {
  assert.equal(getTimestampFormat(), DEFAULT_TIMESTAMP_FORMAT)
})

ok('the store: a new format is stored and reported as a change; the '
  + 'same format again is no change; null restores the default', () => {
  assert.equal(setTimestampFormat(FORMAT_24_HOUR), true)
  assert.equal(getTimestampFormat(), FORMAT_24_HOUR)
  assert.equal(setTimestampFormat(FORMAT_24_HOUR), false)
  assert.equal(getTimestampFormat(), FORMAT_24_HOUR)
  // An unknown value is the default too.
  assert.equal(setTimestampFormat('12-hour'), true)
  assert.equal(getTimestampFormat(), DEFAULT_TIMESTAMP_FORMAT)
  assert.equal(setTimestampFormat(null), false)
})

ok('the store: the callback fires once on a change and never on a '
  + 'no-op; registration returns the callback it displaced', () => {
  let calls = 0
  const cb = () => { calls++ }
  assert.equal(onTimestampFormatChange(cb), null, 'nothing registered before')
  assert.equal(setTimestampFormat(FORMAT_24_HOUR), true)
  assert.equal(calls, 1)
  assert.equal(setTimestampFormat(FORMAT_24_HOUR), false)
  assert.equal(calls, 1, 'no callback on a no-op')
  assert.equal(setTimestampFormat(null), true)
  assert.equal(calls, 2)
  // Unregistered: a change is stored and nobody is told.
  assert.equal(onTimestampFormatChange(null), cb)
  assert.equal(setTimestampFormat(FORMAT_24_HOUR), true)
  assert.equal(calls, 2)
  assert.equal(setTimestampFormat(null), true)
  assert.equal(getTimestampFormat(), DEFAULT_TIMESTAMP_FORMAT)
})

console.log(`\n${passed} tests passed`)
