// The two shapes of a date-time value at the picker boundary.
// Import-free by design: the node tests import the transpiled
// module from a data: URL.
//
//   wire:   YYYY-MM-DDTHH:MM:SS — the only shape the backend
//           accepts (*timestamp-regex*, lisp/data-ui.lisp), and
//           the only shape it returns. The shape carries no zone:
//           the REST API writes and reads it in the caller's
//           configured time zone (the Settings Time Zone; UTC by
//           default) and stores UTC, so the picker edits a
//           caller-zone wall clock and never converts it
//   picker: the panel's draft — the same value in the SHORTEST
//           form, so zero seconds are omitted: YYYY-MM-DDTHH:MM
//           (with :SS when the seconds are not zero)
//
// Form state always holds the wire shape: submitForm's update
// diff compares it with the loaded record, and both payload paths
// (main form and region panel) send it untouched.
//
// Below the two shapes: dismissCommit, the rule for a close that
// is neither OK nor Cancel, and the panel's own rules — the
// draft's parts (pickerParts / pickerDraft), what its boxes
// accept (parsePickerDate, parseClockHour, parsePickerUnit, and
// readPickerText's four states), the twelve-hour clock the boxes
// show (clockHour / wireHour / isPm / stepClockHour, nowParts for
// what the panel is filled with on an unset field) and the
// calendar arithmetic (monthGrid and its helpers). Months are
// 1–12 throughout, as they are written in the value.

const minuteOnly = /^\d{4}-\d{2}-\d{2}T\d{2}:\d{2}$/
const zeroSeconds = /^(\d{4}-\d{2}-\d{2}T\d{2}:\d{2}):00$/

// Picker → wire: pad the minute-only form. Everything else passes
// through — the empty string of a cleared picker, and a value that
// already carries seconds.
export function toWireDateTime(picker: string): string {
  return minuteOnly.test(picker) ? `${picker}:00` : picker
}

// Wire → picker: only a string becomes a draft (null is the
// wire's empty). Zero seconds go out in the picker's shortest
// form; pickerDraft builds a draft the same way, so a draft
// taken from a wire value and one made in the panel have one
// shape.
export function toPickerValue(wire: unknown): string {
  if (typeof wire !== 'string') return ''
  return wire.replace(zeroSeconds, '$1')
}

// What a dismiss of the picker panel commits. OK applies the
// draft as it stands (toWireDateTime, '' included); Cancel drops
// it. Every other close — a mousedown outside the panel, the
// trigger again, a Tab out of it — keeps what was edited: a user
// who picks a time and goes straight to the form's Submit must
// not lose it. Two things it never does. It never clears: an
// empty draft is OK's alone, clearing a field being a deliberate
// act (Clear, or an emptied Date box, then OK). And it commits
// nothing the user did not edit: `edited` is false while the panel
// is as it opened — an unset field opens filled with today's date
// and the current time — so opening it to look, and clicking
// away, changes nothing. Returns the wire value to commit, or
// null when the form's value is to stay as it is.
export function dismissCommit(
  draft: string, committed: unknown, edited: boolean
): string | null {
  if (draft === '' || !edited) return null
  const wire = toWireDateTime(draft)
  const standing = typeof committed === 'string' ? committed : ''
  return wire === standing ? null : wire
}

// ---- The panel's parts ----
// DateTimePanel (DateTimePicker.tsx) edits the draft through its
// parts — a Date box, a month grid, three time boxes. These are
// the rules behind them. All of it is arithmetic on the value's
// own numbers: no time zone and no daylight-saving rule can move
// a day or an hour. The clock readings are todayDate and
// nowParts, each the browser's own; the one Date object read in
// UTC is firstWeekday's.

export interface PickerParts {
  date: string                   // YYYY-MM-DD, or '' with no date
  hour: string                   // two digits, 00–23 as the value writes it
  minute: string
  second: string
}

export interface CalendarDay {
  year: number
  month: number                  // 1–12
  day: number
  current: boolean               // a day of the month shown
}

const pad = (n: number) => String(n).padStart(2, '0')

// Draft → parts. An empty draft has no date, and midnight for its
// time: a plain starting point. The panel fills an unset field
// from the clock instead (nowParts) before anyone sees it.
export function pickerParts(draft: string): PickerParts {
  if (draft === '') {
    return { date: '', hour: '00', minute: '00', second: '00' }
  }
  return {
    date: draft.slice(0, 10),
    hour: draft.slice(11, 13),
    minute: draft.slice(14, 16),
    second: draft.length === 16 ? '00' : draft.slice(17, 19)
  }
}

// Parts → draft: '' while there is no date, otherwise the picker
// shape.
export function pickerDraft(parts: PickerParts): string {
  if (parts.date === '') return ''
  return toPickerValue(
    `${parts.date}T${parts.hour}:${parts.minute}:${parts.second}`)
}

// The draft a panel opens with: the field's value in the picker
// shape — or, on an unset field, the clock as the panel opens,
// today's date and the time, so that the field opens filled in
// and OK alone stores the present moment.
export function openingDraft(value: unknown, clock: PickerParts): string {
  const picker = toPickerValue(value)
  return picker === '' ? pickerDraft(clock) : picker
}

// A Date box → a civil date. The month and the day may be one
// digit or two. '' for a blank box, null for anything that is not
// a real date: 30 February, month 13, another format.
const typedDate = /^(\d{4})-(\d{1,2})-(\d{1,2})$/

export function parsePickerDate(text: string): string | null {
  const trimmed = text.trim()
  if (trimmed === '') return ''
  const m = typedDate.exec(trimmed)
  if (!m) return null
  const [, year, month, day] = m
  const longest = daysInMonth(Number(year), Number(month))
  if (Number(month) < 1 || Number(month) > 12
      || Number(day) < 1 || Number(day) > longest) {
    return null
  }
  return `${year}-${pad(Number(month))}-${pad(Number(day))}`
}

// A time box → two digits from 0 to max. '' for a blank box, null
// for anything else (past the top, not a number, three digits).
export function parsePickerUnit(text: string, max: number): string | null {
  const trimmed = text.trim()
  if (trimmed === '') return ''
  if (!/^\d{1,2}$/.test(trimmed) || Number(trimmed) > max) return null
  return pad(Number(trimmed))
}

// ---- The twelve-hour clock ----
// The value's hour is 00–23. The panel shows a twelve-hour clock
// — an hour 1–12 and AM or PM — and these move between the two.
// Arithmetic on the hour's own number: midnight and noon are both
// 12, and 12 AM is hour 00 where 12 PM is hour 12.

// An Hour box → the hour as a twelve-hour clock writes it, two
// digits, 01–12. '' for a blank box, null for anything else. A
// lone 0 is null here — it is not an hour — and readPickerText
// reads it as the start of 01–09.
export function parseClockHour(text: string): string | null {
  const trimmed = text.trim()
  if (trimmed === '') return ''
  return /^(0?[1-9]|1[0-2])$/.test(trimmed) ? pad(Number(trimmed)) : null
}

// The hour 00–23 as the clock shows it, 1–12.
export function clockHour(hour: string): string {
  return pad((Number(hour) + 11) % 12 + 1)
}

// The half of the day an hour 00–23 is in.
export function isPm(hour: string): boolean {
  return Number(hour) >= 12
}

// The clock's hour 1–12 and half of the day → the hour 00–23.
export function wireHour(hour: string, pm: boolean): string {
  return pad(Number(hour) % 12 + (pm ? 12 : 0))
}

// One step of the clock's hour (1–12), up or down: the hour
// landed on, and whether the step turned the half of the day. It
// turns between eleven and twelve, which lie in different halves
// of the day, and not between twelve and one, which lie in the
// same: so a step is an hour of time — 11 AM up is 12 PM, 12 PM
// up is 1 PM.
export function stepClockHour(
  hour: string, by: 1 | -1
): { hour: string; turns: boolean } {
  const from = Number(hour)
  const to = ((from + by + 11) % 12) + 1
  return {
    hour: pad(to),
    turns: (from === 11 && to === 12) || (from === 12 && to === 11)
  }
}

// The clock where the browser is, as the value writes it —
// today's date and the time: what the panel is filled with when
// it opens on an unset field, and the time its boxes go back to
// when the date is cleared. The panel's owner reads it once as
// the panel opens, so the boxes hold still while it is open.
export function nowParts(): PickerParts {
  const now = new Date()
  return {
    date: todayDate(),
    hour: pad(now.getHours()), minute: pad(now.getMinutes()),
    second: pad(now.getSeconds())
  }
}

// The panel's four boxes, by the part each one edits.
export type PickerKey = keyof PickerParts

export type PickerText = 'blank' | 'value' | 'pending' | 'invalid'

// What a box's text is, for the panel:
//   blank    nothing, or only space
//   value    a real value — parsePickerDate, parseClockHour and
//            parsePickerUnit give its padded form (a one-digit
//            month, day, hour … counts)
//   pending  the start of a value, which more typing can
//            complete: in the Date box a year so far, a year and
//            the month's first digit, a real month and the day's
//            first digit; in the Hour box a lone 0, the start of
//            01–09
//   invalid  complete and not real (25 in Minute, 30 February,
//            month 13, an Hour past 12), or another shape
//            altogether
// The panel turns a box red, and holds OK, on invalid alone: a
// value on its way is not an error.
export function readPickerText(key: PickerKey, text: string): PickerText {
  const trimmed = text.trim()
  if (trimmed === '') return 'blank'
  if (key === 'date') {
    if (parsePickerDate(trimmed) !== null) return 'value'
    const startOf = /^\d{1,4}$|^\d{4}-\d?$|^\d{4}-(0?[1-9]|1[0-2])(-\d?)?$/
    return startOf.test(trimmed) ? 'pending' : 'invalid'
  }
  if (key === 'hour') {
    if (parseClockHour(trimmed) !== null) return 'value'
    return trimmed === '0' ? 'pending' : 'invalid'
  }
  return parsePickerUnit(trimmed, 59) === null ? 'invalid' : 'value'
}

// Days in a month (1–12) of the Gregorian calendar, proleptic
// for the years before it — as PostgreSQL counts them.
const monthLengths = [31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31]

export function daysInMonth(year: number, month: number): number {
  const leap = year % 4 === 0 && (year % 100 !== 0 || year % 400 === 0)
  return month === 2 && leap ? 29 : monthLengths[month - 1]
}

// The weekday (0 = Sunday … 6 = Saturday) a month starts on.
// setUTCFullYear rather than the constructor or Date.UTC: those
// read a year below 100 as 19xx. UTC rather than local time so
// the answer is the civil date's own, wherever the browser runs.
export function firstWeekday(year: number, month: number): number {
  const first = new Date(0)
  first.setUTCFullYear(year, month - 1, 1)
  return first.getUTCDay()
}

// The six rows a month is drawn on: 42 cells, Sunday first, the
// month's own days flanked by its neighbours' (current: false).
// Always six rows — the panel keeps one height for every month,
// so the footer's buttons never move under a pointer on its way
// to them.
export function monthGrid(year: number, month: number): CalendarDay[] {
  const lead = firstWeekday(year, month)
  const count = daysInMonth(year, month)
  const before = {
    year: month === 1 ? year - 1 : year, month: month === 1 ? 12 : month - 1
  }
  const after = {
    year: month === 12 ? year + 1 : year, month: month === 12 ? 1 : month + 1
  }
  return Array.from({ length: 42 }, (_, i) => {
    const day = i - lead + 1
    if (day < 1) {
      return {
        ...before, day: daysInMonth(before.year, before.month) + day,
        current: false
      }
    }
    if (day > count) return { ...after, day: day - count, current: false }
    return { year, month, day, current: true }
  })
}

// The month `by` months away (−1 and 1 step, ±12 jump a year).
export function shiftMonth(
  year: number, month: number, by: number
): { year: number; month: number } {
  const index = year * 12 + (month - 1) + by
  return { year: Math.floor(index / 12), month: (index % 12) + 1 }
}

// Today's civil date where the browser is — the panel's one
// reading of the clock, to outline today and to open on.
export function todayDate(): string {
  const now = new Date()
  return `${now.getFullYear()}-${pad(now.getMonth() + 1)}-${pad(now.getDate())}`
}
