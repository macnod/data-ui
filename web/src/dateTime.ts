// The shapes of a date-time value: two at the picker boundary, and
// a third for reading. Import-free by design: the node tests import
// the transpiled module from a data: URL.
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
//   display: how a timestamp reads where it is only read — list
//           cells and tooltips, the view form, the picker's trigger —
//           in the user's Settings Timestamp Format: the wire shape
//           as it stands, or YYYY-MM-DD h:mm AM/PM (the default) —
//           a space for the T, a twelve-hour clock with no leading
//           zero on the hour, no seconds. A pure string transform
//           (formatTimestamp, at the end of the file); never form
//           state, never an operand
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

// ---- Civil-date ranges for list filters ----
// A range is a pair of zone-free dates. Presets stay symbolic in URL and
// saved-view state; resolving one to dates is deliberately a separate step,
// so a saved preset remains rolling while a typed range stays fixed.

export type DatePreset =
  | 'today'
  | 'this-week'
  | 'next-7-days'
  | 'last-7-days'
  | 'last-30-days'
  | 'this-month'
  | 'last-month'

export interface CivilDateRange {
  from: string
  to: string
}

export type DateFilterState =
  | { preset: DatePreset }
  | CivilDateRange

export const DATE_PRESETS: DatePreset[] = [
  'today', 'this-week', 'next-7-days', 'last-7-days', 'last-30-days',
  'this-month', 'last-month'
]

export const DATE_PRESET_LABELS: Record<DatePreset, string> = {
  today: 'Today',
  'this-week': 'This week',
  'next-7-days': 'Next 7 days',
  'last-7-days': 'Last 7 days',
  'last-30-days': 'Last 30 days',
  'this-month': 'This month',
  'last-month': 'Last month'
}

export function isDatePreset(value: unknown): value is DatePreset {
  return typeof value === 'string'
    && (DATE_PRESETS as string[]).includes(value)
}

// Convert a civil date to a day number with the Gregorian calendar
// algorithm. No Date object, local zone, or DST rule participates.
function civilToDays(date: string): number {
  const match = /^(\d{4})-(\d{2})-(\d{2})$/.exec(date)
  if (!match) throw new Error(`Invalid civil date: ${date}`)
  let year = Number(match[1])
  const month = Number(match[2])
  const day = Number(match[3])
  year -= month <= 2 ? 1 : 0
  const era = Math.floor(year / 400)
  const yearOfEra = year - era * 400
  const dayOfYear = Math.floor(
    (153 * (month + (month > 2 ? -3 : 9)) + 2) / 5) + day - 1
  const dayOfEra = yearOfEra * 365 + Math.floor(yearOfEra / 4)
    - Math.floor(yearOfEra / 100) + dayOfYear
  return era * 146097 + dayOfEra - 719468
}

function civilFromDays(days: number): string {
  const z = days + 719468
  const era = Math.floor(z / 146097)
  const dayOfEra = z - era * 146097
  const yearOfEra = Math.floor(
    (dayOfEra - Math.floor(dayOfEra / 1460)
     + Math.floor(dayOfEra / 36524)
     - Math.floor(dayOfEra / 146096)) / 365)
  let year = yearOfEra + era * 400
  const dayOfYear = dayOfEra - (365 * yearOfEra
    + Math.floor(yearOfEra / 4) - Math.floor(yearOfEra / 100))
  const monthPrime = Math.floor((5 * dayOfYear + 2) / 153)
  const day = dayOfYear - Math.floor((153 * monthPrime + 2) / 5) + 1
  const month = monthPrime + (monthPrime < 10 ? 3 : -9)
  year += month <= 2 ? 1 : 0
  return `${String(year).padStart(4, '0')}-${pad(month)}-${pad(day)}`
}

export function addDays(date: string, days: number): string {
  const normalized = parsePickerDate(date)
  if (!normalized) throw new Error(`Invalid civil date: ${date}`)
  return civilFromDays(civilToDays(normalized) + days)
}

export function subtractDays(date: string, days: number): string {
  return addDays(date, -days)
}

// A typed pair is valid only when both boxes contain real, non-blank
// dates and the inclusive From date is not after the inclusive To date.
export function normalizeDateRange(
  from: unknown, to: unknown
): CivilDateRange | null {
  if (typeof from !== 'string' || typeof to !== 'string') return null
  const normalizedFrom = parsePickerDate(from)
  const normalizedTo = parsePickerDate(to)
  if (!normalizedFrom || !normalizedTo) return null
  if (normalizedFrom > normalizedTo) return null
  return { from: normalizedFrom, to: normalizedTo }
}

// Canonicalize one URL/state entry. Extra keys and mixed preset/typed
// shapes are malformed, rather than being silently discarded piecemeal.
export function normalizeDateFilterState(
  value: unknown
): DateFilterState | null {
  if (typeof value !== 'object' || value === null || Array.isArray(value)) {
    return null
  }
  const entry = value as Record<string, unknown>
  const keys = Object.keys(entry)
  if (keys.length === 1 && keys[0] === 'preset') {
    return isDatePreset(entry.preset) ? { preset: entry.preset } : null
  }
  if (keys.length === 2 && keys.includes('from') && keys.includes('to')) {
    const range = normalizeDateRange(entry.from, entry.to)
    return range ? { from: range.from, to: range.to } : null
  }
  return null
}

export function dateFilterStatesEqual(
  a: DateFilterState | null | undefined,
  b: DateFilterState | null | undefined
): boolean {
  if (a == null || b == null) return a == null && b == null
  if ('preset' in a || 'preset' in b) {
    return 'preset' in a && 'preset' in b && a.preset === b.preset
  }
  return a.from === b.from && a.to === b.to
}

export function dateRangePresets(
  today: string = todayDate()
): Record<DatePreset, CivilDateRange> {
  const normalizedToday = parsePickerDate(today)
  if (!normalizedToday) throw new Error(`Invalid civil date: ${today}`)
  const [yearText, monthText, dayText] = normalizedToday.split('-')
  const year = Number(yearText)
  const month = Number(monthText)
  // Match the calendar grid: Sunday is day zero.
  const weekday = (firstWeekday(year, month) + Number(dayText) - 1) % 7
  const firstThis = `${yearText}-${monthText}-01`
  const lastThis = `${yearText}-${monthText}-${pad(
    daysInMonth(year, month))}`
  const previous = shiftMonth(year, month, -1)
  const previousYear = String(previous.year).padStart(4, '0')
  const previousMonth = pad(previous.month)
  const firstPrevious = `${previousYear}-${previousMonth}-01`
  const lastPrevious = `${previousYear}-${previousMonth}-${pad(
    daysInMonth(previous.year, previous.month))}`
  return {
    today: { from: normalizedToday, to: normalizedToday },
    'this-week': {
      from: subtractDays(normalizedToday, weekday),
      to: addDays(normalizedToday, 6 - weekday)
    },
    'next-7-days': {
      from: normalizedToday, to: addDays(normalizedToday, 6)
    },
    'last-7-days': {
      from: subtractDays(normalizedToday, 6), to: normalizedToday
    },
    'last-30-days': {
      from: subtractDays(normalizedToday, 29), to: normalizedToday
    },
    'this-month': { from: firstThis, to: lastThis },
    'last-month': { from: firstPrevious, to: lastPrevious }
  }
}

export function dateRangePresetRange(
  preset: DatePreset, today: string = todayDate()
): CivilDateRange {
  return dateRangePresets(today)[preset]
}

export function resolveDateFilterState(
  state: DateFilterState | null | undefined,
  today: string = todayDate()
): CivilDateRange | null {
  if (!state) return null
  if ('preset' in state) {
    return isDatePreset(state.preset)
      ? dateRangePresetRange(state.preset, today) : null
  }
  return normalizeDateRange(state.from, state.to)
}

// The two existing half-open timestamp operands. The upper bound is the
// day after the inclusive To date, never a 23:59:59/lte approximation.
export function dateRangeBounds(
  state: DateFilterState | null | undefined,
  today: string = todayDate()
): [string, string] | null {
  const range = resolveDateFilterState(state, today)
  if (!range) return null
  return [`${range.from}T00:00:00`,
    `${addDays(range.to, 1)}T00:00:00`]
}

export function dateRangeFilterRows(
  type: string, field: string,
  state: DateFilterState | null | undefined,
  today: string = todayDate()
): [string, string, string, string][] {
  const bounds = dateRangeBounds(state, today)
  if (!bounds) return []
  return [
    [type, field, 'gte', bounds[0]],
    [type, field, 'lt', bounds[1]]
  ]
}

export function dateRangeChipText(
  state: DateFilterState | null | undefined,
  today: string = todayDate()
): string {
  const range = resolveDateFilterState(state, today)
  if (!range) return ''
  const dates = `${range.from} → ${range.to}`
  return state && 'preset' in state && isDatePreset(state.preset)
    ? `${DATE_PRESET_LABELS[state.preset]}: ${dates}` : dates
}

// ---- The display shape ----
// The third shape of a date-time value: how a timestamp reads where
// it is only read — list cells and tooltips, the view form, the
// picker's trigger. The user's Settings field picks one of two:
//   YYYY-MM-DD h:mm AM/PM    a space for the T, a twelve-hour clock
//                            (no leading zero), no seconds (default)
//   YYYY-MM-DDThh:mm:ss      the wire string as it stands
// The value is already a wall clock in the caller's zone, so this is
// arithmetic on the string's own digits: no Date, no zone, no locale
// — new Date() would re-read the string in the browser's zone. A
// string outside the wire shape (T or a space between the parts) is
// shown as it stands, as the API sent it.

export const FORMAT_12_HOUR = 'YYYY-MM-DD h:mm AM/PM'
export const FORMAT_24_HOUR = 'YYYY-MM-DDThh:mm:ss'
export const DEFAULT_TIMESTAMP_FORMAT = FORMAT_12_HOUR

const wireShape = /^(\d{4}-\d{2}-\d{2})[T ](\d{2}):(\d{2}):\d{2}$/

// The stored or fetched setting as one of the two shapes: exactly the
// 24-hour string is itself; null, [], blank, a missing key and an
// unknown value all read as the default.
export function normalizeTimestampFormat(v: unknown): string {
  return v === FORMAT_24_HOUR ? FORMAT_24_HOUR : FORMAT_12_HOUR
}

// One cell in FORMAT. A non-string gets formatNumber's projection
// ('' for null and [], its text otherwise).
export function formatTimestamp(
  wire: unknown, format: string
): string {
  if (typeof wire !== 'string') return wire != null ? String(wire) : ''
  const m = wireShape.exec(wire)
  if (!m || normalizeTimestampFormat(format) === FORMAT_24_HOUR)
    return wire
  // The bare hour, 1 to 12 (9:05 AM, not 09:05 AM); clockHour's padded
  // form is the picker's Hour box.
  const hour = String((Number(m[2]) + 11) % 12 + 1)
  return `${m[1]} ${hour}:${m[3]} ${isPm(m[2]) ? 'PM' : 'AM'}`
}

// The signed-in user's Timestamp Format — session state, the access
// token's shape (api.ts): a module value the read surfaces read at
// render, so cellText, renderReadOnlyField and DateTimePicker keep
// their signatures. App.tsx registers one callback and bumps a state
// to re-render when it changes (the onTokenRefreshed shape); a logout
// resets it with setTimestampFormat(null).
let timestampFormat = DEFAULT_TIMESTAMP_FORMAT
let formatCallback: (() => void) | null = null

export function getTimestampFormat(): string {
  return timestampFormat
}

// Store V (normalized); true when the value changed.
export function setTimestampFormat(v: unknown): boolean {
  const next = normalizeTimestampFormat(v)
  if (next === timestampFormat) return false
  timestampFormat = next
  if (formatCallback) formatCallback()
  return true
}

// Single-slot registration, the onTokenRefreshed shape: returns the
// callback it displaced, for save / set / restore on unmount.
export function onTimestampFormatChange(
  cb: (() => void) | null
): (() => void) | null {
  const displaced = formatCallback
  formatCallback = cb
  return displaced
}
