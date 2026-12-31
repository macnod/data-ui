// DateTimePicker — the :widget :date-time editor for a :type
// :timestamp field (the compiler enforces the pairing).
//
// A trigger button shows the committed value in the user's Timestamp
// Format (Settings; `YYYY-MM-DD h:mm AM/PM` by default); the panel
// edits the wire's YYYY-MM-DDTHH:MM:SS. Clicking the trigger opens a
// small panel under it that edits a DRAFT — nothing reaches the form
// until the panel closes, which is what gives the buttons their work
// (Donnie's Note "OK or Select button"):
//
//   OK     applies the draft as it stands: a value, or '' — the
//          one way to clear the field (on Edit that submits null).
//          Enter in any of the boxes is OK. OK waits while a box
//          shows red, while a time box is blank, and on a field
//          that must have a value until it has a date.
//   Cancel drops the draft. Escape is Cancel.
//   any other close (a mousedown outside the panel, the trigger
//          again, focus tabbing out of the panel): what was
//          edited is kept — a user who picks a time and goes
//          straight to the form's Submit must not lose it — and
//          two things are not: an empty draft (clearing is OK's
//          alone), and a panel that was only opened and looked at,
//          which on an unset field opens filled in (below).
//          dismissCommit in dateTime.ts owns the rule; the wrapper
//          remembers whether the panel reported an edit
//          (touchedRef).
//
// The panel is drawn here, in the page, out of ordinary controls,
// each with its label: a Date box, a month grid of buttons (today
// outlined, the picked day filled), Hour / Minute / Second boxes
// on a twelve-hour clock with AM / PM buttons, and Clear / Cancel
// / OK. It used to hold the browser's own datetime-local input,
// whose calendar is an OS-level window: it opened over the footer,
// took the clicks and keys aimed at it, gave the page no way to
// see or close it, and behaved one way in Chrome, another in
// Firefox, and differently again per platform. A panel of our own
// behaves the same everywhere and hides nothing: what the boxes
// hold is what OK applies.
//
// It opens filled in on an unset field — today's date in the Date
// box, the time on the clock as the panel opened in the time boxes
// — so OK alone submits that wall clock, and a day click gives
// that day at the current time. The wrapper decides that
// (openingDraft in dateTime.ts, from nowParts) before the panel
// mounts: the draft the panel shows and the draft OK applies are
// one state. With the date cleared since (Clear, or the Date box
// emptied) there is no date, and the time boxes hold that same
// clock time, which a day picked next starts from.
//
// Pick or type. A day click sets the date and leaves the time
// boxes as they stand. Each box takes one digit or two per field
// (the Date box YYYY-MM-DD), shows what was typed until it loses
// focus and then its padded form, and moves the draft as soon as
// it holds a real value — 5 in Minute is 05. The Hour box is
// 1–12; AM / PM, two buttons with the one in force filled, say
// which half of the day. A box turns red, and OK waits, only once
// it cannot become a real value by more typing (25 in Minute, 13
// in Hour, 30 February): the draft never takes it, and the box
// goes back to its last real value on blur — Enter in a box that
// is red, or still the start of a value, does the same and the
// panel stays open. In the grid the arrow keys move among the
// month's days, picking each one they land on, and the whole grid
// is one tab stop. In a time box the up and down arrows step it;
// an hour steps 1 → 2 → … → 12 → 1, turning AM to PM and back as
// it passes between eleven and twelve. Clear empties the date and
// puts the time back to the clock's; OK then applies it. Enter or
// a space on a day of the grid picks it and the panel stays open.
//
// Zone-naive: the picker does no zone arithmetic and no conversion
// to or from browser-local time. The panel edits the wall-clock
// fields of the value itself; the twelve-hour clock is arithmetic
// on the hour's own number, and the clock is read for one thing
// alone, what an unset field is filled with and a cleared date
// falls back to. The wire value itself is in the caller's
// configured time zone (the Settings Time Zone; UTC by default):
// the API renders each timestamp in it on output, reads each typed
// value in it on input, and stores UTC. A caller whose zone is UTC
// sees what is stored, as before. dateTime.ts owns the two string
// shapes (wire in the form state, picker in the panel) and the
// calendar arithmetic; form state stays wire-shaped, so every
// submit path is untouched.
//
// Component structure (the ChipPicker / ColumnsPicker anatomy):
//
//   wrapper (position: relative)          ← wrapRef
//     button (trigger)                    ← btnRef
//     panel (position: absolute, role=dialog)
//       Date box                          ← autoFocus
//       month grid (« ‹ month year › »)
//       Hour, Minute, Second boxes, AM / PM
//       footer: Clear (nullable fields), Cancel, OK
//
// The document-level mousedown listener ignores events inside
// wrapRef (trigger AND panel), registered while open and removed
// on close; mousedown (not click) so closing removes the listener
// before the same interaction's click arrives. It is registered
// against the draft and the value of the latest render — the
// effect's dependencies — so an outside click judges what the
// boxes hold now.
//
// OK, Cancel and Escape close through one close() that hands focus
// back to the trigger — whatever held focus is unmounting, and
// without that the focus drops to <body> and the next Tab restarts
// at the top of the page. The outside click, and a Tab out of the
// wrapper (its onBlur, when the focus is on its way to an element
// outside it), leave focus where the interaction put it. Each of
// the three is guarded by openRef, so the second of two closes
// fired for one interaction does nothing.
//
// No blur close among the panel's own controls: focus moves among
// its boxes, the grid and the buttons, and a close on any of
// those blurs would tear the panel down mid-edit.

import { useEffect, useRef, useState } from 'react'
import type {
  FocusEvent as ReactFocusEvent, KeyboardEvent as ReactKeyboardEvent,
  MouseEvent as ReactMouseEvent
} from 'react'
import {
  clockHour, daysInMonth, dismissCommit, formatTimestamp,
  getTimestampFormat, isPm, monthGrid,
  nowParts, openingDraft, parseClockHour, parsePickerDate, parsePickerUnit,
  pickerDraft, pickerParts, readPickerText, shiftMonth, stepClockHour,
  todayDate, toWireDateTime, wireHour
} from './dateTime'
import type { CalendarDay, PickerParts } from './dateTime'

const months = [
  'January', 'February', 'March', 'April', 'May', 'June',
  'July', 'August', 'September', 'October', 'November', 'December'
]
const weekdays = [
  ['Su', 'Sunday'], ['Mo', 'Monday'], ['Tu', 'Tuesday'],
  ['We', 'Wednesday'], ['Th', 'Thursday'], ['Fr', 'Friday'],
  ['Sa', 'Saturday']
]
// The three time boxes.
const units = [
  { key: 'hour' as const, name: 'Hour' },
  { key: 'minute' as const, name: 'Minute' },
  { key: 'second' as const, name: 'Second' }
]
type TimeKey = typeof units[number]['key']
type BoxKey = keyof PickerParts

const pad = (n: number) => String(n).padStart(2, '0')
// A calendar day → the date as the value writes it.
const iso = (day: CalendarDay) =>
  `${String(day.year).padStart(4, '0')}-${pad(day.month)}-${pad(day.day)}`

// The parts as the boxes show them: the same, but the hour on a
// twelve-hour clock. A box differs from what this gives its part
// only while it is being typed.
const shownParts = (parts: PickerParts): PickerParts =>
  ({ ...parts, hour: clockHour(parts.hour) })

// The panel alone — trigger, listeners and draft state live in
// DateTimePicker. It keeps the draft's parts and each box's own
// text (they differ only while a box is being typed), reports
// every real change up through onDraft, and renders without a DOM
// (the node test's server render). Its props decide everything: it
// opens on `draft`, the field's value or — on an unset field — the
// clock as the panel opened (openingDraft, which the wrapper
// applies); `now` is that clock, the time a cleared date falls
// back to.
export function DateTimePanel({
  label, draft, now, onDraft, onOk, onCancel, clearable
}: {
  label: string
  draft: string                  // picker shape: '' | YYYY-MM-DDTHH:MM[:SS]
  now: PickerParts               // the clock as the panel opened
  onDraft: (picker: string) => void
  onOk: () => void
  onCancel: () => void
  clearable: boolean             // a :not-null field offers no Clear
}) {
  // The draft's parts, the hour as the value writes it (00–23).
  const [parts, setParts] = useState<PickerParts>(() => pickerParts(draft))
  // What the four boxes show (shownParts).
  const [texts, setTexts] = useState<PickerParts>(() => shownParts(parts))
  const [today] = useState(todayDate)
  const monthOf = (date: string) =>
    ({ year: Number(date.slice(0, 4)), month: Number(date.slice(5, 7)) })
  // The month on show and the day the grid's tab stop sits on:
  // the picked date's, or today's with no pick.
  const [view, setView] = useState(() => monthOf(parts.date || today))
  const [focusDay, setFocusDay] = useState(() =>
    Number((parts.date || today).slice(8, 10)))

  // One way forward for a pick — a day, an arrow step, AM / PM,
  // Clear: a real value for one part moves the part, its box and
  // the draft together. A date moves the calendar to its month, so
  // the grid and the Date box agree.
  const set = (next: Partial<PickerParts>) => {
    const merged = { ...parts, ...next }
    setParts(merged)
    setTexts(shownParts(merged))
    if (next.date) setView(monthOf(next.date))
    onDraft(pickerDraft(merged))
  }

  // No date: the draft is empty, and its time is the clock's
  // again — what a day picked next starts from.
  const clearDate = () => set({ ...now, date: '' })

  const parse = (key: BoxKey, text: string) =>
    key === 'date' ? parsePickerDate(text)
      : key === 'hour' ? parseClockHour(text)
        : parsePickerUnit(text, 59)
  // Which half of the day the draft's hour is in.
  const pm = isPm(parts.hour)
  // Red, and OK held, only once a box cannot become a value by
  // more typing: 25 in Minute, 13 in Hour, 30 February, another
  // format. A value on its way — the start of a date, a lone 0 in
  // the Hour box — is not flagged.
  const invalid = (key: BoxKey) => readPickerText(key, texts[key]) === 'invalid'
  // OK waits while the boxes do not all hold what it would apply:
  // one is red, a time box is blank (it has no value of its own
  // until it takes its part back), or — on a field that must have
  // a value — there is no date, there being nothing to apply that
  // the backend would take. A blank Date box on a nullable field
  // is a cleared field, which OK applies.
  const held = (Object.keys(texts) as BoxKey[]).some(key => {
    const state = readPickerText(key, texts[key])
    return state === 'invalid' || (state === 'blank' && key !== 'date')
  }) || (parts.date === '' && !clearable)
  const confirm = () => { if (!held) onOk() }

  // Typing: the box shows what was typed, padded or not, until it
  // loses focus; the draft follows as soon as it holds a real
  // value — a one-digit entry counts (5 in Minute is 05), so that
  // OK applies what the box holds. A typed hour keeps the half of
  // the day. A blank Date box is a cleared date; a blank time box
  // is nothing yet.
  const type = (key: BoxKey, text: string) => {
    const value = parse(key, text)
    if (value === null || (key !== 'date' && value === '')) {
      setTexts({ ...texts, [key]: text })
      return
    }
    if (key === 'date' && value === '') { clearDate(); return }
    const merged = (key === 'hour'
      ? { ...parts, hour: wireHour(value, pm) }
      : { ...parts, [key]: value }) as PickerParts
    setParts(merged)
    setTexts({ ...shownParts(merged), [key]: text })
    if (key === 'date') setView(monthOf(value))
    onDraft(pickerDraft(merged))
  }

  // Blur: a box takes its part's padded form. One that never
  // became a real value — the start of one, out of range, a time
  // box emptied — goes back to the part it still holds.
  const blur = (key: BoxKey) => {
    const part = shownParts(parts)[key]
    if (texts[key] !== part) {
      setTexts({ ...texts, [key]: part })
    }
  }

  // In a time box, the up and down arrows step it, wrapping at its
  // top (up is later, as in the browser's own time fields). An
  // hour steps round the clock and is an hour of time:
  // stepClockHour (dateTime.ts) says where it lands and where it
  // turns AM to PM and back.
  const step = (key: TimeKey, by: 1 | -1) => {
    if (key === 'hour') {
      const step1 = stepClockHour(clockHour(parts.hour), by)
      set({ hour: wireHour(step1.hour, step1.turns ? !pm : pm) })
      return
    }
    const wrapped = (Number(parts[key]) + by + 60) % 60
    set({ [key]: pad(wrapped) } as Partial<PickerParts>)
  }

  // AM / PM: the half of the day, for the hour as it stands.
  const setPm = (value: boolean) =>
    set({ hour: wireHour(clockHour(parts.hour), value) })

  // Any box: Enter is OK — a value applies, and so does a blank
  // Date box (a cleared field). A red box, a value on its way, or
  // a blank time box takes its part back first instead, and the
  // panel stays open. In a time box the up and down arrows step.
  const boxKey = (key: BoxKey) => (e: ReactKeyboardEvent) => {
    if (e.key === 'Enter') {
      e.preventDefault()
      const state = readPickerText(key, texts[key])
      if (state === 'value' || (state === 'blank' && key === 'date')) confirm()
      else blur(key)
    } else if (key !== 'date'
        && (e.key === 'ArrowUp' || e.key === 'ArrowDown')) {
      e.preventDefault()
      step(key, e.key === 'ArrowUp' ? 1 : -1)
    }
  }

  // A click into a box selects all of it, on every click and not
  // only the first: the browser would put the caret where the
  // click landed, and a digit typed at the caret of a two-digit
  // box makes three, which the box refuses. So typing replaces
  // the value. Focus (the keyboard, and the panel opening) does
  // the same.
  const boxFocus = (e: ReactFocusEvent<HTMLInputElement>) => e.target.select()
  const boxClick = (e: ReactMouseEvent<HTMLInputElement>) =>
    e.currentTarget.select()

  // ---- The grid ----
  const grid = monthGrid(view.year, view.month)
  const inView = (date: string) => {
    const shown = `${String(view.year).padStart(4, '0')}-${pad(view.month)}`
    return date.slice(0, 7) === shown
  }
  // Roving tabindex: exactly one day is a tab stop — the picked
  // day, else today, else the day the arrows last landed on (kept
  // inside shorter months).
  const tabDay = inView(parts.date) ? Number(parts.date.slice(8, 10))
    : inView(today) ? Number(today.slice(8, 10))
    : Math.min(focusDay, daysInMonth(view.year, view.month))
  const dayRefs = useRef<(HTMLButtonElement | null)[]>([])
  // Arrows move among the days shown and pick the one they land
  // on — the calendar's highlight follows the keys, as a browser's
  // own calendar does. A neighbour's day takes no focus, so the
  // month's edges hold.
  const dayKey = (index: number) => (e: ReactKeyboardEvent) => {
    const steps: Record<string, number> = {
      ArrowLeft: -1, ArrowRight: 1, ArrowUp: -7, ArrowDown: 7
    }
    const by = steps[e.key]
    if (by === undefined) return
    e.preventDefault()
    const target = dayRefs.current[index + by]
    target?.focus()
    if (target) set({ date: target.dataset.date || '' })
  }

  // A press on the panel's own inert parts — the month title, the
  // padding, a greyed Clear or OK — keeps the focus where it was:
  // prevented, the mousedown does not move it to <body>, where the
  // boxes would go deaf. (Those buttons are greyed with
  // aria-disabled and refuse the press themselves for the same
  // reason a neighbour's day is: a disabled button would be
  // invisible to the page here, and the browser would blur the
  // box the focus was in.)
  const holdFocus = (e: ReactMouseEvent) => e.preventDefault()
  const panelMouseDown = (e: ReactMouseEvent) => {
    if (!(e.target as HTMLElement).closest('button, input')) e.preventDefault()
  }

  // The month header's « ‹ › »: a year or a month back or on.
  const jump = (by: number) => setView(shiftMonth(view.year, view.month, by))

  // One day of the grid: a button for the month shown. A
  // neighbour's day, filling the grid out, is shown and not
  // pickable: dimmed, no tab stop, no keys. It is not a disabled
  // button — the browser would then deliver none of the press to
  // the page and move the focus to <body>, deafening the boxes —
  // but stops the press itself, so the focus stays where it was.
  const day = (cell: CalendarDay, index: number) => {
    const date = iso(cell)
    const classes = ['dt-day']
    if (date === today) classes.push('dt-day-today')
    if (date === parts.date) classes.push('dt-day-selected')
    return (
      <td key={date}>
        <button
          ref={cell.current ? el => { dayRefs.current[index] = el } : undefined}
          type="button"
          className={classes.join(' ')}
          aria-disabled={cell.current ? undefined : true}
          tabIndex={cell.current && cell.day === tabDay ? 0 : -1}
          data-date={cell.current ? date : undefined}
          aria-label={`${months[cell.month - 1]} ${cell.day}, ${cell.year}`}
          aria-pressed={date === parts.date}
          onMouseDown={cell.current ? undefined : holdFocus}
          onFocus={cell.current ? () => setFocusDay(cell.day) : undefined}
          onClick={cell.current ? () => set({ date }) : undefined}
          onKeyDown={cell.current ? dayKey(index) : undefined}
        >
          {cell.day}
        </button>
      </td>
    )
  }

  return (
    <div
      role="dialog"
      aria-label={label}
      className="dt-panel"
      onMouseDown={panelMouseDown}
      style={{
        position: 'absolute',
        top: '100%',
        left: 0,
        zIndex: 10,
        marginTop: '0.25rem',
        padding: '0.5rem',
        border: '1px solid var(--border)',
        borderRadius: '6px',
        background: 'var(--bg)',
        boxShadow: '0 2px 8px rgba(0,0,0,0.2)'
      }}
    >
      <label className="dt-row">
        <span>Date</span>
        <input
          className="dt-date"
          type="text"
          // eslint-disable-next-line jsx-a11y/no-autofocus
          autoFocus
          placeholder="YYYY-MM-DD"
          spellCheck={false}
          autoComplete="off"
          value={texts.date}
          aria-invalid={invalid('date')}
          onChange={e => type('date', e.target.value)}
          onBlur={() => blur('date')}
          onFocus={boxFocus}
          onClick={boxClick}
          onKeyDown={boxKey('date')}
        />
      </label>
      <div className="dt-calendar">
        <div className="dt-cal-head">
          <button type="button" aria-label="Previous year"
            onClick={() => jump(-12)}>«</button>
          <button type="button" aria-label="Previous month"
            onClick={() => jump(-1)}>‹</button>
          <span className="dt-cal-title" aria-live="polite">
            {months[view.month - 1]} {view.year}
          </span>
          <button type="button" aria-label="Next month"
            onClick={() => jump(1)}>›</button>
          <button type="button" aria-label="Next year"
            onClick={() => jump(12)}>»</button>
        </div>
        <table className="dt-grid">
          <thead>
            <tr>
              {weekdays.map(([short, full]) =>
                <th key={short} scope="col" abbr={full}>{short}</th>)}
            </tr>
          </thead>
          <tbody>
            {[0, 1, 2, 3, 4, 5].map(row => (
              <tr key={row}>
                {grid.slice(row * 7, row * 7 + 7).map((cell, i) =>
                  day(cell, row * 7 + i))}
              </tr>
            ))}
          </tbody>
        </table>
      </div>
      <div className="dt-time" role="group" aria-label="Time">
        <span className="dt-time-title">Time</span>
        {units.map(({ key, name }) => (
          <label key={key} className="dt-unit">
            <span>{name}</span>
            <input
              className="dt-unit"
              type="text"
              data-unit={key}
              inputMode="numeric"
              maxLength={2}
              spellCheck={false}
              autoComplete="off"
              value={texts[key]}
              aria-invalid={invalid(key)}
              onChange={e => type(key, e.target.value)}
              onBlur={() => blur(key)}
              onFocus={boxFocus}
              onClick={boxClick}
              onKeyDown={boxKey(key)}
            />
          </label>
        ))}
        <div className="dt-meridiem" role="group" aria-label="AM or PM">
          <button type="button" className="dt-am" aria-pressed={!pm}
            onClick={() => setPm(false)}>AM</button>
          <button type="button" className="dt-pm" aria-pressed={pm}
            onClick={() => setPm(true)}>PM</button>
        </div>
      </div>
      <div className="dt-footer">
        {clearable && (
          <button type="button" className="dt-clear"
            aria-disabled={parts.date === '' || undefined}
            onMouseDown={parts.date === '' ? holdFocus : undefined}
            onClick={() => { if (parts.date !== '') clearDate() }}
          >Clear</button>
        )}
        <button type="button" onClick={onCancel}>Cancel</button>
        <button type="button" aria-disabled={held || undefined}
          onMouseDown={held ? holdFocus : undefined}
          onClick={confirm}>OK</button>
      </div>
    </div>
  )
}

interface DateTimePickerProps {
  value: unknown               // the form's value: wire shape, '' or null
  onChange: (wire: string) => void
  label?: string               // the field label: names trigger and dialog
  // A field that must have a value offers no Clear, and its OK
  // waits until it has a date: clearing it submits null, which the
  // backend rejects.
  clearable?: boolean
}

export default function DateTimePicker({
  value, onChange, label = '', clearable = true
}: DateTimePickerProps) {
  // Only a string is a value (null is the wire's empty; a bare
  // nil arrives as []).
  const committed = typeof value === 'string' ? value : ''
  const [open, setOpen] = useState(false)
  // `open` as the handlers see it. Two of them can fire for one
  // close — the outside mousedown, then the focus it moves — and
  // the state has not caught up between them.
  const openRef = useRef(false)
  const [draft, setDraft] = useState('')
  // The clock as the panel opens — today's date and the time —
  // read once per open so that the boxes hold still: what an
  // unset field is filled with, and the time a cleared date falls
  // back to.
  const [now, setNow] = useState<PickerParts>(() => nowParts())
  // Whether the panel has reported an edit since it opened. A
  // dismiss keeps what was edited; a panel only opened and looked
  // at changes nothing.
  const touchedRef = useRef(false)
  const wrapRef = useRef<HTMLDivElement | null>(null)
  const btnRef = useRef<HTMLButtonElement | null>(null)

  // OK, Cancel and Escape share this: apply or drop first, then
  // dismiss and hand focus back to the trigger.
  const close = () => {
    if (!openRef.current) return
    openRef.current = false
    setOpen(false)
    btnRef.current?.focus()
  }

  const ok = () => {
    onChange(toWireDateTime(draft))
    close()
  }

  // Every other close — an outside mousedown, the trigger again,
  // focus tabbing out of the wrapper — keeps what was edited and
  // leaves the focus where it is going.
  const dismiss = () => {
    if (!openRef.current) return
    openRef.current = false
    const wire = dismissCommit(draft, committed, touchedRef.current)
    if (wire !== null) onChange(wire)
    setOpen(false)
  }

  const show = () => {
    openRef.current = true
    touchedRef.current = false
    const clock = nowParts()
    setNow(clock)
    setDraft(openingDraft(value, clock))
    setOpen(true)
  }

  // Focus leaving the wrapper (Tab past OK) closes the panel as an
  // outside click does; a move among the panel's own controls and
  // the trigger does not. The wrapper's onBlur is React's, which
  // bubbles like focusout: it reports every focus loss below it,
  // with where the focus is going. A null relatedTarget is focus
  // leaving the window, or a click on nothing: not a Tab, and the
  // mousedown listener owns the second.
  const focusOut = (e: ReactFocusEvent<HTMLDivElement>) => {
    const to = e.relatedTarget
    if (to instanceof Node && !e.currentTarget.contains(to)) dismiss()
  }

  // Close on any mousedown outside this picker's wrapper (trigger
  // AND panel), registered while open, removed on close. The
  // keydown twin is Escape's one owner: it works from the boxes,
  // the grid, the buttons, and the trigger alike.
  useEffect(() => {
    if (!open) return
    const onMouseDown = (e: MouseEvent) => {
      if (wrapRef.current
          && !wrapRef.current.contains(e.target as Node)) {
        dismiss()
      }
    }
    const onKeyDown = (e: KeyboardEvent) => {
      if (e.key === 'Escape') close()
    }
    document.addEventListener('mousedown', onMouseDown)
    document.addEventListener('keydown', onKeyDown)
    return () => {
      document.removeEventListener('mousedown', onMouseDown)
      document.removeEventListener('keydown', onKeyDown)
    }
  }, [open, draft, committed, onChange])

  const dialogLabel = label ? `${label} — date and time` : 'Date and time'
  // How the committed value reads on the trigger and in its name: the
  // user's Timestamp Format (Settings), read at render. The wire value
  // itself — committed — stays what the panel opens on and what the
  // gate below is on, so an unset field still reads "not set".
  const shown = formatTimestamp(committed, getTimestampFormat())

  return (
    <div
      ref={wrapRef}
      onBlur={focusOut}
      style={{
        position: 'relative', display: 'inline-block', maxWidth: '100%'
      }}
    >
      <button
        ref={btnRef}
        type="button"
        title="Pick a date and time"
        aria-haspopup="dialog"
        aria-expanded={open}
        aria-label={label ? `${label}: ${committed ? shown : 'not set'}` : undefined}
        onClick={open ? dismiss : show}
        style={{
          maxWidth: '100%',
          textAlign: 'left',
          ...(committed ? {} : { color: 'var(--muted)' })
        }}
      >
        📅 {committed ? shown : 'Pick a date and time…'}
      </button>
      {open && (
        <DateTimePanel
          label={dialogLabel}
          draft={draft}
          now={now}
          onDraft={picker => { touchedRef.current = true; setDraft(picker) }}
          onOk={ok}
          onCancel={close}
          clearable={clearable}
        />
      )}
    </div>
  )
}
