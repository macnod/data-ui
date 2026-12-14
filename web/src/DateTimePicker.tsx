// DateTimePicker — the :widget :date-time editor for a :type
// :timestamp field (the compiler enforces the pairing).
//
// A trigger button shows the committed value, verbatim in the
// wire's YYYY-MM-DDTHH:MM:SS. Clicking opens a small panel under
// it: the native datetime-local input (step=1, so an existing :37
// is visible and editable rather than hidden) over an OK / Cancel
// footer. The input edits a DRAFT — nothing reaches the form until
// the panel closes — which is what gives the two buttons their
// work (Donnie's Note "OK or Select button"):
//
//   OK     applies the draft as it stands: a value, or '' — the
//          one way to clear the field (on Edit that submits null).
//          Enter in the input is OK.
//   Cancel drops the draft. Escape is Cancel.
//   any other close (a mousedown outside the panel, the trigger
//          again): a finished pick is kept — a user who picks a
//          time and goes straight to the form's Submit must not
//          lose it — and an empty draft is not. dismissCommit in
//          dateTime.ts owns the rule.
//
// Zone-naive: what is picked is what is stored — no conversion to
// or from browser-local time. dateTime.ts owns the two shapes
// (wire in the form state, picker in the input); form state stays
// wire-shaped, so every submit path is untouched.
//
// Component structure (the ChipPicker / ColumnsPicker anatomy):
//
//   wrapper (position: relative)          ← wrapRef
//     button (trigger)                    ← btnRef
//     panel (position: absolute, role=dialog)
//       input (datetime-local)            ← the draft, autoFocus
//       footer: Cancel, OK
//
// The document-level mousedown listener ignores events inside
// wrapRef (trigger AND panel), registered while open and removed
// on close; mousedown (not click) so closing removes the listener
// before the same interaction's click arrives. It is registered
// against the draft and the value of the latest render — the
// effect's dependencies — so an outside click judges what the
// input shows now.
//
// OK, Cancel and Escape close through one close() that hands focus
// back to the trigger — whatever held focus is unmounting, and
// without that the focus drops to <body> and the next Tab restarts
// at the top of the page. The outside click leaves focus where the
// click put it.
//
// No blur close: on several browsers the native calendar popup
// takes focus from the input when it opens, and a blur close would
// tear the panel down under it.

import { useEffect, useRef, useState } from 'react'
import { dismissCommit, toPickerValue, toWireDateTime } from './dateTime'

// The panel alone — trigger, listeners and draft state live in
// DateTimePicker. Presentational, so its markup renders without a
// DOM (the node test's server render).
export function DateTimePanel({ label, draft, onDraft, onOk, onCancel }: {
  label: string
  draft: string
  onDraft: (picker: string) => void
  onOk: () => void
  onCancel: () => void
}) {
  return (
    <div
      role="dialog"
      aria-label={label}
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
        display: 'flex',
        flexDirection: 'column',
        gap: '0.5rem',
        width: 'max-content',
        boxShadow: '0 2px 8px rgba(0,0,0,0.2)'
      }}
    >
      <input
        type="datetime-local"
        step={1}
        // eslint-disable-next-line jsx-a11y/no-autofocus
        autoFocus
        value={draft}
        onChange={e => onDraft(e.target.value)}
        onKeyDown={e => {
          if (e.key === 'Enter') {
            e.preventDefault()
            onOk()
          }
        }}
        style={{ maxWidth: '100%' }}
      />
      <div style={{
        display: 'flex', justifyContent: 'flex-end', gap: '0.5rem'
      }}>
        <button type="button" onClick={onCancel}>Cancel</button>
        <button type="button" onClick={onOk}>OK</button>
      </div>
    </div>
  )
}

interface DateTimePickerProps {
  value: unknown               // the form's value: wire shape, '' or null
  onChange: (wire: string) => void
  label?: string               // the field label: names trigger and dialog
}

export default function DateTimePicker({
  value, onChange, label = ''
}: DateTimePickerProps) {
  // Only a string is a value (null is the wire's empty; a bare
  // nil arrives as []).
  const committed = typeof value === 'string' ? value : ''
  const [open, setOpen] = useState(false)
  const [draft, setDraft] = useState('')
  const wrapRef = useRef<HTMLDivElement | null>(null)
  const btnRef = useRef<HTMLButtonElement | null>(null)

  // OK, Cancel and Escape share this: apply or drop first, then
  // dismiss and hand focus back to the trigger.
  const close = () => {
    setOpen(false)
    btnRef.current?.focus()
  }

  const ok = () => {
    onChange(toWireDateTime(draft))
    close()
  }

  // Every other close: outside mousedown, the trigger again.
  const dismiss = () => {
    const wire = dismissCommit(draft, committed)
    if (wire !== null) onChange(wire)
    setOpen(false)
  }

  const show = () => {
    setDraft(toPickerValue(value))
    setOpen(true)
  }

  // Close on any mousedown outside this picker's wrapper (trigger
  // AND panel), registered while open, removed on close. The
  // keydown twin is Escape's one owner: it works from the input,
  // the buttons, and the trigger alike.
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

  return (
    <div
      ref={wrapRef}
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
        aria-label={label ? `${label}: ${committed || 'not set'}` : undefined}
        onClick={open ? dismiss : show}
        style={{
          maxWidth: '100%',
          textAlign: 'left',
          ...(committed ? {} : { color: 'var(--muted)' })
        }}
      >
        📅 {committed || 'Pick a date and time…'}
      </button>
      {open && (
        <DateTimePanel
          label={dialogLabel}
          draft={draft}
          onDraft={setDraft}
          onOk={ok}
          onCancel={close}
        />
      )}
    </div>
  )
}
