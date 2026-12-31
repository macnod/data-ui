// DateRangePicker — the compact list-toolbar range control for a
// timestamp field declared :filter-with :date. It is presentational:
// App owns the active state and the request; this component owns only
// the open panel's draft and its edit-touched flag.
//
// A preset applies immediately and leaves the panel open. Typed text
// applies only after an edit, on Enter in either box or on a dismiss
// that is not Escape / ×. Escape and × discard an unapplied draft;
// outside mousedown, the trigger, and focus exit apply a touched,
// complete valid pair. There is deliberately no month grid and no
// OK / Cancel footer in v1.

import { useCallback, useEffect, useRef, useState } from 'react'
import {
  DATE_PRESETS, DATE_PRESET_LABELS, dateRangePresetRange,
  normalizeDateRange, readPickerText, resolveDateFilterState, todayDate
} from './dateTime'
import type { DateFilterState, DatePreset } from './dateTime'

export interface DateRangePickerProps {
  label: string
  value: DateFilterState | null
  open: boolean
  onOpenChange: (open: boolean) => void
  onApply: (range: DateFilterState) => void
  // Optional clock reading, useful for deterministic markup tests. The
  // app leaves it absent and the browser's civil today is used.
  today?: string
}

export function DateRangePicker({
  label, value, open, onOpenChange, onApply, today: todayProp
}: DateRangePickerProps) {
  const today = todayProp ?? todayDate()
  const opening = resolveDateFilterState(value, today)
  const [from, setFrom] = useState(opening?.from ?? '')
  const [to, setTo] = useState(opening?.to ?? '')
  const touchedRef = useRef(false)
  const wrapRef = useRef<HTMLDivElement | null>(null)
  const btnRef = useRef<HTMLButtonElement | null>(null)

  // Opening (and an external applied-state change) replaces the draft
  // from the last applied range. Typing alone does not change `value`,
  // so it never gets reset underneath the user.
  useEffect(() => {
    if (!open) return
    const range = resolveDateFilterState(value, today)
    setFrom(range?.from ?? '')
    setTo(range?.to ?? '')
    touchedRef.current = false
  }, [open, value, today])

  const applyTyped = useCallback((): boolean => {
    const range = normalizeDateRange(from, to)
    if (!range) return false
    onApply(range)
    touchedRef.current = false
    return true
  }, [from, to, onApply])

  const close = useCallback((commit: boolean, returnFocus: boolean) => {
    if (commit && touchedRef.current) applyTyped()
    // Any close discards an invalid, incomplete, reversed, or untouched
    // draft. Reopening starts again from the last applied state.
    touchedRef.current = false
    onOpenChange(false)
    if (returnFocus) btnRef.current?.focus()
  }, [applyTyped, onOpenChange])

  useEffect(() => {
    if (!open) return
    const onMouseDown = (event: MouseEvent) => {
      if (wrapRef.current
          && !wrapRef.current.contains(event.target as Node)) {
        close(true, false)
      }
    }
    const onKeyDown = (event: KeyboardEvent) => {
      if (event.key === 'Escape') {
        event.preventDefault()
        close(false, true)
      }
    }
    document.addEventListener('mousedown', onMouseDown)
    document.addEventListener('keydown', onKeyDown)
    return () => {
      document.removeEventListener('mousedown', onMouseDown)
      document.removeEventListener('keydown', onKeyDown)
    }
  }, [open, close])

  const choosePreset = (preset: DatePreset) => {
    const range = dateRangePresetRange(preset, today)
    setFrom(range.from)
    setTo(range.to)
    // A preset is an applied value, not an edited draft. The next close
    // therefore cannot commit it a second time.
    touchedRef.current = false
    onApply({ preset })
  }

  const onBoxKeyDown = (event: React.KeyboardEvent<HTMLInputElement>) => {
    if (event.key !== 'Enter') return
    event.preventDefault()
    if (touchedRef.current) applyTyped()
  }

  const onWrapperBlur = (event: React.FocusEvent<HTMLDivElement>) => {
    const next = event.relatedTarget as Node | null
    if (next && wrapRef.current?.contains(next)) return
    close(true, false)
  }

  const box = (which: 'from' | 'to') => {
    const isFrom = which === 'from'
    const text = isFrom ? from : to
    const setText = isFrom ? setFrom : setTo
    const state = readPickerText('date', text)
    return (
      <label style={{ display: 'flex', flexDirection: 'column', gap: '0.2rem' }}>
        <span>{isFrom ? 'From' : 'To'}</span>
        <input
          type="text"
          aria-label={`${label} ${isFrom ? 'From' : 'To'}`}
          placeholder="YYYY-MM-DD"
          value={text}
          aria-invalid={state === 'invalid' ? 'true' : 'false'}
          onChange={event => {
            setText(event.target.value)
            touchedRef.current = true
          }}
          onKeyDown={onBoxKeyDown}
          style={{ padding: '0.35rem 0.5rem', minWidth: '8rem' }}
        />
      </label>
    )
  }

  return (
    <div ref={wrapRef} style={{ position: 'relative' }}
      onBlur={onWrapperBlur}>
      <button
        ref={btnRef}
        type="button"
        className="date-range-trigger"
        title={`Filter by ${label}`}
        aria-label={`Filter by ${label}`}
        aria-expanded={open ? 'true' : 'false'}
        aria-haspopup="dialog"
        onClick={() => open ? close(true, false) : onOpenChange(true)}
        style={{ padding: '0.25rem 0.5rem', minWidth: '2rem' }}
      >📅</button>
      {open && (
        <div
          role="dialog"
          aria-label={`${label} date range`}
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
            minWidth: '18rem',
            boxShadow: '0 2px 8px rgba(0,0,0,0.2)'
          }}
        >
          <div style={{
            display: 'flex', alignItems: 'center',
            justifyContent: 'space-between'
          }}>
            <span style={{ color: 'var(--muted)' }}>{label}</span>
            <button
              type="button"
              className="chip-x"
              aria-label="Close"
              title="Close"
              onClick={() => close(false, true)}
            >×</button>
          </div>
          <div style={{ display: 'flex', flexWrap: 'wrap', gap: '0.25rem' }}>
            {DATE_PRESETS.map(preset => (
              <button
                key={preset}
                type="button"
                className={value && 'preset' in value
                  && value.preset === preset ? 'chip chip-active' : 'chip'}
                onClick={() => choosePreset(preset)}
              >{DATE_PRESET_LABELS[preset]}</button>
            ))}
          </div>
          <div style={{ display: 'flex', gap: '0.5rem', flexWrap: 'wrap' }}>
            {box('from')}
            {box('to')}
          </div>
        </div>
      )}
    </div>
  )
}

export default DateRangePicker
