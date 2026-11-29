// ChipPicker — chip-filter picker for list views.
//
// Cell chips only exist for values on the current page; this
// control is how you name a value that is not on the page. One
// compact icon per chip-eligible field in the filter bar; click
// expands a dropdown over the field's full palette
// (=allowed-values= from /api/list — the same palette the
// edit-form CheckboxList uses).
//
// Purely presentational, same split as CheckboxList: props in,
// no fetch. Toggling a value calls the caller's onToggle (App
// passes toggleChipFilter); the refetch flows through the
// existing listFilters effect. Every toggle applies at once and
// the panel stays open — several picks per open, the
// ColumnsPicker rule. The panel outlives the refetch: App swaps
// the list envelope only when the response arrives, so the
// filter bar and the open panel stay mounted meanwhile.
//
// Four ways to close: a mousedown outside the wrapper, the
// trigger button again, Escape, and the × beside the label.
// Escape and the × also return focus to the trigger — whatever
// held focus is unmounting, and without that the focus drops to
// <body> and the next Tab restarts at the top of the page. The
// two click closes leave focus where the click put it. Every
// close leaves the filter standing.
//
// The search box is conditional (showPickerSearch): it renders
// once the full option set — selected ∪ palette, the
// CheckboxList count — reaches SEARCH_THRESHOLD or overflows
// RENDER_CAP (9 values, with today's constants). Counting the
// full set and not the rows on show is what keeps the box from
// flickering as values are toggled. "N more — type to narrow"
// can never show without the box: a hidden remainder means more
// than RENDER_CAP palette values, which turns the box on.
//
// Component structure (click-outside contract):
//
//   wrapper (position: relative)          ← wrapRef
//     button (icon)                       ← btnRef, the rest control
//     panel (position: absolute)
//       header (label + × Close)
//       input (Search…)                   ← shown conditionally
//       pinned selected rows (never capped, never filtered)
//       capped unselected match window
//       "N more — type to narrow"
//
// The document-level mousedown listener ignores events inside
// wrapperRef (button AND panel): a mousedown on a panel row
// must not close before the row's click dispatches, and
// clicking the search input to re-focus it must not close
// either. mousedown (not click) so closing removes the
// listener before the same interaction's click arrives and
// re-toggles the button.
//
// Escape has one owner: the keydown twin of that document
// listener, registered and removed with it. The search input
// no longer always exists, and a document listener closes the
// panel whether focus sits in the input, on the trigger, or
// nowhere in particular (browsers that do not focus a button on
// click).

import { useEffect, useRef, useState } from 'react'
import { SEARCH_THRESHOLD } from './CheckboxList'
import { showPickerSearch } from './pickerSearch'

// Maximum unselected matches rendered at once — the
// alphabetical head of the match set (CheckboxList's RENDER_CAP
// idea, smaller because this is a dropdown, not a form
// section). A constant, not a prop and not a model key.
const RENDER_CAP = 8

interface ChipPickerProps {
  label: string
  options: string[]
  selected: string[]
  open: boolean
  onOpenChange: (open: boolean) => void
  onToggle: (value: string) => void
}

function ChipPicker({ label, options, selected, open,
                      onOpenChange, onToggle }: ChipPickerProps) {
  const [query, setQuery] = useState('')
  const wrapRef = useRef<HTMLDivElement | null>(null)
  const btnRef = useRef<HTMLButtonElement | null>(null)

  // Escape and the × share this: dismiss, then hand focus back
  // to the trigger — the element that held focus is unmounting.
  const close = () => {
    onOpenChange(false)
    btnRef.current?.focus()
  }

  // Close on any mousedown outside this picker's wrapper
  // (button + panel; the panel is a different element from the
  // button, so a button-only stopPropagation would not cover
  // it). Registered while open, removed on close. The keydown
  // twin is Escape's one owner (see the header).
  useEffect(() => {
    if (!open) return
    const onMouseDown = (e: MouseEvent) => {
      if (wrapRef.current
          && !wrapRef.current.contains(e.target as Node)) {
        onOpenChange(false)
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
  }, [open, onOpenChange])

  const trimmed = query.trim().toLowerCase()
  const selectedSet = new Set(selected)

  // Pinned section: selected values in full — never filtered,
  // never capped (CheckboxList's rule). A selected value
  // alphabetically past the unselected window must still be
  // clickable here, or toggle-off fails for exactly the values
  // the cap hides.
  const pinned = [...selected].sort((a, b) => a.localeCompare(b))

  // Unselected window: case-insensitive substring match on the
  // raw label, sorted (localeCompare), then capped.
  const unselected = options
    .filter(o => !selectedSet.has(o))
    .sort((a, b) => a.localeCompare(b))

  // The box earns its place only once the full option set is
  // too big to show flat. The count is selected ∪ palette —
  // CheckboxList's number, never the rows currently on show —
  // so picking a value cannot flip the box off (a 9-value
  // palette read against the unselected rows would lose its box
  // at the first pick: 9 unselected become 8).
  const showSearch = showPickerSearch(
    selectedSet.size + unselected.length, SEARCH_THRESHOLD, RENDER_CAP)

  // A query narrows only while its box is on show: one left
  // over from an earlier open must not filter through a hidden
  // input (the palette can drop under the threshold between
  // two opens — a deleted row, a changed :ui :options).
  const narrowed = showSearch ? trimmed : ''
  const matching = narrowed
    ? unselected.filter(o => o.toLowerCase().includes(narrowed))
    : unselected
  const visible = matching.slice(0, RENDER_CAP)
  const hidden = matching.length - visible.length

  // Enter adds, never removes: toggle the first visible
  // unselected match, and only on a non-empty query — an empty
  // query plus a fat-fingered Enter must not silently filter
  // to whichever value sorts first. Deliberately not
  // Enter-reachable on the pinned section; mouse on the pinned
  // row or the filter-bar × un-picks. The panel stays open: the
  // query holds, the value moves to the pinned section, and the
  // next Enter adds the new first match.
  const onSearchKeyDown = (e: React.KeyboardEvent) => {
    if (e.key === 'Enter') {
      if (trimmed && visible.length > 0) {
        onToggle(visible[0])
      }
    }
  }

  // A row click toggles its value and leaves the panel open:
  // the pick applies at once (the refetch rides the listFilters
  // effect) and the next pick is one click away.
  const row = (val: string, isPinned: boolean) => (
    <button
      key={val}
      type="button"
      className={isPinned ? 'chip chip-active' : 'chip'}
      onClick={() => onToggle(val)}
      style={{ textAlign: 'left' }}
    >{val}</button>
  )

  return (
    <div ref={wrapRef} style={{ position: 'relative' }}>
      <button
        ref={btnRef}
        type="button"
        title={`Filter by ${label}`}
        aria-label={`Filter by ${label}`}
        aria-expanded={open ? 'true' : 'false'}
        onClick={() => onOpenChange(!open)}
        style={{ padding: '0.25rem 0.5rem' }}
      >🏷</button>
      {open && (
        <div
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
            gap: '0.25rem',
            minWidth: '14rem',
            maxHeight: '18rem',
            overflowY: 'auto',
            boxShadow: '0 2px 8px rgba(0,0,0,0.2)'
          }}
        >
          {/* Header: the label, and the × that only closes —
              the picks, the query, and the filter all stand. */}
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
              onClick={close}
            >×</button>
          </div>
          {showSearch && (
            <input
              type="text"
              // eslint-disable-next-line jsx-a11y/no-autofocus
              autoFocus
              value={query}
              onChange={e => setQuery(e.target.value)}
              onKeyDown={onSearchKeyDown}
              placeholder="Search…"
              style={{ padding: '0.35rem 0.5rem' }}
            />
          )}
          {pinned.length > 0 && (
            <div style={{
              display: 'flex', flexWrap: 'wrap', gap: '0.25rem'
            }}>
              {pinned.map(v => row(v, true))}
            </div>
          )}
          <div style={{
            display: 'flex', flexWrap: 'wrap', gap: '0.25rem'
          }}>
            {visible.map(v => row(v, false))}
          </div>
          {hidden > 0 && (
            <div style={{
              color: 'var(--muted)', fontSize: '0.85em'
            }}>
              {hidden} more — type to narrow
            </div>
          )}
          {matching.length === 0 && (
            <div style={{
              color: 'var(--muted)', fontSize: '0.85em'
            }}>
              No matching values
            </div>
          )}
        </div>
      )}
    </div>
  )
}

export default ChipPicker
