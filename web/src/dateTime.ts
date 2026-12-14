// The two shapes of a date-time value at the picker boundary.
// Import-free by design: the node tests import the transpiled
// module from a data: URL.
//
//   wire:   YYYY-MM-DDTHH:MM:SS — the only shape the backend
//           accepts (*timestamp-regex*, lisp/data-ui.lisp), and
//           the only shape it returns
//   picker: a datetime-local value — the HTML "normalized" local
//           date and time string, the SHORTEST form, so zero
//           seconds are omitted: YYYY-MM-DDTHH:MM
//
// Form state always holds the wire shape: submitForm's update
// diff compares it with the loaded record, and both payload paths
// (main form and region panel) send it untouched.

const minuteOnly = /^\d{4}-\d{2}-\d{2}T\d{2}:\d{2}$/
const zeroSeconds = /^(\d{4}-\d{2}-\d{2}T\d{2}:\d{2}):00$/

// Picker → wire: pad the minute-only form. Everything else passes
// through — the empty string of a cleared picker, and a value that
// already carries seconds.
export function toWireDateTime(picker: string): string {
  return minuteOnly.test(picker) ? `${picker}:00` : picker
}

// Wire → picker: only a string reaches the input (null is the
// wire's empty). Zero seconds go out in the picker's own shortest
// form so the DOM value equals the value prop — React assigns
// node.value whenever the two differ.
export function toPickerValue(wire: unknown): string {
  if (typeof wire !== 'string') return ''
  return wire.replace(zeroSeconds, '$1')
}

// What a dismiss of the picker panel commits. OK applies the
// draft as it stands (toWireDateTime, '' included); Cancel drops
// it. Every other close — a mousedown outside the panel, the
// trigger again — keeps a finished pick: a user who picks a time
// and goes straight to the form's Submit must not lose it. An
// empty draft is OK's alone, though — the control reports a
// cleared field and a half-typed one the same way, so a dismiss
// never clears. Returns the wire value to commit, or null when
// the form's value is to stay as it is.
export function dismissCommit(
  draft: string, committed: unknown
): string | null {
  if (draft === '') return null
  const wire = toWireDateTime(draft)
  const standing = typeof committed === 'string' ? committed : ''
  return wire === standing ? null : wire
}
