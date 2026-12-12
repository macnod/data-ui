// formFocus — the "cursor in first field" rule for the open record
// form (the backlog item "Cursor in first field on Edit forms").
//
// Pure and DOM-free, so formFocus.test.mjs runs it on plain objects
// (the region.ts / chipNav.ts pattern): the caller hands it the
// form's value controls in document order and it names the one that
// should take the caret. No React, no DOM. The DOM side — the
// selector, focus(), the caret — is the effect in App.tsx.
//
// The rule: the FIRST control in document order that takes typing
// and is enabled. "Takes typing" means a <textarea>, or an <input>
// in a single-line text state (text, search, url, tel, email,
// password). Everything else is skipped, never chosen, because a
// caret cannot live in it and stray keys change it: a checkbox or
// radio takes no letters but Space toggles (or picks) it, letters
// type-ahead into a select, and Enter or Space on a file input
// opens the picker. So on the built-in :settings edit form the
// cursor lands in Real Name, not on Dark Mode, and on :styling in
// the Value textarea, not the Slot select. A form with no such
// control returns null: nothing to type into, so nothing gets the
// cursor.

// What the rule needs to know about a candidate. The control
// elements satisfy it, and a test passes a plain object.
export interface FieldControl {
  tagName: string
  // The <input> state, lowercased as the DOM reports it. Absent on
  // a test's non-input object.
  type?: string
  disabled?: boolean
}

// <input> states that take a caret — typed text lands in them. The
// date and number pickers are not here: they have their own key
// handling, and no widget renders them today.
const TEXT_INPUT_TYPES = new Set([
  'text', 'search', 'url', 'tel', 'email', 'password'])

// True when a focused EL receives typed text.
export function takesTyping(el: FieldControl): boolean {
  const tag = el.tagName.toUpperCase()
  if (tag === 'TEXTAREA') return true
  if (tag !== 'INPUT') return false
  return TEXT_INPUT_TYPES.has(
    String(el.type ?? 'text').toLowerCase())
}

// The first enabled control in CONTROLS (document order) that
// takes typing, or null when there is none.
export function firstTextFieldControl<T extends FieldControl>(
  controls: readonly T[]
): T | null {
  for (const el of controls) {
    if (el.disabled === true) continue
    if (takesTyping(el)) return el
  }
  return null
}
