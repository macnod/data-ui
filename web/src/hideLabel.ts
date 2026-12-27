// hideLabel — the frontend's one reader of the :ui :hide-label wire
// value (the backlog item "Scoped :hide-label values").
//
// Pure and dependency-free, so hideLabel.test.mjs runs it on plain
// objects (the formRoles.ts / formFocus.ts pattern). No React, no
// fetch, no App state. FieldRow in App.tsx asks it, and so does each
// surface's form-no-labels computation — always with the form that is
// actually on screen.
//
// The wire contract (fe-fields passes :ui through verbatim, and only
// t and nil are JSON-boolean keys):
//   true                      — the legacy :hide-label t: hidden on
//                               every form. Kept as true, never
//                               rewritten to "everywhere", so an
//                               older bundle (which hid on a strict
//                               === true) still hides it.
//   'add' | 'update' | 'view' — hidden on that one form alone.
//   'everywhere'             — hidden on every form.
//   false                     — an explicit :hide-label nil: shown.
//   absent                    — shown.
// Only the exact lowercase scoped strings match. Anything else —
// null, a legacy [], a non-string, a misspelled or uppercase word —
// reads as SHOWN: an unknown wire value must never lose a label, and
// an older bundle meeting a new keyword shows it for the same
// reason. Mirrors label-hidden-on-form-p in lisp/model.lisp.

// The form a FieldRow renders for — the *forms* keys of the list
// envelope (openFieldForm in App.tsx for the main form, 'add-form'
// for the region panel, 'view-form' for the region's expanded row
// and the page body).
export type FieldForm = 'add-form' | 'update-form' | 'view-form'

// T when FIELD's label (and, riding it, its :help icon) is hidden on
// FORM. FIELD is read structurally so a stale or corrupt entry still
// answers — shown.
export function labelHidden(
  field: { 'hide-label'?: unknown } | null | undefined,
  form: FieldForm
): boolean {
  const value = field?.['hide-label']
  if (value === true || value === 'everywhere') return true
  if (value === 'add') return form === 'add-form'
  if (value === 'update') return form === 'update-form'
  if (value === 'view') return form === 'view-form'
  return false
}
