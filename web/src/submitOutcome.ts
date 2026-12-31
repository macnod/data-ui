// submitOutcome — what the screen does once a form submit has come
// back successfully (the backlog item "Update button returns to view
// form").
//
// Pure and DOM-free, so submitOutcome.test.mjs runs it on plain
// values (the actionOutcome.ts / formFocus.ts pattern): submitForm
// in App.tsx hands it three facts about the request that just
// succeeded, and it names the continuation. No React, no fetch — the
// state updates stay in App.tsx (submitForm's local `settle` performs
// what is named here). Three outcomes:
//
// - 'landing': the Settings strip. returnToLanding, exactly as every
//   successful save there landed before — it closes the form and
//   triggers its own landing fetch.
// - 'reopen-view': a successful POST /api/update on a type that
//   declares a view form. The updated record is reopened by id in
//   view mode through openEditForm — the saved values, the Edit
//   button, a declared child region — with the list refreshed behind
//   it.
// - 'close': everything else — the Add form's Submit, the two-phase
//   file path (an /api/insert on either form), and an update on a
//   type with no view form, which has no view surface to land on.
//   The form closes and the list refreshes, as every successful
//   submit landed before.
//
// The facts answer what the request did, never how the form was
// labelled: `updated` is true exactly when /api/update was posted, and
// `hasViewForm` is the /api/list envelope's own declaration (an
// absent view-form means no view surface and no fallback).

export type SubmitOutcome = 'landing' | 'reopen-view' | 'close'

export interface SubmitFacts {
  settings: boolean    // the Settings strip (viewMode === 'settings')
  updated: boolean     // this request was POST /api/update on the open record
  hasViewForm: boolean // the type's /api/list envelope declares view-form
}

export function submitOutcome(facts: SubmitFacts): SubmitOutcome {
  if (facts.settings) return 'landing'
  if (facts.updated && facts.hasViewForm) return 'reopen-view'
  return 'close'
}
