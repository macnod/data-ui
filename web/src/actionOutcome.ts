// actionOutcome — what the open record form does once a button's
// POST /api/actions has come back (the backlog item "Syntax check").
//
// Pure and DOM-free, so actionOutcome.test.mjs runs it on plain
// objects (the publicLink.ts / formFocus.ts pattern): handleAction in
// App.tsx hands it the response's ok flag and the body parsed once,
// and it names the continuation. No React, no fetch — the state
// updates stay in App.tsx. Three outcomes:
//
// - 'keep-open': a synchronous hook answered with "keep-open": true.
//   It changed nothing the form must reload (the built-in
//   :check-model only writes its own status companion), so the form
//   stays open with every unsaved edit intact — no close, and no
//   re-open, which would re-fetch the saved row and overwrite what
//   the user typed. nextStatus is what the status companion shows in
//   place: the backend's verdict, the "failed: …" spelling included.
// - 'close': a synchronous "complete" without the flag. The action
//   changed the record under the form (e.g. :spawn closed it and
//   spawned a successor); the form closes rather than sit on stale
//   history and invite edits.
// - 'reopen': everything else — an HTTP error, a synchronous
//   "failed", an async "accepted", or a body that is not JSON. The
//   re-opened form is where the failure message shows and where the
//   running-status spinner / 3s poll live.
//
// The flag is honored only on a synchronous answer. An async hook's
// worker owns the status column, so "async": true re-opens as before
// whatever else the body carries.

export type ActionOutcome =
  | { kind: 'keep-open'; nextStatus: string }
  | { kind: 'close' }
  | { kind: 'reopen' }

// The status-companion text for a keep-open answer: the same string
// be-action wrote to the column — "failed: <message>" on a failed
// verdict (an absent message leaves "failed: "), otherwise the status
// as it came.
function keepOpenStatus(result: any): string {
  if (result.status === 'failed') {
    return `failed: ${result.message ?? ''}`
  }
  return String(result.status ?? '')
}

export function actionOutcome(resOk: boolean, body: any): ActionOutcome {
  // An HTTP error never acts on its body, whatever it carries: only
  // a 2xx response's result is read.
  const result = resOk ? body?.result : undefined
  if (result?.['keep-open'] === true && !result?.async) {
    return { kind: 'keep-open', nextStatus: keepOpenStatus(result) }
  }
  if (result?.status === 'complete') {
    return { kind: 'close' }
  }
  return { kind: 'reopen' }
}
