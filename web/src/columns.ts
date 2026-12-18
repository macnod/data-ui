// Column visibility — pure decisions for the list Columns
// control. Storage side effects stay in App.tsx; this module
// is the testable core. The set one render shows is
// effectiveHiddenColumns: a stored entry is the complete
// answer, and only a browser with no entry gets the model's
// default (defaultHiddenColumns).

export const columnsStorageKey =
  (model: string, type: string) =>
    `data-ui-hidden-columns:${model}:${type}`

export const deleteColumnStorageKey =
  (model: string, type: string) =>
    `data-ui-delete-column:${model}:${type}`

// One stored entry → its hidden names. Absent / corrupt /
// non-array → [] — but an absent entry (null or '') is no
// longer the all-visible spelling: its [] means "no stored
// answer", and effectiveHiddenColumns hands the render to the
// model default instead. A corrupt or non-array entry keeps
// its all-visible reading. String members only; duplicates
// pass through — the render's Set makes them harmless. Callers
// intersect with the live listFields, so names no longer in
// the schema are ignored by construction.
export const parseHiddenColumns =
  (raw: string | null): string[] => {
    if (!raw) return []
    try {
      const parsed = JSON.parse(raw)
      if (!Array.isArray(parsed)) return []
      return parsed.filter(
        (x: unknown) => typeof x === 'string')
    } catch {
      return []
    }
  }

// The model's default hidden set: the list-form fields whose :ui
// declares :hidden-by-default t, in form order. Strict === true: an
// absent key, an explicit false, and the [] a nil serializes to when
// its key is not a registered boolean all read "shown".
export const defaultHiddenColumns = (
  listForm: Record<string, any> | undefined
): string[] =>
  Object.keys(listForm || {})
    .filter(k => k !== 'hide-list')
    .filter(k => listForm![k]?.['hidden-by-default'] === true)

// The hidden set one render shows. A stored entry is the complete
// answer, parsed as today (a corrupt or non-array entry included,
// which keeps its all-visible reading), so only a browser with no
// entry (null or '') gets the model default. An undefined listForm
// means "no default here" — the Columns control does not render.
export const effectiveHiddenColumns = (
  raw: string | null,
  listForm: Record<string, any> | undefined
): string[] =>
  (raw === null || raw === '')
    ? defaultHiddenColumns(listForm)
    : parseHiddenColumns(raw)

export const visibleListFields = (
  listFields: string[], hidden: string[]
): string[] => {
  const hiddenSet = new Set(hidden)
  return listFields.filter(f => !hiddenSet.has(f))
}

// Form presence is a rollup *proxy*, not an ordinary-list
// signal: rollups emit only list-form (the compiler forbids
// the other forms on :rollup types), but an ordinary type
// may also legally declare no forms — the two shapes are
// wire-identical and no response key distinguishes them.
// The proxy never includes a rollup (forms are never present
// there) but over-excludes form-less ordinary types —
// accepted v1 scope (declare a :view-form to opt back in).
// Page-type responses also carry forms but never reach the
// list path (the dead-shell return renders them first).
export const supportsColumnVisibility = (
  result: Record<string, any> | undefined
): boolean =>
  !!(result?.['add-form'] || result?.['update-form']
     || result?.['view-form'])
