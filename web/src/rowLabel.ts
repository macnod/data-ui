// Row labeling — the per-row ladder that picks a
// human-meaningful identifier for a row (the delete
// confirmation and its failure banner). Pure decisions only;
// the fetch state and the confirm() calls stay in App.tsx —
// this module is the testable core, the columns.ts shape: no
// App.tsx imports, no React, synchronous.

// The one non-field key a wire form object carries:
// 'hide-list' (the form-level declaration the backend appends
// beside the field entries) — the same key formFieldKeys
// strips in App.tsx. Field walks must not see it.
const FORM_NON_FIELD_KEYS = new Set(['hide-list'])

// Rung 4's exclusions by name. The wire Field carries no :type
// key and :widget cannot tell a textbox from a redeclared
// timestamp widget, so the known non-readable keys are excluded
// by name and any other non-blank string value passes: the
// model author's answer to "is this column a good identifier"
// is :identity t (rung 1), not a UUID-shape sniff here.
const RUNG4_EXCLUDES = new Set(['id', 'created-at', 'updated-at'])

// Non-blank string: a string with at least one non-whitespace
// character — the backend's nonblank-string-p convention
// (trim, then length > 0). Booleans and numbers never pass
// (the wire spells them JSON booleans / numbers).
const nonBlank = (v: unknown): v is string =>
  typeof v === 'string' && v.trim() !== ''

// The first rung that yields a non-blank string wins:
//   1. identity field — the first list-form field whose wire
//      identity === true, in wire order (compiled declaration
//      order), when the record's value for it is a non-blank
//      string. The model's own human-meaningful marker; a
//      composite identity resolves to the first identity field
//      in wire order, which is the readable one (backlog notes
//      declare :title and :item both :identity t, and :title
//      compiles first). An FK-first identity rung still names
//      a human value: a :target field's record value is the
//      target's identity display string.
//   2. title — the convention the old heuristic half-implemented
//      (it checked only :name).
//   3. name — likewise.
//   4. readable text column — the first list-form field in wire
//      order, excluding id / created-at / updated-at, whose
//      record value is a non-blank string.
//   5. id — last resort; the DB guarantees it, so it is never
//      blank in practice (a record without one degrades to '').
export const rowLabel = (
  listForm: Record<string, any> | undefined,
  record: Record<string, any>
): string => {
  const form = listForm || {}
  const keys = Object.keys(form)
    .filter(k => !FORM_NON_FIELD_KEYS.has(k))
  // Rung 1: identity, wire order. The identity key is a
  // registered JSON boolean on every form field entry (true /
  // false, never []), so === true is the whole test; an older
  // backend that predates the key simply never fires this rung.
  for (const k of keys) {
    if (form[k]?.identity === true && nonBlank(record[k])) {
      return record[k]
    }
  }
  // Rungs 2-3: the title / name convention — the field present
  // on the form and the record's value for it non-blank.
  for (const k of ['title', 'name']) {
    if (keys.includes(k) && nonBlank(record[k])) {
      return record[k]
    }
  }
  // Rung 4: the first readable string column.
  for (const k of keys) {
    if (!RUNG4_EXCLUDES.has(k) && nonBlank(record[k])) {
      return record[k]
    }
  }
  // Rung 5: id.
  return nonBlank(record.id) ? record.id : ''
}