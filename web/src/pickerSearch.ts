// showPickerSearch — whether a picker panel earns its search
// box. Import-free by design: the node tests import the
// transpiled module from a data: URL, so the thresholds are
// arguments, not imports.
//
//   threshold clause: the option set reaches the forms' own
//                     search threshold (CheckboxList's
//                     SEARCH_THRESHOLD, 10)
//   cap clause:      the panel's unselected window would hide
//                     rows behind its render cap (8)
//
// Callers pass the FULL option set (selected ∪ palette), never
// the rows currently visible, so the box cannot flicker as
// values are toggled. With 10 and 8 the two clauses meet at 9.
export function showPickerSearch(
  optionCount: number, searchThreshold: number, renderCap: number
): boolean {
  return optionCount >= searchThreshold || optionCount > renderCap
}
