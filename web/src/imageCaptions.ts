// Authored image captions (the :ui :caption subkey on :image /
// :image-list widgets). Pure and import-free: the node tests
// transpile this module and import it from a data: URL.
//
// The backend delivers a captioned field's captions as a record
// sibling, "<field>-captions": an array of {name, caption} pairs,
// each built from one view row so a caption never drifts onto
// another image. The key is omitted when there are no pairs, and a
// blank caption never rides the wire. Lookups are by exact name,
// never by position: a list cell sorts its own copy of the paths.

export interface ImageCaption { name: string, caption: string }

// The authored caption of PATH among the pairs, or undefined.
export function captionFor(
  pairs: ImageCaption[] | undefined | null, path: string
): string | undefined {
  if (!Array.isArray(pairs) || !path) return undefined
  const hit = pairs.find(p => p && p.name === path)
  const text = hit && typeof hit.caption === 'string'
    ? hit.caption : ''
  return text.trim() ? text : undefined
}

// The "<field>-captions" sibling: read only for a field that
// carries its own :caption wire key.
export function fieldCaptions(
  record: Record<string, any> | undefined | null,
  field: { caption?: string }, fieldKey: string | undefined
): ImageCaption[] | undefined {
  if (!record || !fieldKey || !field.caption) return undefined
  const pairs = record[`${fieldKey}-captions`]
  return Array.isArray(pairs) ? pairs : undefined
}
