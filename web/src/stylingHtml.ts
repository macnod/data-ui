// A chrome slot (banner / footer) from an /api/info result, or
// null. A non-string or blank value is null so a removed slot
// clears on the next fetch.
export function slotFromInfo(result: unknown, key: string): string | null {
  if (result == null || typeof result !== 'object') return null
  const v = (result as Record<string, unknown>)[key]
  return typeof v === 'string' && v.trim() !== '' ? v : null
}

// The heading slot's style declarations as a React style object, or
// null. The slot value is a single styled span (sanitized at write
// and again at read); lift its style attribute, split declarations,
// kebab-case to camelCase. Anything unexpected is null — a broken
// row must not take the page down. A fragment with more than one
// styled span is non-canonical but legal; the first style
// attribute wins.
export function headingStyleFromInfo(
  html: string | null
): React.CSSProperties | null {
  if (typeof html !== 'string') return null
  const m = html.match(/style="([^"]*)"/)
  if (m == null || m[1].trim() === '') return null
  const style: React.CSSProperties = {}
  for (const decl of m[1].split(';')) {
    const i = decl.indexOf(':')
    if (i < 1) continue
    const prop = decl.slice(0, i).trim()
    const value = decl.slice(i + 1).trim()
    if (prop === '' || value === '') continue
    const key = prop.replace(/-([a-z])/g, (_, c) => c.toUpperCase())
    ;(style as Record<string, string>)[key] = value
  }
  return Object.keys(style).length > 0 ? style : null
}

// An <img> or <video> start tag, and the src attribute inside one
// (the styling slots carry images; an HTML field's fragment carries
// images and MP4 videos, both from /p/files/). Safe on a styling
// slot's HTML, and on a sanitized HTML field, because both
// serializers (sanitize-styling-html ends in plump:serialize; the
// HTML field's is its own canonical one) double-quote every attribute
// value and write ", &, < and > inside one only as &quot; &amp; &lt;
// &gt;, escape text the same way and drop comments: so a start tag
// ends at the tag's own > ([^>]*), a src value at its own closing
// quote ([^"]*), and a src=&quot;… spelled in an alt, a title or text
// has no raw quote to match.
const MEDIA_TAG = /<(?:img|video)(?=[\s/>])[^>]*>/gi
const MEDIA_SRC = /(\ssrc\s*=\s*)"([^"]*)"/gi

// An attribute value as the browser decodes it: the four
// entities the sanitizer writes, &amp; last.
function attributeValue(text: string): string {
  return text.replace(/&quot;/g, '"').replace(/&lt;/g, '<')
    .replace(/&gt;/g, '>').replace(/&amp;/g, '&')
}

// A value written back into an attribute: the same four
// characters, as entities.
function attributeText(value: string): string {
  return value.replace(/&/g, '&amp;').replace(/"/g, '&quot;')
    .replace(/</g, '&lt;').replace(/>/g, '&gt;')
}

// A slot's or fragment's HTML with every <img> and <video> src
// handed to SOURCEFOR. An answer that is a non-empty string replaces
// that attribute's value, escaped; null, undefined or '' leaves the
// source as it was. Every other byte comes back unchanged — other
// attributes, anchors and their hrefs, tags, text. Without a
// SOURCEFOR, the string itself.
export function slotHtmlWithSources(
  html: string,
  sourceFor: ((source: string) => string | null) | null
): string {
  if (typeof html !== 'string' || html === '' || !sourceFor) {
    return html
  }
  return html.replace(MEDIA_TAG, tag =>
    tag.replace(MEDIA_SRC, (whole: string, lead: string, raw: string) => {
      const url = sourceFor(attributeValue(raw))
      return typeof url === 'string' && url !== ''
        ? lead + '"' + attributeText(url) + '"'
        : whole
    }))
}
