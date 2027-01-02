// Text-only projections of an HTML field's value — the `:html`
// widget outside its one live surface. The View form and the page
// body mount the server-cleaned fragment through HtmlFragment.tsx;
// everywhere else (a list cell and its tooltip, a child region's
// row, an Edit / Add form's read-only field) the value is read as
// text: tags dropped, entities decoded exactly once, block
// boundaries kept as spacing, an image as its alt. Nothing here
// builds a node or requests a media file, so no projection can
// become a live fragment.
//
// The input is the canonical form the server's sanitizer stores and
// sends (lisp/html-field.lisp): lowercase tags, double-quoted
// attribute values with & < > " escaped, text with & < > escaped.
// The projections never signal — a value that is not a string is
// empty text.

// Block-level tags: their edges are a line break in the projection,
// as they are on the page.
const BLOCK_TAGS = new Set([
  'section', 'article', 'nav', 'header', 'footer', 'aside', 'div',
  'h1', 'h2', 'h3', 'h4', 'h5', 'h6', 'p', 'pre', 'blockquote', 'hr',
  'ul', 'ol', 'li', 'dl', 'dt', 'dd', 'table', 'caption', 'thead',
  'tbody', 'tfoot', 'tr', 'th', 'td', 'figure', 'figcaption', 'br',
  'video',
])

const NAMED_ENTITIES: Record<string, string> = {
  amp: '&', lt: '<', gt: '>', quot: '"', apos: "'", nbsp: '\u00a0',
}

// TEXT with each character reference decoded once: the five named
// ones the canonical form writes, &apos; and &nbsp; for safety, and
// the numeric forms. An ampersand that is not a reference stays.
export function decodeEntitiesOnce(text: string): string {
  return text.replace(/&(#x[0-9a-fA-F]+|#[0-9]+|[a-zA-Z]+);/g,
    (whole: string, body: string): string => {
      if (body.charCodeAt(0) === 35 /* # */) {
        const hex = body[1] === 'x' || body[1] === 'X'
        const code = parseInt(body.slice(hex ? 2 : 1), hex ? 16 : 10)
        // a code point or nothing — never a lone surrogate or a
        // non-character
        if (!Number.isFinite(code) || code === 0 || code > 0x10ffff
            || (code >= 0xd800 && code <= 0xdfff)) return '\ufffd'
        return String.fromCodePoint(code)
      }
      const named = NAMED_ENTITIES[body]
      return named === undefined ? whole : named
    })
}

// The fragment's text as lines: each block's text on its own line,
// an image's alt where the image stands, runs of whitespace within
// a line collapsed. Empty lines are dropped.
export function htmlFieldLines(html: unknown): string[] {
  if (typeof html !== 'string' || html === '') return []
  const lines: string[] = []
  let line = ''
  const breakLine = () => {
    const trimmed = line.replace(/\s+/g, ' ').trim()
    if (trimmed !== '') lines.push(trimmed)
    line = ''
  }
  let i = 0
  const n = html.length
  while (i < n) {
    const open = html.indexOf('<', i)
    if (open === -1) {
      line += decodeEntitiesOnce(html.slice(i))
      break
    }
    if (open > i) line += decodeEntitiesOnce(html.slice(i, open))
    // find the tag's end, a quoted attribute value not counting
    const close = tagEnd(html, open)
    if (close === -1) {
      // an unterminated tag is not markup: keep it as text
      line += decodeEntitiesOnce(html.slice(open))
      break
    }
    const tag = html.slice(open, close + 1)
    handleTag(tag, (piece: string) => { line += piece }, breakLine)
    i = close + 1
  }
  breakLine()
  return lines
}

// The index of the > closing the tag opened at OPEN, or -1. The
// canonical form escapes > inside attribute values, so the first
// unquoted > ends the tag; quotes are still honoured so a hand-edited
// draft in a list preview reads the same.
function tagEnd(html: string, open: number): number {
  let quote: string | null = null
  for (let i = open + 1; i < html.length; i++) {
    const ch = html[i]
    if (quote !== null) {
      if (ch === quote) quote = null
    } else if (ch === '"' || ch === "'") {
      quote = ch
    } else if (ch === '>') {
      return i
    }
  }
  return -1
}

function handleTag(
  tag: string, text: (piece: string) => void, brk: () => void
): void {
  const match = /^<(\/?)([a-zA-Z][a-zA-Z0-9-]*)/.exec(tag)
  if (!match) return
  const closing = match[1] === '/'
  const name = match[2].toLowerCase()
  if (name === 'img') {
    const alt = /\salt\s*=\s*"([^"]*)"/.exec(tag)
    brk()
    if (alt) {
      const decoded = decodeEntitiesOnce(alt[1]).replace(/\s+/g, ' ').trim()
      if (decoded !== '') text(decoded)
    }
    brk()
    return
  }
  if (BLOCK_TAGS.has(name)) brk()
  void closing
}

// The one-line projection — a list cell, a tooltip: the lines joined
// with a middle dot, the Markdown cell's paragraph mark.
export function htmlFieldText(html: unknown): string {
  return htmlFieldLines(html).join(' \u00b7 ')
}

// The first non-blank line — the title fallback where a record's
// headline field is an HTML fragment's own heading.
export function htmlFieldFirstLine(html: unknown): string | null {
  const lines = htmlFieldLines(html)
  return lines.length > 0 ? lines[0] : null
}

// The multi-line projection for a read-only field outside the View
// form: lines joined with newlines, for a pre-wrap block.
export function htmlFieldBlock(html: unknown): string {
  return htmlFieldLines(html).join('\n')
}
