// Markdown image blocks (item "Image widgets in markdown") and
// Markdown video blocks (item "Markdown fenced video"). Pure and
// import-free: the node tests transpile this module and import it
// from a data: URL.
//
// A top-level fenced block whose info line is `image`, `image-list` or
// `video` names entries — one /p/files/<type>/<path> path per line,
// each with an optional quoted caption and an optional link — and
// renders instead of as a code block. A block that breaks the grammar
// is an ordinary code block, so its lines stay visible as code and
// nothing an author wrote disappears silently.
//
// The recognition is the grammar's alone — the keyword, the width,
// and the picture lines — and what a source is, each renderer decides
// when it draws: `image` and `image-list` are pictures that render
// the way the image widgets do (MarkdownImageBlock in
// ImageWidgets.tsx: uncropped thumbnails that open the lightbox), and
// `video` is a native player for the mp4 its one entry names
// (MarkdownVideoBlock), with the file tile as its fallback for
// anything else.
//
// The public pages (/p/) parse the same spelling with 3bmd
// (lisp/public-pages.lisp: md-image-block and friends). The grammar is
// deliberately narrow because two independent parsers must agree on
// it, and this module mirrors the Lisp line for line: the
// recognition gate (topLevelBacktickFence), the info line
// (parseImageBlockInfo), and the six steps of the picture line
// (parseImageBlockLine). The spelling is documented in
// docs/model-reference.md, "Markdown image blocks" and "Markdown
// video blocks".

// The two keywords that name pictures; `video` stands apart, so the
// block type can narrow on it.
export type PictureBlockKind = 'image' | 'image-list'
export type ImageBlockKind = PictureBlockKind | 'video'

export interface ImageBlockPicture {
  // The path as written, cut at its first ? or # — the public
  // file route drops both.
  url: string
  // The type segment after /p/files/, lowercased.
  type: string
  // The stored path: the decoded segments after one leading / —
  // what /api/file takes.
  path: string
  // The file name: the last decoded segment.
  name: string
  // Each null when the line gives none.
  caption: string | null
  link: string | null
}

// A block of pictures: `image` names exactly one, `image-list` one or
// more. The two kinds share one shape, so the picture renderer takes
// either.
export interface PictureBlock {
  kind: PictureBlockKind
  // The width of each picture in pixels, null when the block
  // gives none.
  width: number | null
  pictures: ImageBlockPicture[]
}

// A `video` block: exactly one entry, the mp4 the player plays.
export interface VideoBlock {
  kind: 'video'
  // The player's width in pixels, null when the block gives none.
  width: number | null
  pictures: ImageBlockPicture[]
}

// What a recognised fence is: one or the other, told apart by `kind`.
export type ImageBlock = PictureBlock | VideoBlock

// The width of a picture when the block gives none: the sizes
// the image widgets use on view forms (ImagePreview's 60,
// ThumbnailGrid's 80). A video has no default: with no width the
// player takes its own width up to the column.
export const IMAGE_BLOCK_DEFAULT_WIDTH: Record<PictureBlockKind, number> = {
  image: 60,
  'image-list': 80
}

// The recognition gate, on the source text: true when the text
// from START to END — the code node's position in the parser's
// tree, opening fence to closing fence — is a top-level
// three-backtick fence the way 3bmd reads one. micromark is the
// more permissive parser (a tilde fence, one to three spaces of
// indentation, a fence inside a list item or a blockquote, a
// fence glued to the paragraph before it, a closing line with
// trailing spaces), so the source decides: every picture the app
// draws is one /p/ draws as a figure. The characters from the
// start of the line to START are empty; the text begins with
// three backticks and its fourth character is not a backtick;
// every carriage return in it is immediately followed by a
// newline, the two being one line ending (a carriage return alone
// ends a line for micromark and is an ordinary character for
// 3bmd, so neither surface draws it); it ends with a line ending
// and exactly three backticks; and the line before is blank, or
// the fence is on the first line of the body. The line before is
// blank when the text before the fence ends with a line ending
// that follows a line of spaces and tabs only — the fence's own
// opening line never counts, so a fence glued to a paragraph, a
// heading, a table, or a closing fence is refused.
export function topLevelBacktickFence(
  source: string, start: number, end: number
): boolean {
  const text = source.slice(start, end)
  const lineStart = start === 0 ? 0
    : source.lastIndexOf('\n', start - 1) + 1
  const before = source.slice(0, start)
  return source.slice(lineStart, start) === ''
    && /^```[^`]/.test(text)
    && !/\r(?!\n)/.test(text)
    && /\r?\n```$/.test(text)
    && (before === '' || /(^|\n)[ \t]*\r?\n$/.test(before))
}

// The info line: the keyword and the width. LANG is `image`,
// `image-list` or `video`, lowercase and exact; META is absent, or,
// trimmed of spaces and tabs, empty (no width) or one number that does
// not start with 0. Both arguments matter: data.meta is undefined when
// the info line has no tail, and micromark keeps trailing spaces
// in it ("320 " for an info line `image 320 `).
export function parseImageBlockInfo(
  lang: string | null | undefined,
  meta: string | null | undefined
): { kind: ImageBlockKind, width: number | null } | null {
  if (lang !== 'image' && lang !== 'image-list' && lang !== 'video')
    return null
  const kind: ImageBlockKind = lang
  const tail = (meta ?? '').replace(/^[ \t]+|[ \t]+$/g, '')
  if (tail === '') return { kind, width: null }
  return /^[1-9][0-9]*$/.test(tail)
    ? { kind, width: Number(tail) } : null
}

export type ImageBlockLineResult =
  // One picture of the block.
  | { picture: ImageBlockPicture }
  // A line of spaces, tabs, and carriage returns: ignored.
  | { blank: true }
  // Any other line makes the whole block a code block.
  | { malformed: true }

// The path: the leading run of the line that is not a space, a
// tab, or a double quote.
const PATH_RUN = /^[^ \t"]*/
// Printable ASCII, code points 33 to 126.
const PRINTABLE_ASCII = /^[\x21-\x7e]+$/
// /p/files/<type>/<path>, the public file path.
const PUBLIC_FILE = /^\/p\/files\/([A-Za-z0-9-]+)\/(.+)$/
// One decoded path segment, as the public file route's decoder
// leaves it (public-segment-safe-p in lisp/aux.lisp): not empty,
// no control character or DEL, no slash or backslash, and neither
// "." nor "..".
const SAFE_SEGMENT = /^[^\x00-\x1f\x7f/\\]+$/
// A link: one run of printable ASCII with no space, tab, or
// double quote.
const LINK = /^[\x21\x23-\x7e]+$/

// One picture line, the six steps of the grammar. The two parsers
// run the same algorithm, so they cannot drift:
//
// 1. Trim spaces, tabs, and carriage returns from both ends of
//    the line (the carriage return a CRLF body leaves, included).
// 2. The path is the leading run that is not a space, a tab, or a
//    double quote, and it must be printable ASCII; everything from
//    its first ? or # is dropped, as the public file route drops
//    both.
// 3. What remains is /p/files/<type>/<path>, split on / with each
//    segment percent-decoded (UTF-8; never + as a space), and a
//    segment that fails to decode or that the route's decoder
//    refuses makes the line malformed. The decoded segments after
//    one leading / are the stored path; the last is the file name.
// 4. After the path, skip spaces and tabs. Nothing more means no
//    caption and no link.
// 5. A next double quote opens a caption that runs to the last
//    double quote on the line, so a caption may hold them; with no
//    second quote the line is malformed. Runs of spaces and tabs
//    inside it collapse to one space, both ends are trimmed, and
//    what follows the last quote, after spaces and tabs, is the
//    link when it is not empty.
// 6. Otherwise the rest of the line is the link.
export function parseImageBlockLine(line: string): ImageBlockLineResult {
  // 1.
  const trimmed = line.replace(/^[ \t\r]+/, '').replace(/[ \t\r]+$/, '')
  if (trimmed === '') return { blank: true }
  // 2.
  const run = PATH_RUN.exec(trimmed)![0]
  const cut = run.search(/[?#]/)
  const url = cut === -1 ? run : run.slice(0, cut)
  if (!PRINTABLE_ASCII.test(url)) return { malformed: true }
  // 3.
  const match = PUBLIC_FILE.exec(url)
  if (!match) return { malformed: true }
  const segments: string[] = []
  for (const raw of match[2].split('/')) {
    let decoded: string
    try {
      // Throws where the route's decoder returns nil: a malformed
      // escape, bytes that are not UTF-8.
      decoded = decodeURIComponent(raw)
    } catch {
      return { malformed: true }
    }
    if (!SAFE_SEGMENT.test(decoded)
        || decoded === '.' || decoded === '..')
      return { malformed: true }
    segments.push(decoded)
  }
  const path = '/' + segments.join('/')
  const located = {
    url, type: match[1].toLowerCase(), path,
    name: segments[segments.length - 1]
  }
  // 4.
  const rest = trimmed.slice(run.length).replace(/^[ \t]+/, '')
  if (rest === '') return { picture: { ...located, caption: null, link: null } }
  let caption: string | null = null
  let link: string = rest
  // 5.
  if (rest.startsWith('"')) {
    const last = rest.lastIndexOf('"')
    if (last === 0) return { malformed: true }
    const text = rest.slice(1, last)
      .replace(/[ \t]+/g, ' ').replace(/^ | $/g, '')
    caption = text === '' ? null : text
    link = rest.slice(last + 1).replace(/^[ \t]+/, '')
  }
  // 6.
  if (link === '') return { picture: { ...located, caption, link: null } }
  if (!LINK.test(link)) return { malformed: true }
  return { picture: { ...located, caption, link } }
}

// The characters of code 32 and below and DEL removed — the Lisp's
// strip-url-noise, applied before a URL is classified, so an
// obfuscated scheme is read as the scheme.
function stripUrlNoise(url: string): string {
  return url.replace(/[\x00-\x20\x7f]/g, '')
}

// The one tel: rule — the tel arm of public-url-policy
// (clean-tel-url in lisp/public-pages.lisp), written once more here.
// CLEAN, a URL after stripUrlNoise, spells tel: in lowercase, then an
// optional + and a run of digits led by a digit, with - . ( ) allowed
// among them, and nothing else: the URL to keep, else null. A clean
// tel: number is kept wherever mailto: is.
function cleanTelUrl(clean: string): string | null {
  return /^tel:\+?[0-9][0-9.()-]*$/.test(clean) ? clean : null
}

// What the app's link rules answer for a URL that begins tel:, for
// the app's other Markdown links and its image blocks, whose href
// otherwise goes through react-markdown's defaultUrlTransform — which
// answers '' for the scheme. The cleaned number to emit, '' when the
// rule drops it; null for every other URL, and the caller's own rule
// then decides: telLinkUrl(url) ?? defaultUrlTransform(url).
export function telLinkUrl(url: string): string | null {
  const clean = stripUrlNoise(url)
  return clean.startsWith('tel:') ? (cleanTelUrl(clean) ?? '') : null
}

// The public pages' URL policy for a link — the link arm of
// public-url-policy (lisp/public-pages.lisp), written once more here —
// so one rule keeps or drops a video caption's link on both surfaces
// (item "Markdown fenced video"). The characters of code 32 and below
// and DEL are removed and nothing left is dropped; then, in the Lisp's
// order: a string beginning /p/ is kept; one beginning # is kept; one
// spelling mailto: in lowercase, with exactly one @ and a character on
// each side of it, is kept; one spelling tel: in lowercase with an
// optional + and a digit-led run of digits and the - . ( ) separators
// (cleanTelUrl) is kept; one beginning http:// or https:// in either
// case, with a host and no userinfo — the text after // opens with
// characters that are neither / nor @, and that run ends at a /, a ?,
// a #, or the end — is kept; and every other spelling is dropped,
// mailto: and tel: in any other case included. The app's other Markdown
// links and its image blocks keep react-markdown's defaultUrlTransform,
// a different rule: it keeps what this drops (//host/a, a URL with
// credentials), and that difference predates the video block — a tel:
// number the one case both keep, here directly and there through
// telLinkUrl before the default.
export function publicLinkPolicy(url: string): string | null {
  const clean = stripUrlNoise(url)
  if (clean === '') return null
  if (clean.startsWith('/p/') || clean.startsWith('#')) return clean
  if (clean.startsWith('mailto:'))
    return /^mailto:[^@\s]+@[^@\s]+$/.test(clean) ? clean : null
  if (clean.startsWith('tel:')) return cleanTelUrl(clean)
  if (/^https?:\/\//i.test(clean))
    return /^https?:\/\/[^/@]+([/?#]|$)/i.test(clean) ? clean : null
  return null
}

// The caption row of a video block's one picture: `text` is the
// caption, else the file name, and `href` is the picture's link
// through publicLinkPolicy — null with no link or a dropped one, and
// then the text sits in the caption as plain text. The same decision
// the public pages' md-video-figcaption makes: a link is an anchor in
// the caption row, never around the player.
export function videoCaptionRow(
  picture: ImageBlockPicture
): { text: string, href: string | null } {
  return {
    text: picture.caption ?? picture.name,
    href: picture.link === null ? null : publicLinkPolicy(picture.link)
  }
}

// The facts of one mdast code node, as micromark reports it.
export interface ImageBlockCodeFacts {
  lang: string | null | undefined
  meta?: string | null | undefined
  value: string
  position?: {
    start?: { offset?: number | null | undefined } | null | undefined
    end?: { offset?: number | null | undefined } | null | undefined
  } | null | undefined
}

// True when TEXT holds a carriage return that is not immediately
// followed by a newline — the rule the public renderer applies to
// the language and the content 3bmd hands it.
function loneCarriageReturn(text: string | null | undefined): boolean {
  return /\r(?!\n)/.test(text ?? '')
}

// The block of one fenced code node: null — an ordinary code
// block — unless the gate and the info line pass, every non-blank
// line of VALUE (split on newline; step 1 trims the carriage
// return a CRLF body leaves) is a picture, `image` and `video` name
// exactly one, and the type is the same on every picture.
export function imageBlockOfCode(
  code: ImageBlockCodeFacts, source: string
): ImageBlock | null {
  const { lang, meta, value } = code
  // First the carriage-return test: such a block is a code block
  // on /p/, so it is one here too.
  if (loneCarriageReturn(lang) || loneCarriageReturn(meta)
      || loneCarriageReturn(value))
    return null
  const info = parseImageBlockInfo(lang, meta)
  const start = code.position?.start?.offset
  const end = code.position?.end?.offset
  if (info === null || typeof start !== 'number'
      || typeof end !== 'number')
    return null
  if (!topLevelBacktickFence(source, start, end)) return null
  const pictures: ImageBlockPicture[] = []
  for (const line of value.split('\n')) {
    const result = parseImageBlockLine(line)
    if ('malformed' in result) return null
    if ('picture' in result) pictures.push(result.picture)
  }
  if (pictures.length === 0) return null
  // Only a list names several.
  if (info.kind !== 'image-list' && pictures.length !== 1) return null
  const type = pictures[0].type
  if (pictures.some(picture => picture.type !== type)) return null
  const { kind, width } = info
  return kind === 'video'
    ? { kind, width, pictures }
    : { kind, width, pictures }
}

// The class mdast-util-to-hast puts on the code element:
// "language-" and the first word of the info line
// (lib/handlers/code.js), and no class when the mdast node has no
// language.
const LANGUAGE_CLASS = /^language-(.+)$/

// The shape of the hast `code` element the Markdown overrides
// receive: its properties (className), its data (the meta), its
// text children, and its position in the source.
interface HastCodeElement {
  properties?: { className?: unknown } | undefined
  data?: { meta?: unknown } | undefined
  children?: unknown
  position?: unknown
}

// The block of the hast `code` element the overrides receive —
// the same decision as imageBlockOfCode on the facts the element
// carries: the language from properties.className (an array whose
// one entry is "language-" + lang, so the entry's prefix is
// stripped, and no class is no language), the meta from data.meta
// (undefined when the info line has no tail), the text from the
// text children (which ends with a newline), and the offsets from
// position.
export function imageBlockOfElement(
  element: unknown, source: string
): ImageBlock | null {
  if (element === null || typeof element !== 'object') return null
  const node = element as HastCodeElement
  const classes = node.properties?.className
  const first = Array.isArray(classes) ? classes[0] : classes
  const lang = typeof first === 'string'
    ? LANGUAGE_CLASS.exec(first)?.[1] : undefined
  const meta = node.data?.meta
  const children = Array.isArray(node.children) ? node.children : []
  const value: string = children
    .map(child => (
      child !== null && typeof child === 'object'
        && (child as { type?: unknown }).type === 'text'
        && typeof (child as { value?: unknown }).value === 'string'
        ? (child as { value: string }).value : ''
    ))
    .join('')
  return imageBlockOfCode(
    { lang, meta: typeof meta === 'string' ? meta : undefined,
      value, position: node.position as ImageBlockCodeFacts['position'] },
    source)
}
