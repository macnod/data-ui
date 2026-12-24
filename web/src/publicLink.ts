// Copy-link button helpers (Public Link / Link; formerly Best Link)
// (todo "Bot-crawlable public pages", child 3).
// The public page URL comes from the backend wire record's
// `public-url` key (omitted, never null, when the record has no
// public page — see docs/rest.md → Public pages).

// The hash permalink — what the copy-link button (Public Link /
// Link) copies when the record has no public page: origin,
// pathname, #/app?type=<type>&id=<id>, no mode, no list params.
// Reproduces the exact string the button copied before public
// pages existed (encodeURIComponent on type and id included), so a
// hash copy is byte-identical to the old behavior.
export function hashPermalink(
  origin: string,
  pathname: string,
  type: string,
  id: string
): string {
  return `${origin}${pathname}#/app?type=${encodeURIComponent(type)}` +
    `&id=${encodeURIComponent(id)}`
}

// True iff the record carries a public page URL: a nonempty
// string. A missing, empty, or non-string publicUrl is not one (the
// backend never emits a present nil — plist-to-json would render it
// as [], which is truthy in JS — but the guard is cheap and
// defensive). The one predicate behind the URL the button copies
// (bestLinkUrl), its label (linkLabel), and its tooltip, so the
// three can never disagree.
export function hasPublicUrl(
  publicUrl: unknown
): publicUrl is string {
  return typeof publicUrl === 'string' && publicUrl !== ''
}

// The public page URL when it is a nonempty string, else the hash.
// The name stays (the item allows); it serves the copy-link button.
export function bestLinkUrl(
  publicUrl: unknown,
  hashUrl: string
): string {
  return hasPublicUrl(publicUrl) ? publicUrl : hashUrl
}

// The copy-link button's label: "Public Link" when the record has a
// public page (the click copies its URL), "Link" when it falls back
// to the hash permalink — the label names what the click copies.
export function linkLabel(publicUrl: unknown): 'Public Link' | 'Link' {
  return hasPublicUrl(publicUrl) ? 'Public Link' : 'Link'
}

// Unlike record permalinks, a :link is author-entered text. Match the
// public renderer's featured-link-url. Keep the spelling (including
// escapes, query and fragment) identical for opening and copying.
export function linkFieldUrl(value: unknown): string | null {
  if (typeof value !== 'string') return null
  const url = value.trim()
  if (/[\x00-\x20\x7f\\]/.test(url)) return null
  return /^https?:\/\/[a-z0-9][a-z0-9.-]*(?::\d+)?(?:[/?#]|$)/i.test(url)
    ? url : null
}
