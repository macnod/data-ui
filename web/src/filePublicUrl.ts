// The public file URL builder (item "Copy file URL (H)"). Pure
// and import-free: the node tests transpile this module and
// import it from a data: URL.
//
// The URL the public Markdown walker renders inline: the
// /p/files/<type>/<path> route (public-file-route,
// lisp/public-pages.lisp) is the only image source the walker
// keeps — public-url-policy with :image t keeps a source
// matching ^/p/files/[a-zA-Z0-9-]+/ and every other source
// collapses to alt text. The copy control on a file row hands
// the author exactly this URL, ready to paste.
//
// The encoding mirrors the route's own decoder
// (percent-decode-segment): ASCII unreserved [A-Za-z0-9-._~]
// kept, everything else uppercase %XX of the segment's UTF-8
// bytes, joined by /. The backend's encoder
// (url-encode-segment) is NOT the reference for non-ASCII: it
// runs alphanumericp over the code-char of each UTF-8 byte, so
// a multibyte character comes out Latin-1 mojibake ("café" →
// "cafÃ%A9") that its own decoder rejects (a raw non-ASCII
// character decodes to nil). The correct UTF-8 spelling
// ("caf%C3%A9") decodes cleanly — this module produces that.

// One path segment, percent-encoded to the route decoder's
// spelling: ASCII unreserved [A-Za-z0-9-._~] kept verbatim,
// every other byte — including the five encodeURIComponent
// leaves literal (!'()* — the backend encodes them, and a raw
// ")" would close a pasted Markdown image early) — as uppercase
// %XX of its UTF-8 byte (SBCL's ~2,'0x spelling).
function encodeSegment(segment: string): string {
  const bytes = new TextEncoder().encode(segment)
  let out = ''
  for (const byte of bytes) {
    if (byte >= 0x41 && byte <= 0x5A       // A-Z
        || byte >= 0x61 && byte <= 0x7A    // a-z
        || byte >= 0x30 && byte <= 0x39    // 0-9
        || byte === 0x2D                   // -
        || byte === 0x2E                   // .
        || byte === 0x5F                   // _
        || byte === 0x7E) {                // ~
      out += String.fromCharCode(byte)
    } else {
      out += '%'
        + byte.toString(16).toUpperCase().padStart(2, '0')
    }
  }
  return out
}

// The public file URL for a stored path:
// /p/files/<type>/<encoded-path>, root-relative (the walker
// renders on the same origin). NULL when there is no servable
// file URL:
// - table or path not a non-empty string (the wire's :table is
//   optional; the record's value may be NULL — the [] plist
//   nil shape included),
// - a directory-shaped path: one ending in "/" (including "/")
//   or holding an empty segment after stripping one leading "/"
//   (a double slash 404s at the route). Directory paths always
//   end in "/" and leaf paths never do (valid-new-directory /
//   valid-existing-file-or-directory), so this is exactly the
//   directory/file split the backend enforces — and the route
//   requires :is-leaf, so a directory row gets no control.
// The type segment is lowercased defensively: the wire value
// already is (plist-to-json downcases keywords).
export function publicFileUrl(
  table: unknown, path: unknown
): string | null {
  if (typeof table !== 'string' || table === '') return null
  if (typeof path !== 'string' || path === '') return null
  if (path.endsWith('/')) return null
  // Strip exactly one leading slash — the stored path's root
  // (encode-image-path strips it exactly once); a second slash
  // would be an empty segment, a 404 at the route.
  const trimmed = path.startsWith('/') ? path.slice(1) : path
  const segments = trimmed.split('/')
  if (segments.some(s => s === '')) return null
  const encoded = segments.map(encodeSegment).join('/')
  return `/p/files/${table.toLowerCase()}/${encoded}`
}