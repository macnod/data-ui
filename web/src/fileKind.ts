// File-aware image widgets (:widget :image / :image-list). Pure
// and import-free: the node tests transpile this module and
// import it from a data: URL.
//
// An image widget's stored value is a path, and nothing stops a
// path from naming a file a browser cannot draw in an <img> — a
// PDF beside a gallery's screenshots. The widgets ask here before
// rendering one. The extension is the only fact on the wire, so it
// decides what is tried first; it is no claim about the file, and
// an <img> that fails to load falls back to the tile as well.

// What a browser decodes in an <img>, by extension.
const IMAGE_EXTENSIONS = new Set([
  'png', 'jpg', 'jpeg', 'gif', 'webp', 'avif', 'svg', 'bmp', 'ico'
])

// The extension of a stored path: the text after the last dot of
// its file name, lowercased. '' when the name has none — no dot, a
// dot nothing follows, or a leading dot alone (.bashrc is a name).
// Dots in the directory part do not count.
export function fileExtension(path: string): string {
  if (typeof path !== 'string') return ''
  const name = path.slice(path.lastIndexOf('/') + 1)
  const i = name.lastIndexOf('.')
  return i > 0 ? name.slice(i + 1).toLowerCase() : ''
}

// True when a browser can draw PATH in an <img>, by its extension.
export function isBrowserImage(path: string): boolean {
  return IMAGE_EXTENSIONS.has(fileExtension(path))
}

// What a browser plays in a <video>, by extension (item "Markdown
// fenced video"). The extension is the only fact on the wire — no
// byte is sniffed — so it decides what is tried first: an .mp4 that
// is not H.264 with AAC is a player that will not play, and it falls
// back to the tile on error, as the image does. mp4 alone: the item
// names MP4, and the public pages' whitelist serves no other
// container.
const VIDEO_EXTENSIONS = new Set(['mp4'])

// True when a browser can play PATH in a <video>, by its extension.
export function isBrowserVideo(path: string): boolean {
  return VIDEO_EXTENSIONS.has(fileExtension(path))
}

// The badge of a file tile: the uppercased extension ("PDF"), or
// "FILE" for a name without one.
export function fileBadge(path: string): string {
  const ext = fileExtension(path)
  return ext ? ext.toUpperCase() : 'FILE'
}

// The index of the first path a browser can draw, in the order
// given (the caller's own: the list cell sorts its copy first). 0
// when there is none, so a list of only files shows its first.
export function firstImageIndex(paths: readonly string[]): number {
  const i = paths.findIndex(p => isBrowserImage(p))
  return i === -1 ? 0 : i
}

// The face the lightbox draws for a stored file (item "Video
// playback in the image lightbox"): the picture, the player, or
// the file card. By extension, as the two predicates above decide
// it — a picture is the picture, a film the player — and a load
// given up on is the card whatever the file is: the extension
// decides what is tried first and the load decides the rest. The
// failed flag is the lightbox's own fact about the URL it built,
// not about the path, so the caller passes it.
export type LightboxFace = 'picture' | 'player' | 'card'

export function lightboxFace(
  path: string, failed: boolean
): LightboxFace {
  if (failed) return 'card'
  if (isBrowserImage(path)) return 'picture'
  if (isBrowserVideo(path)) return 'player'
  return 'card'
}
