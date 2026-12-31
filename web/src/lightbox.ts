// The lightbox's keys (item "Video playback in the image
// lightbox"). Pure and import-free: the node tests transpile this
// module and import it from a data: URL.
//
// The gallery binds three keys and no others: Escape closes it and
// Left / Right page it. Left / Right are the gallery's wherever
// the focus is — a film's player included (Donnie's call,
// 2026-12-30) — so ImageModal reads them on window in the capture
// phase, before a focused player's own listener can seek the film.
// Every other key is left to whatever holds the focus: Space, Up,
// Down, Home and End stay the player's. There is no keyboard
// scrubbing in the overlay; that is the cost the item accepted.

export type LightboxKey = 'close' | 'previous' | 'next'

// The gallery key that KEY is, or null when it is none of them.
export function lightboxKey(key: string): LightboxKey | null {
  if (key === 'Escape') return 'close'
  if (key === 'ArrowLeft') return 'previous'
  if (key === 'ArrowRight') return 'next'
  return null
}
