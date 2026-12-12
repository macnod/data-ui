// Pure helpers for syncing the SPA document favicon from
// /api/public-info's optional `favicon` field (the model's
// :publisher :logo path when :guest-allowed t is enabled).

const FAVICON_MIME_TYPES: Record<string, string> = {
  png: 'image/png',
  jpg: 'image/jpeg',
  jpeg: 'image/jpeg',
  gif: 'image/gif',
  webp: 'image/webp',
  ico: 'image/x-icon',
}

export function faviconFromPublicInfo(result: unknown): string | null {
  if (!result || typeof result !== 'object' || Array.isArray(result)) {
    return null
  }
  const raw = (result as Record<string, unknown>)['favicon']
  if (typeof raw !== 'string') return null
  const trimmed = raw.trim()
  return trimmed.length > 0 ? trimmed : null
}

export function faviconMimeType(path: string): string | null {
  if (typeof path !== 'string') return null
  const clean = path.split(/[?#]/, 1)[0]
  const slash = clean.lastIndexOf('/')
  const base = slash >= 0 ? clean.slice(slash + 1) : clean
  const dot = base.lastIndexOf('.')
  if (dot <= 0 || dot === base.length - 1) return null
  const ext = base.slice(dot + 1).toLowerCase()
  return FAVICON_MIME_TYPES[ext] ?? null
}

export function applyFavicon(doc: Document, href: string | null): void {
  if (!href) return
  let link = doc.querySelector('link[rel="icon"]') as HTMLLinkElement | null
  if (!link) {
    link = doc.createElement('link')
    link.setAttribute('rel', 'icon')
    doc.head.appendChild(link)
  }
  link.setAttribute('href', href)
  const mime = faviconMimeType(href)
  if (mime) {
    link.setAttribute('type', mime)
  } else {
    link.removeAttribute('type')
  }
}
