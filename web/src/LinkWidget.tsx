import { useEffect, useRef, useState } from 'react'
import { linkFieldUrl } from './publicLink'

function CopyIcon() {
  return (
    <svg width="16" height="16" viewBox="0 0 24 24" fill="none"
      stroke="currentColor" strokeWidth="2" strokeLinecap="round"
      strokeLinejoin="round" aria-hidden="true" focusable="false">
      <rect x="8" y="8" width="13" height="13" rx="2" />
      <path d="M15 5a2 2 0 0 0-2-2H5a2 2 0 0 0-2 2v8a2 2 0 0 0 2 2" />
    </svg>
  )
}

// A file cell passes the root-relative Markdown path, a :link field
// the full address. Rows can be reused on sort or page changes: fence
// both the pending write and its confirmation against a change of URL.
export function CopyUrlButton({ url, markdown = false }: {
  url: string
  markdown?: boolean
}) {
  const [message, setMessage] = useState('')
  const timer = useRef<ReturnType<typeof setTimeout> | null>(null)
  const token = useRef(0)
  useEffect(() => {
    setMessage('')
    return () => {
      if (timer.current) clearTimeout(timer.current)
      token.current++
    }
  }, [url])

  async function copy() {
    const mine = ++token.current
    if (timer.current) clearTimeout(timer.current)
    let result
    try {
      await navigator.clipboard.writeText(url)
      result = 'Copied'
    } catch {
      result = 'Copy failed'
    }
    if (token.current !== mine) return
    setMessage(result)
    timer.current = setTimeout(() => {
      if (token.current === mine) setMessage('')
    }, 2000)
  }

  const label = markdown
    ? 'Copy relative file URL for Markdown' : 'Copy URL'
  return (
    <span className="url-copy">
      <button type="button" onClick={copy} title={label} aria-label={label}>
        {markdown && <span>MD</span>}
        <CopyIcon />
      </button>
      <span role="status">{message}</span>
    </span>
  )
}

export function LinkWidget({ value, openLabel = 'Open', empty = '—' }: {
  value: unknown
  openLabel?: string
  empty?: string
}) {
  const url = linkFieldUrl(value)
  if (!url) return empty
  return (
    <span className="url-actions">
      <a href={url} target="_blank" rel="noopener noreferrer" title={url}>
        {openLabel} <span aria-hidden="true">↗</span>
      </a>
      <CopyUrlButton url={url} />
    </span>
  )
}
