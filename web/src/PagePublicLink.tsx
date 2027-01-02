// PagePublicLink — copy-link button for a :page t tab. Renders
// only when the page record carries a nonempty `public-url` wire
// key (omitted for non-public or unwritten pages; never falls back
// to a hash link because the page tab already is where its hash
// goes). Matches the record view form's Public Link button
// (LinkIcon + hasPublicUrl, token-fenced clipboard copy, 2 s
// Copied / Copy failed suffix).

import { useEffect, useRef, useState } from 'react'
import { hasPublicUrl } from './publicLink'
import LinkIcon from './LinkIcon'
import { DUI_CLASS, DUI_CONTROL } from './dui'

export function PagePublicLink({ url }: { url: unknown }) {
  const [copyState, setCopyState] =
    useState<'copied' | 'failed' | null>(null)
  const copyTimer = useRef<ReturnType<typeof setTimeout> | null>(null)
  const clipboardToken = useRef(0)

  // Clear any pending feedback timer and fence in-flight writes
  // when the target URL changes (tab switch) or on unmount.
  useEffect(() => {
    return () => {
      if (copyTimer.current) clearTimeout(copyTimer.current)
      clipboardToken.current++
      setCopyState(null)
    }
  }, [url])

  if (!hasPublicUrl(url)) return null

  const copy = () => {
    const token = ++clipboardToken.current
    if (copyTimer.current) clearTimeout(copyTimer.current)
    const finish = (s: 'copied' | 'failed') => {
      if (clipboardToken.current !== token) return
      setCopyState(s)
      if (copyTimer.current) clearTimeout(copyTimer.current)
      copyTimer.current = setTimeout(() => {
        if (clipboardToken.current === token) {
          setCopyState(null)
        }
      }, 2000)
    }
    try {
      if (navigator.clipboard == null
          || typeof navigator.clipboard.writeText !== 'function') {
        finish('failed')
        return
      }
      navigator.clipboard.writeText(url)
        .then(() => finish('copied'))
        .catch(() => finish('failed'))
    } catch {
      finish('failed')
    }
  }

  return (
    <button
      type="button"
      onClick={copy}
      className={DUI_CLASS.publicLink}
      data-dui-control={DUI_CONTROL.publicLink}
      title="Copies this page's public URL (readable without signing in)."
    >
      <LinkIcon />Public Link
      {copyState === 'copied'
        ? ' — Copied'
        : copyState === 'failed'
          ? ' — Copy failed' : ''}
    </button>
  )
}
