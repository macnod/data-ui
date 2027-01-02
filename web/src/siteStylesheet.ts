// The runtime stylesheet (the :styling "stylesheet" slot) as the
// signed-in app installs it (docs/styling.md → The stylesheet slot
// and → Recovery). /api/info carries the slot's CSS — validated on
// the server, in lisp/stylesheet.lisp — as the optional `stylesheet`
// string; App.tsx keeps it in state and this module owns the one
// <style> element it lives in and the safe mode that takes it back
// out.
//
// Safe mode is for a stylesheet that hides what it should not: open
// `/?nostyle=1` and the app skips the stylesheet and shows a notice;
// repair or clear the slot in Admin → Styling; open `/?nostyle=0`.
// The switch is read before any installation, from the location's
// query (the part before the #) and then the tab's sessionStorage,
// so it survives the hash navigations of a session and a reload; an
// explicit query value is remembered for the tab. A storage that
// throws never decides the question.

import { DUI_STYLESHEET_ID } from './dui'

export const NOSTYLE_PARAM = 'nostyle'
export const NOSTYLE_STORAGE_KEY = 'dui-nostyle'

// The nostyle switch a query string spells: `nostyle=1` is true,
// `nostyle=0` is false, anything else null. Only the query — the
// text before a # — is read, and an empty value is not a switch.
export function parseNostyle(search: string): boolean | null {
  const query = search.split('#', 1)[0]
  for (const pair of query.split(/[?&]/)) {
    const at = pair.indexOf('=')
    if (at < 0) continue
    if (pair.slice(0, at) !== NOSTYLE_PARAM) continue
    const value = pair.slice(at + 1)
    if (value === '1') return true
    if (value === '0') return false
  }
  return null
}

export interface NostyleStorage {
  getItem(key: string): string | null
  setItem(key: string, value: string): void
}

// Safe mode on first read: the query's explicit switch, else the
// tab's remembered one, else off. STORAGE may be null or may throw
// (a blocked storage): the explicit switch still wins, and a failure
// to remember is not an error.
export function readNostyle(
  search: string, storage: NostyleStorage | null
): boolean {
  const explicit = parseNostyle(search)
  if (explicit !== null) {
    if (storage) {
      try { storage.setItem(NOSTYLE_STORAGE_KEY, explicit ? '1' : '0') }
      catch { /* not remembered: this page load still honors it */ }
    }
    return explicit
  }
  if (storage) {
    try {
      const stored = storage.getItem(NOSTYLE_STORAGE_KEY)
      if (stored === '1') return true
      if (stored === '0') return false
    } catch { /* unreadable: off */ }
  }
  return false
}

// A minimal document: what applySiteStylesheet touches, so the
// installer is testable without a DOM.
export interface StyleDocument {
  createElement(tag: string): StyleElement
  head: { appendChild(node: unknown): void }
  getElementById(id: string): StyleElement | null
}

export interface StyleElement {
  id: string
  textContent: string
  remove(): void
}

// What a call did, for the log and the tests.
export type StylesheetEffect =
  | 'installed'   // created the one element with the CSS
  | 'replaced'    // set the CSS on the element already there
  | 'removed'     // took the element out of the document
  | 'none'        // nothing to do

// Install CSS as the text of the one <style id="dui-site-stylesheet">
// in the document, last in <head>; a null or blank CSS removes it.
// The CSS is set through textContent only — it is never parsed as
// markup, so nothing in it can become an element — and the element is
// created once and then replaced in place, so a change is one style
// recalculation and no flash of an unstyled document between two
// valid stylesheets.
export function applySiteStylesheet(
  css: string | null, doc: StyleDocument
): StylesheetEffect {
  const existing = doc.getElementById(DUI_STYLESHEET_ID)
  const text = typeof css === 'string' && css.trim() !== '' ? css : null
  if (text === null) {
    if (!existing) return 'none'
    existing.remove()
    return 'removed'
  }
  if (existing) {
    if (existing.textContent !== text) existing.textContent = text
    return 'replaced'
  }
  const element = doc.createElement('style')
  element.id = DUI_STYLESHEET_ID
  element.textContent = text
  doc.head.appendChild(element)
  return 'installed'
}

// Take the stylesheet out whatever the CSS was — safe mode, a
// cleared slot, logout, unmount.
export function removeSiteStylesheet(doc: StyleDocument): StylesheetEffect {
  return applySiteStylesheet(null, doc)
}
