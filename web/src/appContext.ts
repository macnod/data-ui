// The application's view context as <body> attributes — the
// designer's navigation hooks (docs/styling.md → Context
// attributes). Pure classification: App.tsx feeds the current
// state in on every commit and applies the map to document.body
// through applyAppContext; nothing here touches the DOM itself, so
// the rules are testable without one.
//
// The rule the whole contract rests on: the attributes describe the
// state the screen is showing now, never an older one. The caller
// passes the resolved type (never the pre-login placeholder), the
// requested record state, and omits what it has not resolved; an
// unresolved value is an absent attribute.

import { DUI_ATTR, DUI_VIEW } from './dui'

export interface AppContextInput {
  // signed out: only the login view is described
  loggedIn: boolean
  // the resolved API type key of the screen, or null
  type: string | null
  section: 'home' | 'admin' | 'settings' | null
  // what the main content shows (DUI_VIEW), or null while unresolved
  view: 'add' | 'edit' | 'record' | 'page' | 'list' | null
  guest: boolean
  // whether the current type is the signed-in user's landing page;
  // null when that cannot be known yet
  landing: boolean | null
  theme: 'light' | 'dark' | null
  safeMode: boolean
}

export type AttrMap = Record<string, string>

// The pre-login placeholder type key, never a real type.
export const INIT_TYPE = '__init__'

// The attribute map for INPUT. Signed out, it holds the login view
// alone (plus theme and safe mode, which are the document's, not the
// session's). Signed in, a resolved value is an attribute and an
// unresolved one is a missing key; the booleans are always spelled
// "true" / "false" so an attribute selector can tell them apart.
export function appContext(input: AppContextInput): AttrMap {
  const out: AttrMap = {}
  if (!input.loggedIn) {
    out[DUI_ATTR.view] = DUI_VIEW.login
  } else {
    if (input.view) out[DUI_ATTR.view] = input.view
    if (input.type && input.type !== INIT_TYPE) {
      out[DUI_ATTR.type] = input.type
    }
    if (input.section) out[DUI_ATTR.section] = input.section
    out[DUI_ATTR.guest] = input.guest ? 'true' : 'false'
    if (input.landing !== null) {
      out[DUI_ATTR.landing] = input.landing ? 'true' : 'false'
    }
  }
  if (input.theme) out[DUI_ATTR.theme] = input.theme
  if (input.safeMode) out[DUI_ATTR.safeMode] = 'true'
  return out
}

export interface AttrTarget {
  setAttribute(name: string, value: string): void
  removeAttribute(name: string): void
}

// Bring TARGET to NEXT from PREVIOUS: an attribute NEXT no longer
// names is removed, a changed or new one is set, an unchanged one is
// left alone. The caller keeps PREVIOUS as its own last map.
export function applyAppContext(
  target: AttrTarget, next: AttrMap, previous: AttrMap
): void {
  for (const name of Object.keys(previous)) {
    if (!(name in next)) target.removeAttribute(name)
  }
  for (const name of Object.keys(next)) {
    if (previous[name] !== next[name]) {
      target.setAttribute(name, next[name])
    }
  }
}

// Remove every context attribute of PREVIOUS from TARGET — the
// unmount path, so a remount starts from a clean body.
export function clearAppContext(target: AttrTarget, previous: AttrMap): void {
  for (const name of Object.keys(previous)) target.removeAttribute(name)
}
