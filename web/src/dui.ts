// The SPA's stable selector contract, version 1 — the one list of
// names a designer's stylesheet may target (docs/styling.md is the
// reference; tests/fixtures/css-interface.json is the same contract
// as data, and cssInterface.test.mjs plus tests/css-interface-tests.lisp
// hold the three together). Nothing here is read by the engine at
// runtime other than as a string: the names are spelled once so a
// typo cannot split the markup from the documentation.
//
// Two families. Context attributes go on <body> and change as the
// user navigates (data-dui-view, -type, -section, -guest, -landing,
// -theme, -safe-mode). Structural classes and data attributes mark
// generated elements (.dui-header, .dui-tab, data-dui-control, …).
// Behavior, permissions and keyboard semantics never depend on any
// of them: a stylesheet that hides a control hides it visually only.

export const DUI_ATTR = {
  view: 'data-dui-view',
  type: 'data-dui-type',
  section: 'data-dui-section',
  guest: 'data-dui-guest',
  landing: 'data-dui-landing',
  theme: 'data-dui-theme',
  safeMode: 'data-dui-safe-mode',
  tab: 'data-dui-tab',
  control: 'data-dui-control',
  field: 'data-dui-field',
  widget: 'data-dui-widget',
  form: 'data-dui-form',
  sort: 'data-dui-sort',
} as const

// data-dui-sort: on a sortable list header — "asc" or "desc" while
// that column is the sort, absent when it is not (aria-sort says the
// same thing to assistive technology).
export const DUI_SORT = {
  asc: 'asc',
  desc: 'desc',
} as const

// data-dui-view: what the main content shows. "login" only while
// signed out; otherwise the active Add form, the record form in its
// edit or read state (the target the URL asks for, before its data
// lands), the resolved page type, or the resolved ordinary list. The
// attribute is omitted, never stale, while the view is unresolved.
export const DUI_VIEW = {
  login: 'login',
  add: 'add',
  edit: 'edit',
  record: 'record',
  page: 'page',
  list: 'list',
} as const

// data-dui-section: the view switcher's three sections; the app
// section ("Home" in the UI) is "home".
export const DUI_SECTION = {
  home: 'home',
  admin: 'admin',
  settings: 'settings',
} as const

// data-dui-control: the generated action an element stands for.
export const DUI_CONTROL = {
  home: 'home',
  admin: 'admin',
  settings: 'settings',
  logout: 'logout',
  tab: 'tab',
  add: 'add',
  delete: 'delete',
  search: 'search',
  clear: 'clear',
  savedViews: 'saved-views',
  columns: 'columns',
  sort: 'sort',
  previous: 'previous',
  next: 'next',
  submit: 'submit',
  update: 'update',
  edit: 'edit',
  cancel: 'cancel',
  close: 'close',
  publicLink: 'public-link',
} as const

// data-dui-form: which compiled form a container or row renders.
export const DUI_FORM = {
  list: 'list-form',
  view: 'view-form',
  add: 'add-form',
  update: 'update-form',
} as const

// The structural classes. Every one is added beside the element's
// private class (app-header, field-row, …), which keeps its own
// rules: the dui- names are the designer's hooks and nothing else
// reads them.
export const DUI_CLASS = {
  shell: 'dui-shell',
  login: 'dui-login',
  notice: 'dui-notice',
  header: 'dui-header',
  banner: 'dui-banner',
  viewSwitcher: 'dui-view-switcher',
  viewButton: 'dui-view-button',
  tabs: 'dui-tabs',
  tab: 'dui-tab',
  content: 'dui-content',
  footer: 'dui-footer',
  pageDescription: 'dui-page-description',
  pageBody: 'dui-page-body',
  toolbar: 'dui-toolbar',
  filters: 'dui-filters',
  list: 'dui-list',
  listFooter: 'dui-list-footer',
  record: 'dui-record',
  form: 'dui-form',
  formTitle: 'dui-form-title',
  formActions: 'dui-form-actions',
  publicLink: 'dui-public-link',
  heading: 'dui-heading',
  markdown: 'dui-markdown',
  html: 'dui-html',
  field: 'dui-field',
  fieldLabel: 'dui-field-label',
  fieldValue: 'dui-field-value',
} as const

// The one <style> element the runtime stylesheet lives in.
export const DUI_STYLESHEET_ID = 'dui-site-stylesheet'

// Every context attribute name, for the fixture check.
export const DUI_CONTEXT_ATTRS: readonly string[] = [
  DUI_ATTR.view, DUI_ATTR.type, DUI_ATTR.section, DUI_ATTR.guest,
  DUI_ATTR.landing, DUI_ATTR.theme, DUI_ATTR.safeMode,
]
