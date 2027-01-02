# Styling the app

A Data UI app has two surfaces a designer can write for. The signed-in app — the single-page app behind the login, automatic guest sessions included — can carry one **runtime stylesheet**, saved in Admin → Styling and applied without a redeploy. Its content pages and records can carry **HTML fields**: source-edited fragments, sanitized on save. Both are restricted grammars, spelled here. Everything else — the login screen, the navigation, permissions, Markdown, and the default appearance when no stylesheet is saved — is the engine's.

The public documents at `/p/` are a third surface with a different rule: they publish the sanitized *content* of HTML fields with the site's own static styling, never the custom skin ([Discovery](#discovery-what-p-publishes)).

- [The contract idea](#the-contract-idea)
- [Context attributes on `body`](#context-attributes-on-body)
- [Structural classes](#structural-classes)
- [Generated actions](#generated-actions)
- [Fields and forms](#fields-and-forms)
- [Incidental markup](#incidental-markup)
- [The HTML field](#the-html-field)
- [The stylesheet slot](#the-stylesheet-slot)
- [A worked example](#a-worked-example)
- [Recovery](#recovery)
- [Discovery: what `/p/` publishes](#discovery-what-p-publishes)

## The contract idea

The names in this document are a contract, version 1. The same list exists three times and is held together by tests: as data in `tests/fixtures/css-interface.json`, as the constants the React components render with in `web/src/dui.ts`, and here. A stylesheet may target any name on this page and nothing else: every other class in the generated markup is private and changes without notice.

Two families. **Context attributes** go on `<body>` and change as the user navigates — they say what the screen is showing. **Structural classes and structural attributes** mark generated elements — they say what an element is. Behavior never depends on any of them: a stylesheet that hides a control hides it visually only, and the permissions, keyboard semantics and click handlers are unchanged.

## Context attributes on `body`

The app updates these on every commit, before paint, and removes them when it unmounts. Each is present or absent by rule; an absent attribute means "not resolved" or "does not apply", never a stale value from the previous screen.

### `data-dui-view`

What the main content shows. Values: `login`, `add`, `edit`, `record`, `page`, `list`.

- `login` — only while signed out. No other context attribute is set then except `data-dui-theme` and `data-dui-safe-mode`.
- `add` — the Add form is open.
- `edit`, `record` — a record's form in its Edit or View state. The value follows the *requested* target, so it is already right while the record's data is still loading and after a failed open.
- `page` — the current type is a `:page t` type.
- `list` — the current type is an ordinary list.
- Absent — the view is unresolved: the type is not yet known, or a history transition is under way and the screen does not yet show either the old or the new state.

The value always matches the current type. During a history transition (Back, Forward, a pasted link) nothing reports the previous screen: the attribute is omitted until the new state is resolved.

### `data-dui-type`

The resolved API type key of the current screen, exactly as the API spells it (for example `todos`, never the pre-login placeholder). Absent while unresolved or signed out.

### `data-dui-section`

Which part of the view switcher is active. Values: `home` (the switcher's Home), `admin`, `settings`. The app section is `home`; an ordinary type under Home is `home` too. Absent signed out.

### `data-dui-guest`

`true` when the session is the automatic guest login, `false` for a signed-in user. Always one of the two while signed in. Use it to give guests a simpler screen without hiding sign-in access.

### `data-dui-landing`

`true` when the current type is the signed-in user's landing page, as the login and Home rules resolve it (the per-user saved target, else the model's landing page); `false` on any other type. Independent of filters, of an open form and of the page the landing resolves to. Absent until the landing is known and signed out. A stylesheet scoped `body[data-dui-landing="true"][data-dui-view="page"]` styles the Home page and nothing else.

### `data-dui-theme`

`light` or `dark`, mirroring the `dark` class on `body` that the user's dark-mode setting toggles. Set on every screen, the login included.

### `data-dui-safe-mode`

`true` only while the runtime stylesheet is switched off for this page load ([Recovery](#recovery)). Absent otherwise. A stylesheet never sees its own `true`: in safe mode the stylesheet is not installed.

### Transitions

- **Loading a record from a link** — `data-dui-view` is `record` (or `edit`) from the first frame, with `data-dui-type` set; the form's fields fill in later.
- **Back and Forward** — the attributes change once, when the new state is resolved; there is no intermediate state naming the old screen.
- **Logout** — every attribute but `data-dui-theme` and `data-dui-safe-mode` goes, and `data-dui-view` becomes `login`.
- **Dark mode** — `data-dui-theme` flips with the setting, on any screen.

## Structural classes

Each class sits beside the element's private class (`app-header`, `field-row`, …), which keeps its own rules. The `dui-` names are yours; nothing in the app reads them.

### Shell

- `.dui-shell` — the root of every screen, signed in or out.
- `.dui-login` — with `.dui-shell`, the signed-out root (the login card).
- `.dui-notice` — the safe-mode notice, the first element of the shell while safe mode is on.
- `.dui-header` — the app header: the title or banner and the view switcher.
- `.dui-banner` — the app title, an `h1`: the banner slot's markup when the Styling banner is set, else the site title as a link home. The app header's own `h1`; a page body never adds another except an HTML field's.
- `.dui-view-switcher` — the Home / Admin / user / Logout cluster, inside `.dui-header`.
- `.dui-view-button` — each of its buttons.
- `.dui-tabs` — the type tab row, its own horizontal scroller.
- `.dui-tab` — each tab button; `data-dui-tab` names its type and `aria-current="true"` marks the active one.
- `.dui-content` — the `main` element between the tab row and the footer: every screen's content.
- `.dui-footer` — the footer slot, when the Styling footer is set.

The tab row is absent when the section has no types to show, and the switcher's Admin button is absent when the user may not use it. Style what is there; do not rely on a count.

### Page and list

- `.dui-page-description` — the type's page description block, above the toolbar, when the type declares one.
- `.dui-page-body` — a `:page t` type's body: every branch of it, the "not written yet" line and the loading line included.
- `.dui-toolbar` — the row holding the Add button and Delete Selected.
- `.dui-filters` — the filter bar: search, the chip pickers, the boolean and date filters, the Columns control, Clear filters, Save view.
- `.dui-list` — the list's `table` element.
- `.dui-list-footer` — the pagination row under the list: page buttons and the record count.

### Form and record

- `.dui-form` — the Add, Edit and View form container.
- `.dui-record` — with `.dui-form`, the View form of one record.
- `.dui-form-title` — its `h3`: `View todos`, `Add todos`, `Edit todos`.
- `.dui-form-actions` — its button row: Submit or Update, Edit, Cancel or Close, and the copy-link button.
- `.dui-public-link` — the copy-link button of a record's View form and of a page body.
- `.dui-heading` — a `:widget :heading` value, an `h2`.
- `.dui-markdown` — every rendered Markdown body.
- `.dui-html` — every sanitized HTML field on its live surface (the View form and the page body). Its paint is contained: an author's `lp-` class cannot lay out the page around it, wide content scrolls inside it, and media never exceeds the column. Author classes live under it: `.dui-html .lp-hero`.
- `.dui-field` — a field row: one label and one value.
- `.dui-field-label` — its label cell; empty when the label is hidden on this form, but the cell is always there.
- `.dui-field-value` — its value cell: the input, control or read-only text.

## Generated actions

`data-dui-control` marks a generated action with one value:

- View switcher: `home`, `admin`, `settings`, `logout`.
- Tabs: `tab` (with `data-dui-tab`).
- List: `add`, `delete` (Delete Selected), `search` (the search and "Not…" inputs), `clear` (the × buttons and Clear filters), `saved-views` (Save view), `columns` (Columns), `sort` (a sortable header), `previous`, `next` (First / Prev and Next / Last).
- Form: `submit`, `update`, `edit`, `cancel`, `close`, `public-link`.

Native state stays native: a disabled button is `disabled`, an expanded popover control is `aria-expanded="true"`, the active tab is `aria-current="true"`, and a sorted column carries `aria-sort` with `data-dui-sort="asc"` or `data-dui-sort="desc"`. A control that does not apply is absent — `edit` only when the user may edit, `delete` only when the ✕ column is shown, `settings` only when the model has a settings type.

## Fields and forms

- `data-dui-form` — which compiled form an element renders: `list-form` on the list table and its rows, `view-form` on the View form and its rows, `add-form` on the Add form, `update-form` on the Edit form.
- `data-dui-field` — the field key, on every field row, on a bare heading, and on each list header and cell.
- `data-dui-widget` — the field's widget name (`textbox`, `markdown`, `html`, …), on the same elements; an empty string on a field with no widget.

So one rule reaches every read-only Markdown value — `[data-dui-form="view-form"] [data-dui-widget="markdown"]` — or one field on one form — `[data-dui-form="update-form"] [data-dui-field="body"]`. Under a field row the native input is the element's own `input`, `select` or `textarea`; the row is the stable hook, the control inside it the native thing to style. Rows exist only for fields the form shows: skipped widgets (password, file, button, hidden in View) render nothing.

## Incidental markup

Everything else the app generates is private: `app-header`, `view-switcher`, `field-row`, `field-label`, `field-value`, `markdown-body`, `page-body`, `list-footer`, `pagination`, `chip`, `region-table`, the pickers' panels. They carry the layout the default appearance depends on, they are renamed as the app changes, and no stylesheet should target them. A rule that must reach inside a contract element can use the contract class and a descendant selector — `.dui-tabs button`, `.dui-field-value input` — which depends only on native element names.

## The HTML field

A text column can be declared `:ui (:widget :html)` — on an ordinary stored text column, or on a page field over one. In the app it edits as source: a monospace textarea on the Add and Edit forms. On the View form and the page body it renders as the fragment; everywhere else — a list cell, a tooltip, a child region's row, a read-only field on an Edit form — it reads as text: tags dropped, entities decoded, an image as its alt.

**Who may write it.** Whoever may write the row: the content type's own create or update permission. No Styling permission is involved. The fragment grammar below is the same for every writer.

**On save** the engine reduces the source to the grammar and stores the result; the reopened source is the sanitized value, never what was typed. A value that cannot be processed — over 65,536 characters, nested past the walk's bound — is rejected whole with a message, never truncated.

### The grammar

- **Tags** — `section article nav header footer aside div span h1 h2 h3 h4 h5 h6 p strong em b i u s small sup sub code pre blockquote br hr ul ol li dl dt dd table caption thead tbody tfoot tr th td figure figcaption a img video`. Tags are lowercased. Scripting, styling, embedded and foreign content (`script`, `style`, `noscript`, `template`, `iframe`, `object`, `embed`, `svg`, `math`, `canvas`, `audio`, …), metadata (`head`, `title`, `meta`, `link`, `base`) and every form control (`form`, `input`, `button`, `textarea`, `select`, `option`, `label`, …) are removed with their content. Comments, doctypes and processing instructions go. Any other unknown tag is unwrapped: its children survive.
- **Attributes** — every element may keep `class`, `title` and `aria-label`. Nothing else: no `id`, `name`, `style`, `data-*`, event handler, `tabindex`, `target`, `aria-hidden` or any other attribute survives.
- **Classes** — tokens matching `lp-[A-Za-z0-9_-]+` only (`lp-hero`, `lp-nav`, `lp-card_1`); anything else is dropped. `lp-` is your namespace: no engine class can be borrowed and no engine rule can catch yours.
- **Anchors** — `href` may be `#/app` or `#/app?…` (an in-app link; on `/p/` it is rewritten to open the app), a site path under `/p/`, an absolute `https://` URL without credentials, a `mailto:` address, or a `tel:` number. Everything else is dropped and the anchor keeps its text: other schemes, `http:`, protocol-relative URLs, `javascript:`, `data:`, traversal, controls, bad escapes.
- **Images** — `src` must be an uploaded file's public path, `/p/files/<type>/<path>.png` (or another served image extension); `alt` is kept; `width` and `height` are kept as whole pixels up to 10,000. An image whose source fails becomes its alt text, or nothing. No `srcset`, `style`, or remote source.
- **Video** — `src` must be an uploaded `.mp4` under `/p/files/`. `controls`, `playsinline` and `preload="metadata"` are forced on; `autoplay`, `loop`, `muted` and `poster` never survive. A video whose source fails disappears.
- **Text** — as written, with `&`, `<` and `>` escaped in the stored form.

Media is a path, not a grant: each request for it is still authorized by the file route. A private image's path can stand in a public fragment; the route refuses it to a reader who may not see the file.

## The stylesheet slot

Admin → Styling has four slots. Three hold restricted HTML — `banner`, `footer`, `heading`, the app's chrome — and the fourth, `stylesheet`, holds **CSS** for the whole signed-in app. The value is saved exactly as typed, or rejected whole with a line, a column and a reason; nothing is applied partially.

**Who may write it.** Saving, changing, or renaming a row into or out of the `stylesheet` slot needs the `styling` role's *create* permission on the Styling type, beside update on the row. A broad row grant alone cannot publish CSS: access to the row lets a user edit the three HTML slots, not the stylesheet. The other slots' writers need no Styling permission beyond the row.

**How it reaches the app.** `/api/info` carries the CSS as `stylesheet` when the slot holds valid CSS. The signed-in app installs it as the text of one element, `<style id="dui-site-stylesheet">`, last in `<head>`, and replaces that text in place when the slot is saved or cleared — no reload. It is never parsed as markup. A save shows at once; a transport failure keeps the last good stylesheet; logout takes the element out. Treat the CSS as visible to every user of the app: never a secret in it. The login screen is never styled by it, and `/p/` never receives it.

### The grammar

A restriction of CSS, checked as syntax. Accepted text is stored byte for byte.

- **Rules** — `selector { property: value; … }` with a non-empty selector list and a non-empty block. Selectors may use type selectors, `*`, classes, ids, attribute selectors, the combinators `> + ~` and descendant space, the state pseudo-classes (`hover`, `focus`, `focus-visible`, `active`, `disabled`, `checked`, `first-child`, `last-child`, `nth-child(…)`, `not(…)`, `is(…)`, `where(…)`, `lang(…)`, …), and a comma-separated list.
- **At-rules** — only `@media`, with a non-empty query and block, nested to three deep. No `@import`, `@font-face`, `@supports`, `@keyframes` or any other at-rule.
- **Properties** — a closed list: color and backgrounds (`color`, `background-color`, `background` with gradients), typography (`font-family`, `font-size`, `font-weight`, `font-style`, `line-height`, `letter-spacing`, …), text and wrapping (`text-align`, `text-decoration`, `text-transform`, `white-space`, `overflow-wrap`, …), spacing (`margin*`, `padding*`, `gap`, `row-gap`, `column-gap`), borders and radius (`border*`, `border-radius`, `outline*`), shadows (`box-shadow`, `text-shadow`), box sizing and dimensions (`box-sizing`, `width`, `height`, `min-*`, `max-*`, `aspect-ratio`), `display` including `none`, the flex and grid families (`flex-*`, `grid-*`, `place-*`, `align-*`, `justify-*`, `order`), lists (`list-style-type`, `list-style-position`), overflow (`overflow`, `overflow-x`, `overflow-y`), and media fit (`object-fit`, `object-position`).
- **Custom properties** — `--lp-*` only (`--lp-navy`, `--lp-measure`), read with `var(--lp-navy, fallback)`. `var()` must name an `--lp-` property, in values, in other custom properties and in fallbacks alike.
- **Functions** — `var()`, `calc()`, `min()`, `max()`, `clamp()`, `rgb()`, `rgba()`, `hsl()`, `hsla()`, `linear-gradient()`, `radial-gradient()`, `repeat()`, `minmax()`, `fit-content()`. A positive list, checked at every depth: a new function a browser adds is refused until the list names it.
- **Not allowed** — `position` and the offsets (`top`, `right`, `bottom`, `left`), `z-index`, `transform`, `opacity`, `visibility`, `pointer-events`, `cursor`, `filter`, `animation`, `transition`, `content`, `behavior`, `binding`: they are refused by not being on the list. No `url()` or any other loading function, no escapes (backslashes), no `<`, no control characters. Comments are fine; strings are single-line. The cap is 65,536 characters.

This limits what a stylesheet can do to the page; it is not a sandbox. A trusted author can still hide the interface — `* { display: none }` is within the grammar — which is what [Recovery](#recovery) is for. Style with the contract's names and the layout properties, and leave space inside containers so a focus ring stays visible.

## A worked example

A landing page. The content is a `:page t` type over a private content type whose body column is `:widget :html`; the page's View form declares that field alone with its label hidden and no `:heading` widget, so the fragment supplies its own headline. This is the stored source — as the sanitizer keeps it, lowercased, attributes in order:

```html
<nav class="lp-nav"><a href="#/app?type=examples">Examples</a></nav>
<section class="lp-hero">
  <h1>Notes from the widget test site</h1>
  <p class="lp-lede">A sanitized lede with an <a href="https://data-ui.com/">outbound link</a>.</p>
  <img alt="The first image" src="/p/files/images/hw-one.png" width="120">
</section>
<section class="lp-band">
  <h2>Three cards</h2>
  <div class="lp-cards">
    <article class="lp-card"><h3>First</h3><p>Body text.</p></article>
    <article class="lp-card"><h3>Second</h3><p>Body text.</p></article>
    <article class="lp-card"><h3>Third</h3><p>Body text.</p></article>
  </div>
</section>
<p><a class="lp-cta" href="#/app?type=examples">Open the examples</a></p>
```

The stylesheet, saved in Admin → Styling. Every rule is scoped to the guest landing page and to the author's own classes, so no other screen moves:

```css
/* The guest landing page only: every rule carries the scope. */
body[data-dui-guest="true"][data-dui-landing="true"][data-dui-type="home"][data-dui-view="page"] {
  --lp-navy: #0b1f3a;
  --lp-cream: #f6f1e7;
  padding: 0;
  background-color: var(--lp-cream);
}
body[data-dui-guest="true"][data-dui-landing="true"][data-dui-type="home"][data-dui-view="page"] .dui-header {
  background-color: var(--lp-navy);
  color: #fff;
  margin: 0;
  padding: 1rem 2rem;
}
body[data-dui-guest="true"][data-dui-landing="true"][data-dui-type="home"][data-dui-view="page"] .dui-page-body {
  max-width: none;
  margin: 0;
}
body[data-dui-guest="true"][data-dui-landing="true"][data-dui-type="home"][data-dui-view="page"] .dui-tabs,
body[data-dui-guest="true"][data-dui-landing="true"][data-dui-type="home"][data-dui-view="page"] .dui-toolbar,
body[data-dui-guest="true"][data-dui-landing="true"][data-dui-type="home"][data-dui-view="page"] .dui-public-link {
  display: none;
}
.dui-html .lp-nav {
  display: flex;
  gap: 1.5rem;
  padding: 1rem 2rem;
  background-color: var(--lp-navy);
}
.dui-html .lp-nav a,
.dui-html .lp-cta {
  color: #fff;
  font-weight: 600;
  text-decoration: none;
}
.dui-html .lp-hero {
  display: grid;
  grid-template-columns: repeat(2, minmax(0, 1fr));
  gap: 2rem;
  align-items: center;
  padding: 3rem 2rem;
  background: linear-gradient(to right, var(--lp-navy), #16345c);
  color: #fff;
}
.dui-html .lp-hero img {
  width: 100%;
  max-width: 28rem;
  aspect-ratio: 16 / 9;
  object-fit: cover;
  border-radius: 0.5rem;
}
.dui-html .lp-band {
  padding: 2rem;
}
.dui-html .lp-cards {
  display: grid;
  grid-template-columns: repeat(3, minmax(0, 1fr));
  gap: 1.5rem;
}
.dui-html .lp-card {
  padding: 1.25rem;
  border: 1px solid var(--lp-navy);
  border-radius: 0.5rem;
}
.dui-html a:focus-visible {
  outline: 3px solid #fff;
  outline-offset: 3px;
}
@media (max-width: 720px) {
  body[data-dui-guest="true"][data-dui-landing="true"][data-dui-type="home"][data-dui-view="page"] .dui-header {
    padding: 0.75rem 1rem;
  }
  .dui-html .lp-hero,
  .dui-html .lp-cards {
    grid-template-columns: 1fr;
  }
}
```

The guest keeps sign-in access: the header's switcher is restyled, not hidden. The three cards collapse to one column in source order on a phone. The fragment's own `<h1>` is the page's headline in the app and in the `<title>` and structured data of its public document.

## Recovery

A stylesheet that hides what it should not — the navigation, the Styling tab itself, everything — is recoverable without the app:

1. Open the app with `/?nostyle=1` (the query, before the `#`). The stylesheet is not installed for that page load, and a notice says so at the top of every screen.
2. Repair or clear the slot: Admin → Styling → the `stylesheet` row.
3. Open `/?nostyle=0` to install it again.

The switch is remembered for the tab (its session storage, under the key `dui-nostyle`), so it survives the app's own hash navigations and a reload. A stylesheet that is merely ugly needs none of this: edit the row and the app updates in place.

## Discovery: what `/p/` publishes

The public documents — a page, a record, a type index, the root index, the feed — are rendered by the server for readers who are not signed in, crawlers included. They publish the **content** of HTML fields and none of the skin:

- An HTML field is rendered as the sanitized fragment under `<div class="html-body">`. Its in-app links (`#/app?…`) are rewritten to open the app from the public page; external `https://` links open a new tab; media paths are the public file paths, each still authorized when requested.
- Where a fragment contributes to a title, a description, a feed excerpt or the structured data, it contributes plain text: no source tag survives.
- A body-only page — no `:heading` widget — supplies its own headline: the first `<h1>` of its fragments is the page's heading, so the document's `<title>` and its WebPage structured data agree with the body. The site header keeps its own `<h1 class="site">` above the article. A page with a `:heading` widget, or a Markdown-only page, is unchanged.
- The documents keep the site's static stylesheet and its own readable layout. The runtime stylesheet, the context attributes and the contract classes exist only in the signed-in app: a public document carries no `data-dui-*` attribute and no `dui-` class.

The `banner`, `footer` and `heading` slots do reach `/p/` as before, sanitized. The `stylesheet` slot does not.
