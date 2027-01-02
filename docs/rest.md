# REST API Reference

All endpoints are defined in `lisp/rest.lisp` using Hunchentooth `define-easy-handler`. Authentication is JWT-based (access + refresh tokens via `/api/login` and `/api/refresh`). Most data endpoints require a valid access token in the `Authorization` header.

**Authorization.** Authentication (a valid access token, or a query token on `/api/file`) is required on every data endpoint — a missing or invalid token is a 401. Authorization then depends on the operation. Reads, updates, deletes, and actions on *existing* rows are decided by the caller's permissions on that row's own resource (`docs/roles.md`): a caller holding none of a type's roles still reaches a row a role on that row grants. `/api/list` and `/api/column` on an ordinary type return only the rows the caller can read (an authenticated caller with no readable rows gets a successful empty result, not an error); rollup and built-in types keep their type-level list gate, and a denied list there surfaces as the backend's 400. Create stays gated on the type resource (`POST /api/insert`, `POST /api/upload` — no row resource exists yet), as do the pre-row validation endpoints (`/api/validate-*`), app-level metadata (`/api/types`, `/api/info`, `/api/css-variables`), and type-tab visibility. "Public" in this document means a role held by an authenticated user; under `/api/*` that is the only meaning — anonymous access lives under `/p/`, where a `public` grant on a row of an eligible type in a `:guest-allowed` model is anonymous read of that row's View-form projection, exactly what the guest token already reaches.

## Public pages

Rendered on request, no token or JavaScript required. The anonymous reach never exceeds the guest token's reach, and is a strict subset of it: eligibility requires `:guest-allowed t` *and* type-level guest read (`docs/model-reference.md` → Public pages).

- `GET /p/` — the landing page's document when the model's `:landing-page` names a public `:page t` type with a content row, else the root index (one entry per eligible type, followed by each written public page). `GET /p/<type>/` — the type index (newest first, page description rendered) for an eligible row type, or the page document for a public `:page t` type (404 without a content row, except a 301 to `/p/` for the landing page). `GET /p/<type>/<uuid>` — one record (its View-form projection; no action buttons, forms, or SPA chrome). HTML `<head>` carries `viewport`, optional `<link rel="icon">` (from `:publisher :logo`), Open Graph tags (including `og:image:alt` when caption/alt is non-blank), `twitter:card` (`summary_large_image` with an image, else `summary`), `article:published_time` / `article:modified_time`, optional `article:author` (when the declared author row is public) and `article:tag` (from `:keywords-field`; never `<meta name="keywords">`), and a `BlogPosting` JSON-LD block carrying optional `author` (`Person` + `url`), `publisher` (`Organization` + absolute `ImageObject` `logo`), and `keywords` (JSON array) — or a `WebPage` JSON-LD block with `og:type` `website` and no `article:` / feed tags on `:page t` documents.
- `GET /p/<type>/rss.xml` — the per-type RSS 2.0 feed (newest 50 items, full `<content:encoded>`, permalink guids, optional `<dc:creator>` from the author field, and optional `<category>` elements from `:keywords-field`).
- `GET /p/files/<type>/<path>` — public file bytes: a guest-readable row of an fs-backed file type, extension whitelisted (png / jpg / jpeg / gif / webp as their image types, mp4 as `video/mp4`, and pdf as `application/pdf`; svg and html are refused, since both can run script on the site's origin). Every file answer carries `Accept-Ranges: bytes`, and one `bytes=` range on a GET is served — so a visitor can seek a Markdown video block (`docs/model-reference.md` → Markdown video blocks): 206 with `Content-Range: bytes <first>-<last>/<length>` (`bytes=<first>-<last>`, with a last position past the end clamped to the file's last byte; `bytes=<first>-` to the end of the file; `bytes=-<n>`, the last n bytes, the whole file when n is longer), and 416 with `Content-Range: bytes */<length>` and `Cache-Control: no-store` when the range names no byte (a first position at or past the length, a last position below the first, a suffix of 0). Anything else — several ranges, another unit, an empty range, whitespace — and any other method (a `HEAD` carries the full 200's headers and no body) answers the full 200. Still no conditional requests. A private file and a missing file are both 404.
- `GET /favicon.ico` — delegates the model's `:publisher :logo` (`/p/files/<type>/<path>`) through the public file route when `:guest-allowed t` and the row is guest-readable (returning the image's exact MIME type, `Cache-Control: public, max-age=3600`, `X-Content-Type-Options: nosniff`, and `HEAD` support); plain 404 (`no-store`) when no logo is declared, guest login is off, or the file row is missing/private (never the SPA shell).
- `GET /sitemap.xml` — root, every written public page (except the landing page, already listed as root), every eligible type index, and every public record, with `<lastmod>` on records only. 404 when the model has guest login off.
- `GET /robots.txt` — `User-agent: *`, `Allow: /`, one absolute `Sitemap:` line.
- `GET /` — and every path that is neither a real file of the frontend build nor an API path nor a public path — is the app shell (the SPA's `index.html`). On a model whose `:landing-page` names a public `:page t` type with a content row (so that `/p/` serves the landing page's document) the shell carries, before `</head>`, the public site's `meta description`, `og:type` `website`, `og:title`, `og:description`, `og:site_name`, and `twitter:card` `summary` (the site title and the description of that document), and, first in `<body>`, a `<noscript>` anchor to `/p/`; that answer is `Cache-Control: public, max-age=60` with no `Last-Modified` (no conditional requests, no `Range`). On every other model — guest login off, or a `/p/` that is the root index — the shell is the static file byte for byte, with Hunchentoot's static headers. No canonical tag and no `og:url`, because the shell's address is the bare domain.

Status rules: 301 (permanent) between slash spellings (`/p` → `/p/`, `/p/<type>` → `/p/<type>/`, `/p/<page>` → `/p/<page>/`, the landing page's `/p/<page>` and `/p/<page>/` → `/p/` whether written or not, `/p/<type>/<uuid>/` → the no-slash form); 404 is a plain text body that never falls through to the SPA shell; 405 for anything but GET / HEAD (`Allow: GET, HEAD`); 503 only while the model or RBAC is uninitialized (`Retry-After: 5`); a model switch is an accepted few seconds of plain 500s. Malformed percent escapes and invalid UTF-8 in the path are the server's own 400. Headers: `Cache-Control` by artifact and status (documents and robots `max-age=60`, files `max-age=3600`, 301s `max-age=3600`, every error `no-store`), `X-Content-Type-Options: nosniff` always.

The document CSP is `default-src 'none'; img-src 'self'; media-src 'self'; style-src 'unsafe-inline'; base-uri 'none'; form-action 'none'`. Only a document rendering a nonblank `:widget :code` field adds `script-src 'sha256-…'` for one fixed inline module (`lisp/public-code.js`, hashed at load time). It highlights and copies text already present in the HTML. No row value is inserted into the script. Markdown code fences alone never enable it. The JSON-LD block is inert data.

On `GET /api/list` and `GET /api/item`: records of a public type carry an optional `public-url` — a string, the absolute `/p/<type>/<uuid>` page for that row, computed from a fresh guest-read check (so a revoked role drops the key on the next read). On `GET /api/list` for a public `:page t` type, its one record carries `public-url` — the absolute `/p/` or `/p/<page>/` URL, with no row check. Absent means "use the SPA hash" — the key is omitted, never `null` or empty.

## Data retrieval

**Timestamps.** Every `:type :timestamp` value is read in the caller's time zone on input and rendered in it on output, and stored as UTC — see [Timestamps and the caller's time zone](#timestamps-and-the-callers-time-zone). A UTC caller's traffic is unchanged.

**Empty values in records.** On `GET /api/list`, `GET /api/item`, and `GET /api/value`, a record field with no value is JSON `null` when the field is a scalar (text, number, boolean, timestamp, uuid, a `:target` reference, a password, an `:avg` / `:sum` / `:count` aggregate) and `[]` when the field is list-valued (`:type :list`, a `:join-table` field, or a `:list` / `:distinct` aggregate). The envelope's collections (`records`, `allowed-values` entries, `type-roles`) are always arrays, `[]` when empty. The conversion happens at the REST edge (`wire-record` in `lisp/rest.lisp`); `be-list` / `be-rec` / `be-val` still return Lisp nil to internal callers. Inbound, `null` and `[]` both decode to nil, so either spelling of an empty value sent back on an update means the same thing (an explicit clear); leave a key out to leave its column untouched.

### `GET /api/list`

List records for a type. Returns records, form schemas (`list-form`, `add-form`, `update-form`, `view-form`), `allowed-values` for dropdown/checkbox fields, permission flags (`create`, `delete`, `update`), the type's RBAC role names (`type-roles` — see [`POST /api/insert`](#post-apiinsert)), and paging keys `total` and `sort`. Each of `add-form`, `update-form`, `view-form` may carry `hide-list` (a JSON boolean) beside its field entries; `true` means the client should hide the list table, pagination, and record count while that form is open; absent (and `false`, the explicit-show spelling) means show; `list-form` never carries it. `/api/item`'s `fields` object is the same form-schema plist, so the flag rides there too; clients that read only `record` can ignore it.

**Parameters:**

| Param | Required | Default | Meaning |
|-------|----------|---------|---------|
| `type` | yes | — | Type key, e.g. `todos`, `users` |
| `form` | no | `list-form` | `list-form` \| `update-form` \| `add-form` \| `view-form` |
| `filters` | no | — | JSON list of `[type field operator value]` rows; `in` / `not-in` take a non-empty list of the field's atom type (join-table fields may also be targeted, e.g. `["tags","name","in",["chores","errands"]]`; a target-keyed row names the FK target's type and identity column, e.g. `["users","name","in",["admin"]]` — the reference chip picker's and list-cell chips' emission; a field-keyed `in` / `not-in` on a singular reference field — `[listedType, fkFieldKey, "in", […]]`, e.g. `["notes","item","in",["<item title>"]]` — takes display names and target-row UUIDs and compares the FK storage column; a target-keyed row must name a type the listed type's list view joins, and one naming a type it does not join is a 400 whose message names the supported spelling — a joined type's singular reference field to it, see **Filter operators**) |
| `limit` | no | `20` | Max records; non-negative integer; clamped server-side to `200` |
| `offset` | no | `0` | Records to skip; non-negative integer |
| `sort` | no | — | `"field:asc"` / `"field:desc"`; direction defaults to `asc`; field must be `:sortable t` |
| `search` | no | — | Free-text term, ILIKE against `:searchable t` fields; trimmed; blank ignored; clamped to 200 chars |

**Filter operators** (lowercase in JSON): `eq`, `ne`, `gt`, `lt`, `gte`, `lte`, `like`, `ilike`, `not-like`, `not-ilike`, `in`, `not-in`, `has-all`, `fk-eq`. Filters may target a joined table's fields (the example above targets the `tags` joiner through the listed type). `has-all` is field-scoped instead — the row is `[listedType, m2mFieldKey, "has-all", values]` — and targets the listed type's M2M list field (the field must declare `:join-table`); values AND: the record must have all of them (`in` stays has-any). A reference-chip row is target-keyed — `[targetType, targetIdentityColumn, "in", values]`, e.g. `["users","name","in",["admin"]]` — comparing the target's identity display values directly against the joined target table (union within the row; unknown names match zero rows, never a 400). `eq` / `ne` on a singular reference field (a listed-type field carrying `:target`, no `:join-table`) accepts a display name or a target-row UUID: non-UUID display names resolve to the target row's UUID before the compare, UUID-shaped strings bind as UUIDs without an existence check, and the comparison is the FK storage column (join-free; no join is pulled in); a null value keeps the `IS NULL` / `IS NOT NULL` translation. Unknown non-UUID display names are a 400 (resolved, unlike the target-keyed reference-chip row's match-zero). `in` / `not-in` on a singular reference field — the field-keyed row `[listedType, fkFieldKey, "in", […]]`, e.g. `["comments","post","in",["<post title>","<uuid>"]]` — take the same two spellings element by element: each non-UUID display name resolves to the target row's UUID before the compare and each UUID-shaped string binds as a UUID, and the comparison is `IN` / `NOT IN` against the FK storage column with no join pulled in. One unknown non-UUID display name rejects the whole row with a 400, and `not-in` never matches a row whose FK is NULL (SQL's `NOT IN` is not true for NULL). `fk-eq` compares the same storage column with the raw row uuid: the row is `[listedType, fkFieldKey, "fk-eq", rowUuid]`, e.g. `["comments","post","fk-eq","<uuid>"]` — field-scoped to the listed type's singular `:target` field (no `:join-table`); values are uuids only (`nil`, `:null`, and display names are rejected); cross-type `fk-eq` rows and rollups are rejected. On every other operator a cross-type row must name a type the listed type's list view joins — the listed type itself, or one of its `:main` view `:tables`. A row naming any other type is a 400: that view's join selects from no other table, so the comparison could not be made (it used to be a 500). The message names the supported spelling when one exists — filter through a joined type's singular reference field to the wanted type, `[joinedType, fkFieldKey, operator, values]`, so `["states","name","in",["10 Open","20 Planning"]]` on a `notes` list is written `["items","status","in",["10 Open","20 Planning"]]`, a row on the `items` that view joins — and says the filter cannot be expressed against the listed type when no joined type, the listed type included, carries a singular reference field to it.

**Response** (in addition to `records`, forms, `allowed-values`, permission flags): `total` (always present — pre-paging count of matching records; may exceed the number of returned records) and `sort` (the effective sort: `{"field": "...", "dir": "asc"|"desc"}`). When no sort was requested, `sort` reports the type's `:default-sort` declaration when one exists, else the rollup default policy (first sortable measure, `desc`) on a rollup type, else `null` on a base type. Among the form field entries, fields with a `:join-table` carry `record-lookup` — `{"type": ..., "field": ...}`, the `/api/value-id` parameters that resolve a chip value to its row (omitted on every other field) — and singular-target fields keep their `target` / `column` keys plus the records' `"<field>-id"` siblings, unchanged. Every form field entry (list-form, add-form, update-form, view-form) also carries `identity` — a JSON boolean, `true` on fields whose model entry declares `:identity t` (a natural-key participant), `false` on every other field; the frontend uses it as its first rung for naming a row in delete confirmations and failure banners (`docs/model-reference.md` → Identity fields). Every form field entry also carries `timestamp` — a JSON boolean, `true` where the field's value is a timestamp cell (an own `:type :timestamp` column, an injected timestamp a form names, a `:target` field or `:join-table` list displaying a timestamp column, a rollup's `:timestamp` measure), `false` on every other field — the frontend's cue to render the value in the user's Timestamp Format where it is only read; records and `/api/column` values stay wire-shaped. A field whose `:ui` declares `:hidden-by-default t` carries `"hidden-by-default": true` on every form entry likewise (the verbatim `:ui` passthrough; an explicit `nil` serializes `false`) — a frontend list-column default only, with records and `/api/column` unaffected (`docs/model-reference.md` → `:ui` subkeys). Records also carry one `"<field>-captions"` sibling per captioned image field the form names (a field whose `:ui` declares `:caption` — see `docs/model-reference.md` → `:ui` subkeys): an array of `{"name": <path>, "caption": <text>}` objects, each pair built from one view row so a caption never travels to another image. The image field's own value keeps its shape (an `:image-list` stays an array of path strings). A row whose caption is null or blank yields no pair, and the key is **omitted entirely** when there are no pairs — never `[]` or `null`. The sibling rides `GET /api/list` and `GET /api/item` records alike (and the public pages' guest reads); the public page shows the caption as its figure's `<figcaption>` and alt text; `/api/column` returns the field's values only and never carries it. A client matches a caption to its image by exact `name`, never by position.

**Per-record flags:** every record object carries `update` / `delete` JSON booleans computed from the caller's permissions on that record's own resource (row-level — the same gate as [`POST /api/update`](#post-apiupdate) / [`POST /api/delete`](#post-apidelete); a creator with `create` but no type-level `update` gets `update: true` on rows her exclusive role sits on). Rollup records carry both `false`. The envelope `create` / `update` / `delete` flags stay type-level (Add / Delete Selected gating, legacy consumers). `/api/column` is unaffected — it projects one field key per row and discards the record plists, so the flag keys never reach its output.

**400 errors:** non-integer `limit`/`offset`; unknown sort field, non-`:sortable` field, or bad direction; non-blank `search` on a type with zero `:searchable` fields; an unknown non-UUID display name in an `eq` / `ne` / `in` / `not-in` filter on a singular reference field (under `in` / `not-in`, one such element rejects the whole row); a filter row naming a type the listed type's list view does not join (its message names the supported spelling — a joined type's singular reference field to that type — or says the filter cannot be expressed against the listed type).

**Rollup types:** `type` may name a read-only analytical (rollup) type — served from the same surface (see `docs/model-reference.md` → List queries and → Rollup types). Only list-family endpoints accept a rollup: `/api/list` and `/api/column` work; `/api/item`, `/api/id`, `/api/value`, `/api/value-id`, `/api/validate-*`, `/api/actions`, and `/api/upload` reject one. Rollup responses carry `create`/`update`/`delete` all `false`, and `total` is the grain-row count.

**Page types:** `type` may name a `:page t` type (a read-only projection of one content row; see `docs/model-reference.md` → Page types). A page response returns 0 or 1 record, carries `view-form` but no `list-form`, ignores `limit` / `offset`, and carries `create`/`update`/`delete` all `false` plus `page-type: true`. `filters`, `sort`, and non-blank `search` are 400s (the page's row selection is model-declared). Every non-list endpoint rejects a page type the way it rejects a rollup — `/api/item`, `/api/id`, `/api/value`, `/api/value-id`, the validate endpoints, `/api/actions`, and the writes — and `/api/column` rejects one too (a page is not a column source), as does `/api/upload` (a deterministic 400 before any file work). The app addresses a page by type alone (`/#/app?type=privacy`), even when its tab is hidden.

### `GET /api/item`

Fetch a single record by UUID. The `record` object carries the same per-record `update` / `delete` JSON booleans as `/api/list` (row-level, computed from the caller's permissions on this record's own resource). A base `:user-setting` row (`:settings`) is readable only by its own user and an admin-role holder: anyone else gets a null result.

**Parameters:** `type`, `id`; optional `form`, default `update-form`, accepts `view-form`.

### `GET /api/id`

Resolve a record UUID from filters (or pass a bare UUID through). Row-level: the caller needs `read` on the matched row's own resource; a match the caller cannot read resolves to a null result.

**Parameters:** `type`; `filters` (a JSON filter list, or a single UUID string).

### `GET /api/value`

Fetch a single column value from a record. Row-level: the caller needs `read` on the record's own resource; a denied read returns a null value.

**Parameters:** `type`, `id`, `field`; optional `form` naming a valid form (`update-form`, `view-form`, …).

### `GET /api/value-id`

Resolve a record UUID by a field value — the identity-lookup arm of `/api/id`, through `be-value-id`; it returns an ID and does not read any column's value. Same row-level read gate: a value the caller cannot read resolves to a null result. This is also the built-in frontend's chip-to-record lookup (highlighted join-table cell chips resolve their displayed values here); a miss — no match, or a row the caller cannot read — is `result: []`; more than one match is an error (500, "More than one match.") — the chip lookup reads it as a miss.

**Parameters:** `type`, `field`, `value`. A `value` for a field that displays a timestamp column is read in the caller's time zone ([Timestamps and the caller's time zone](#timestamps-and-the-callers-time-zone)).

### `GET /api/column`

Fetch all values for a column across a type. Unpaged / full-set: this endpoint ignores the paging parameters (it exists to feed dropdowns and autocomplete, not paged tables). Accepts rollup types; rejects page types (400 — a page is not a column source).

**Parameters:** `type`, `field`; optional `form`, default `list-form`, accepts `view-form`.

## Timestamps and the caller's time zone

Every `:type :timestamp` value is stored as a UTC wall clock in the zone-less shape `YYYY-MM-DDTHH:MM:SS` (a `T` or a space between date and time; seconds required). The shape carries no zone, so the zone is the caller's: the `time-zone` field of the caller's `settings` row, an IANA name such as `America/Los_Angeles`. Blank, `null`, a missing settings row and a name the server's zone repository does not hold all mean UTC, which is also what every settings row starts with; an unknown name is rejected on write by the `time-zone` validation. The zone is read once per request (one indexed settings lookup, uncached, so a settings change applies to the next request) and used at the REST edge only: **input is read in the caller's zone and stored as UTC; output is rendered in the caller's zone.** A caller on UTC sends and receives the stored strings unchanged.

- **Output** — the records of `GET /api/list` and `GET /api/item` (a `created-at` / `updated-at` a form names included), the value of `GET /api/value`, the `values` of `GET /api/column`, and every timestamp `allowed-values` palette — converted whether or not the response holds records — are strings in the caller's zone. A `null` timestamp stays `null`. A stored string that names no real wall clock — the leftover of a text column, `2026-02-30T10:00:00` — is returned as it stands, as it is to a caller on UTC: no zone can render it. A rollup's `:agg :first` timestamp measure is a string on the same rule.
- **Display shape** — the wire is unchanged; where a value is only read (list cells and tooltips, View mode, read-only fields, the picker's trigger) the app renders it in the caller's Settings **Timestamp Format**, `YYYY-MM-DD h:mm AM/PM` by default or `YYYY-MM-DDThh:mm:ss`, a string transform with no zone arithmetic; inputs, filters and lookups keep `YYYY-MM-DDTHH:MM:SS`. The setting rides `GET /api/css-variables`, and each form field entry's `timestamp` boolean says which values take the format.
- **Input** — `data` on `POST /api/insert` and `POST /api/update`; `filters` wherever they are taken, as GET query strings and as POST-body tuples, every operand of an `in` / `not-in` / `has-all` list included; `value` on `GET /api/value-id` and `POST /api/validate-field`; `data` on `POST /api/actions` and `POST /api/validate-form`. Only values the model says are timestamps are converted, never a text field that merely resembles a date. A string outside the wire shape (`2026-08-29T15:53`) is left for the validators and their unchanged messages.
- **A reference field displaying a timestamp.** A `:target` field whose display column is a `:timestamp` (a target's `:created-at`, say) and a `:join-table` list are typed by the column they display, never by the `text` / `list` they are declared as, so the rule follows the value: the field's cell, its palette, the option a client sends back as its data, its field-keyed `eq` / `ne` / `in` / `not-in` filter operands, a list's `has-all` operands and a `GET /api/value-id` lookup are all read and rendered in the caller's zone, and a palette never disagrees with the cell beside it. Left unconverted, an option converted on output would answer `Unknown value for reference field` when picked.
- **Join-table lists.** A `:join-table` list is one cell holding many values, and each element is converted — on `/api/list`, `/api/item`, `/api/value` and `/api/column` — and each posted element is converted back on insert and update. The `<field>-id` UUID siblings and every key that is not a model field are never touched. A list displaying a timestamp that is not the related type's identity field has no save round trip in any zone (the write path resolves posted values through the identity field alone): an update is rejected and an insert attaches nothing, as before. A list displaying the identity field saves on insert in both shapes the backend produces, and its **update** round trip holds only where the backend has formatted the record's own elements to UTC wire strings (the display key is also a `:timestamp` field of the listed type); where it hands them back as raw numbers instead, the posted strings never match the record's values and the owner row cannot be updated once the list holds an element, whether the list is posted or omitted — a backend limitation, unchanged here. A wire string carries whole seconds, so a timestamp display value resolves only against a column whose values stand on exact seconds.
- **Sorting and ranges.** Sorting stays chronological on the stored UTC. A range filter (`gte`, `lt`, …) is typed in the caller's zone and selects by instant: `2026-01-15T08:00:00` in Los Angeles and `2026-01-15T16:00:00` in London name the same rows.
- **400s, never 500s.** The shape check stays the loose one, but a wall clock that names no real day (`2026-02-30T10:00:00`, `2026-01-15T24:00:00`) or that falls in a spring-forward gap of the caller's zone (`2026-03-08T02:30:00` in Los Angeles) answers 400 on every surface above, naming the value, the zone, and the type and field where there is one; nothing is written. For a caller on UTC the calendar times are 400s too — before this they reached PostgreSQL. In a fall-back fold, when two instants share a wall clock (`2026-11-01T01:30:00` in Los Angeles), the later one is stored (`2026-11-01T09:30:00` UTC), the instant PostgreSQL's own conversion picks; the wire cannot say which occurrence was meant.
- **UTC by decision.** Server-made timestamps — a `:default :now`, `created-at` / `updated-at`, `record-usage`'s `when`, a `:spawn` `:close` `:now` — never pass through the conversion and stay UTC, so a Pacific caller's insert stamps `posted-at` within seconds of UTC now. Machine accounts stay on UTC until their zone is set by hand. Public pages, the sitemap and feeds render UTC whatever the guest's zone.
- **Direct backend and hook calls use UTC.** `be-insert`, `be-update`, `be-list`, the `be-*` functions hooks call, and what a hook receives as action `:data` take and return UTC wire strings, never caller-local ones: the conversion belongs to the REST handlers alone. An agent stamping a journal date from outside the API should send UTC (`date -u +%Y-%m-%dT%H:%M:%S`).
- **On `POST /api/delete`** the body's `filters` is the bare UUID, as the built-in client sends it, or the filter list spelled as a JSON string; the latter is parsed and converted like a GET filter list, once, for the prefetch and the delete alike.

## CRUD mutations

### `POST /api/insert`

Create a new record. Validation runs before the SQL insert. Lifecycle hooks (`:pre-create` / `:post-create`) run around the write.

**Body:** JSON with `type`, `data`, and an optional `roles` array. `data` is an object keyed by the type's field names; `roles` is a key of the body, beside `data`. Every key of `data` must be a field of the type: any other key is rejected with 400 and nothing is inserted — `roles` inside `data` included, on every type but `users` and `resources`, where `roles` is a real field.

**Roles and row visibility.** Every row is an RBAC resource: other users can read or write it only through a role the row carries. Two roles are always attached and can never be removed: the creator's exclusive role (`<user>:exclusive`) and `admin`.

- `roles` omitted → **private by default**: the new row is visible only to its creator and admin.
- `roles` present: each named role must already belong to the caller (admin may attach any role; another user's shareable exclusive role may also be attached, for point-to-point sharing). Requests naming roles the caller does not hold are rejected.
- **Recommended:** pass the type's roles — what the built-in frontend does. It pre-fills the Add form's roles checkboxes from the `type-roles` array of the `/api/list` response and submits what is left ticked with the insert, so new rows carry the ambient visibility the model author intended for the type — but it never pre-ticks `public`, because that role makes a row readable by every user and, under `/p/` in a `:guest-allowed` model, by anyone: the checkbox lists it unticked, and the journal's Add and Reply panel, which shows no Roles box, leaves it out. An API caller draws the same line: the type's roles minus `public` for a row that starts private, and `public` named only to publish. Omitting `roles` altogether also starts the row private, to its creator and admin.

**Creating users.** `type: "users"` changes the meaning of `roles`: they become the new user's role *memberships* (not resource roles), and nothing is pre-selected server-side — the API caller is on their own. The built-in frontend pre-fills the Add form from the `type-roles` array of the `/api/list` response for `users`, which for that type is the union of `:users`' own declared roles and every user-defined type's roles; an API caller who wants the same memberships must pass them explicitly. Automatic regardless of what is passed: the new user's exclusive role (`<user>:exclusive`), `logged-in`, and `settings`. The hold-them-first rule still applies (an admin — any holder of the `admin` role — may pass any role; `admin`, `ai-user`, and `deployer` are admin-only assignments).

### `POST /api/update`

Update an existing record. Validation runs before the SQL update. Lifecycle hooks (`:pre-update` / `:post-update`) run around the write. The caller needs `update` on the target row's own resource, not on the type (base types degenerate to the type resource; a base `:user-setting` row — `:settings` — is additionally limited to the user its `:user` field names and to admin-role holders; `tokens` is gated on the type resource).

**Body:** JSON with `type`, `id`, field values, and an optional `roles` array. Roles on the row may be grown or trimmed through this field. A newly added role must be one the caller holds (an admin-role holder may add any), with three exemptions — a role declared in the type's `:type-roles`, `public`, and another user's shareable exclusive role. Roles the row already carries may be retained or removed freely, held or not. The current actor's exclusive role and `admin` are force re-added server-side and cannot be stripped. A key of `data` that is not a field of the type is rejected with 400.

### `POST /api/delete`

Delete a record. Row-level: the caller needs `delete` on the target row's own resource; a denied delete returns success with a null result and deletes nothing. For filesystem-backed types, deletes files/directories recursively. Lifecycle hooks (`:pre-delete` / `:post-delete`) run around the delete.

A foreign-key cascade takes stored files too. A file row the cascade deletes with the record — directly, or through plain rows, directory rows and other file rows at any depth — loses its file, for `:delete :auto` and a custom `:delete` function alike; so does a file row outside a deleted directory that points at one inside it, since each entry of the directory's listing is a root of its own.

- **Ordering.** The stored paths of the rows the cascade will take are collected after `:pre-delete` and before the delete; the database delete then runs exactly as before; the files are removed next; `:post-delete` runs last.
- **Scope.** A file goes only when no surviving row of any file type stored under the same tree still names its path. A file row kept by `on delete set null` keeps its file, an M2M link takes nothing with it, and a directory row a cascade takes never takes its folder.
- **Best effort.** A file that cannot be removed is logged with its row and path and left: the delete has happened, and is never failed on account of its files. A collection that fails, before anything is deleted, fails the request instead — better a delete refused than its files lost.
- **Limitations.** The live-name check and the removal are not atomic: a concurrent write naming the same path between them can still lose its file. Rows removed by raw SQL, a reset or a restore keep their files, as does a crash between the delete and the removal; nothing is swept or retried. Nothing about the cleanup is in the response, which carries the deleted record's UUID as before.

**Body:** JSON with `type` and `id`.

## Action hooks

### `POST /api/actions`

Execute an action hook on a `:button` field (update form only). The caller needs `update` on the target row's own resource, not on the type (base types degenerate to the type resource; a base `:user-setting` row — `:settings` — is additionally limited to the user its `:user` field names and to admin-role holders).

**Body:** ```json {"type": "models", "id": "<record-uuid>", "field": "deploy"} ```

Optional `data` object: the string-valued form fields the user typed on the edit form (the frontend whitelists password/textbox/textarea/select/code/date-time values). Forwarded to the hook as its `:data` keyword — a value of a `:timestamp` field first converted to UTC, read in the caller's time zone ([Timestamps and the caller's time zone](#timestamps-and-the-callers-time-zone)); hooks that need typed input (e.g. the built-in `:change-password` on `:settings`) read it, other hooks ignore it. Example:

```json
{"type": "settings", "id": "<settings-uuid>", "field": "change-password",
 "data": {"current-password": "old-pass", "new-password": "new-pass-9"}}
```

Returns a sync result (`complete` / `failed`) or an async acceptance, in the usual envelope:

```json
{"status": "success", "result": {"status": "complete"}}
```

**`keep-open`** (optional, on sync results only): a synchronous hook that changed nothing the edit form must reload adds `"keep-open": true` to its result — `{"status": "success", "result": {"status": "complete", "keep-open": true}}`, or with a `"message"` beside `"status": "failed"` on a failure. It tells the client that the edit form should stay open with its unsaved edits and show the verdict in the button's status companion (`<field>-status`), instead of closing the form (a `complete` result) or re-opening it from the saved row (a `failed` result). The key rides the wire only when the hook supplied it: every other hook answers exactly as before. It is a JSON boolean, `true` or `false`, never `[]`.

**Model Bank's Check button** is the shipped example. `POST /api/actions` with `field: "check"` and the unsaved model code in `data.model` answers with the syntax verdict — `complete`, or `failed` with the compiler's message — and changes nothing on the row but its `check-status` companion (and adds the usage-log row every action adds):

```json
{"type": "models", "id": "<record-uuid>", "field": "check",
 "data": {"model": "(:title \"Todos\" :name \"todos\" …)"}}
```

**Worked scripting example.** `docs/examples/check-model.py` (Python 3 standard library only, nothing to install) is a headless front door to the same hook for a terminal or a CI job: it signs in through `POST /api/login`, finds or creates a private per-account scratch row on `models`, posts the file's text verbatim to this endpoint, and turns the verdict into an exit status — `0` and `compiles` when the model compiles, `1` and `failed: <message>` when it does not, `2` when nothing was checked (a configuration, file, network, or HTTP error).

## File handling

### `POST /api/upload`

File upload via `multipart/form-data`. Returns a `file-token` used in the subsequent `/api/insert` call. Rejects rollup and page types (400) right after the `type` parameter is parsed, before any file or path work. The parts are named by the type's fields: the file goes under the name of its `:type :file` field and the stored path (a non-blank string) under the name of its `:path t` field, beside `type` and the optional `roles`. Repeat `roles` once per role name. Those names are what the upload checks against the parent directory and the uploader; this endpoint does not assign them (the following insert does). An omitted `roles` part names no roles — neither check runs for it, nothing is inherited from the directory, and the `/api/insert` that follows is expected to name no roles too, leaving the file private to its uploader and admin. A type with no file field or no path field, a request with no file part, and a request with no path (a blank one is none) are each a 400 naming what is missing, answered after authentication and before the file is stored.

### `GET /api/file`

Serve an uploaded file. Authentication via the `Authorization: Bearer` header or a `?token=` query parameter (browser-native `<img src>` loading). Row-level: after authenticating, the caller needs `read` on the file row's own resource — 403 when the file exists but the caller cannot read it, 404 for a missing file or resource, 401 without a token.

The response uses Hunchentoot's MIME table (`video/mp4` for `.mp4`), `Last-Modified`, `Accept-Ranges: bytes` and a 304 on a matching `If-Modified-Since` after authorization. MP4s use the same single-range handling (206 and 416) as `/p/files/` above, without its public cache policy. Both routes open the authorized MP4 under the request gate and stream it after releasing the gate. Other files use Hunchentoot's static-file handler.

**Parameters:** `type`, `path`.

## Validation

### `POST /api/validate-field`

Per-field validation against the model's validation hooks.

### `POST /api/validate-form`

Full-form validation (all fields at once).

## Schema and metadata

The three app-level endpoints in this section have no type whose roles they could consult, so they gate on the model's top-level `:api-roles` key (default `("logged-in")`). A request whose user holds none of the listed roles gets **401**. Type-gated endpoints (`/api/list`, `/api/item`, ...) are unaffected; see `docs/model-reference.md` → API roles.

### `GET /api/types`

Available types, each entry an object: `name` (string), `category` (`user` / `settings` / `system`), `user-setting` (boolean). Two optional fields ride the entry only when the model author declared them (`:page-description` / `:page-description-open`): `page-description` (markdown string, the list-page intro block) and `page-description-open` (boolean; an explicit `:page-description-open nil` serializes as `false`, never dropped). A third optional field marks page types: `page-type` (boolean, present only when `true` — a `:page t` type rendered as a full page by the client; never named `page`, which pagination owns in the query-param / wire namespaces). RBAC scoping is inherent — `/api/types` returns only types the caller may read, so a user without read on a type sees no entry, and no description. A type declaring `:visible-only-to` is returned only to callers holding one of the listed roles, or the admin role.

A page with `:hide-tab t` also carries `"hide-tab": true` here. The flag is absent for all other entries, including an explicit `:hide-tab nil`. Keep the entry for direct links and history, and skip it when drawing tabs or choosing a default type. The flag has no effect on `/api/list` or public page eligibility.

### `GET /api/info`

Schema metadata, landing page resolution (per-user via `be-landing-page`). Includes the top-level settings (`:title`, `:name`, `:version`, `:domain`, `:domain-stg`, `:repl`, `:guest-allowed`, `:usage` as the author wrote it — defaults are not filled on the wire — with `:landing-page` resolved per user). Among `/api/types` entries without `hide-tab`, `landing-page` names the configured type if available, otherwise the first non-built-in type, otherwise the first entry. It is `null` if none remain, even when the caller can open pages by link. Carries an optional `publisher` object (`name`, optional `url` and `logo`, omitted when `:publisher` is not declared) and optional `banner`, `footer`, and `heading` strings — the sanitized `:styling` slot values, each key omitted when the slot has no row or a blank value (never `null` / `[]`). An optional `stylesheet` string carries the fourth slot's CSS — the text as its author saved it, when all of it passes the restricted grammar of `lisp/stylesheet.lisp`; omitted when the slot is blank or holds CSS that does not pass. The signed-in app installs it as one `<style id="dui-site-stylesheet">`; `GET /api/public-info` never carries it, so the login screen and `/p/` are never styled by it ([docs/styling.md](styling.md)).

### `GET /api/public-info`

Public schema info (no auth required). Returns the model `title`, a `guest-allowed` JSON boolean (whether `:guest-allowed t` is set — the login screen uses it to offer / auto-run guest sign-in), a `guest-auto` JSON boolean (whether the frontend may auto-login as guest; defaults `true`), and an optional `favicon` string (the `:publisher :logo` path when `:guest-allowed t` is enabled; omitted when no logo is declared or guest login is off, never `null` / `[]`).

### `GET /api/css-variables`

CSS variable values from settings types (for theme support). The object holds one pair per `:css-value t` field of the caller's settings row — `dark-mode`, and `timestamp-format`, a data value rather than a CSS variable. Always responds with a JSON object; a user with no readable settings row (e.g. guest) gets `{}`, which the frontend treats as the default light theme (and the default Timestamp Format). A NULL `timestamp-format` renders as `[]` (the nil trap) and the frontend reads it as the default.

## Authentication

### `POST /api/login`

Authenticate with username/password. Returns JWT access token (1-hour expiry) and refresh token (7-day expiry).

### `POST /api/refresh`

Exchange a refresh token for a new access token.

## Health

### `GET /health`

Health check (no auth required).
