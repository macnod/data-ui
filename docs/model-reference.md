# Model Syntax Reference

A Data UI **model** is a nested plist that describes an entire application: types, fields, views, forms, RBAC roles, hooks, and deploy metadata. The compiler expands the model into PostgreSQL schema, parameterized SQL, backend functions, REST endpoints, and a schema-driven React UI.

Tagline: **"Your whole app, in an email."**

This document is the author-facing vocabulary. Companion docs:

- `docs/hook-registry.md`: validation, lifecycle, and action hook contracts
- `docs/model-accessors.md`: REPL/debug accessors and deploy metadata readers
- `docs/deployment.md`: how top-level keys drive `scripts/data-ui deploy`
- `AGENT.md`: architecture, MVP status, and agent workflow

Sources of truth: `lisp/model.lisp`, `lisp/backend.lisp`, `lisp/predicates.lisp`, `lisp/database.lisp`, and the example models in `models/`.

---

## File form and loading

Each file under `models/` is a **bare quoted plist**: no `defparameter`, no wrapping variable:

### File header (recommended)

Precede the model plist with a `;;` comment block that states what the model is for and where it came from. Put it above the opening quote. Include:

1. **Purpose**: what the app does (a few sentences is fine)
2. **Author**: who wrote it
3. **Created**: creation date
4. **Prompt**: if an AI produced the model, the prompt that was used

Example:

```lisp
;; Purpose: Shared to-do list with tags and point scoring.
;; Author: Donnie Cameron
;; Created: 2025-06-12
;; Prompt: (not AI-generated)
'(:title "To Do List"
  :name "todos"
  ...)
```

For an AI-authored model, keep the prompt verbatim so the model can be regenerated or audited later:

```lisp
;; Purpose: Parts inventory with locations and reorder levels.
;; Author: Claude (via Data UI hosted tier)
;; Created: 2026-03-01
;; Prompt: Build a parts inventory app. Each part has a SKU, name,
;;   location, quantity on hand, and reorder level. Users should be
;;   able to filter by location.
'(:title "Parts Inventory"
  ...)
```

Load with:

```lisp
(set-model "todos")   ; file name only, no path, no .lisp
```

Conventions (`models/README.md`):

| File | Role |
|------|------|
| `models/<name>.lisp` | Named application model |
| `models/local/<name>.lisp` | Locally deployed (VIP) model; gitignored, shadows same-named test fixture |
| `models/test/<name>.lisp` | Test fixture; do not change unless changing tests |

`(set-model "<name>")` tries `models/<name>.lisp` first, then `models/local/<name>.lisp`, then falls back to `models/test/<name>.lisp`.

Because the form starts with a quote, Lisp can `read` it. That is useful for paren-balance checks; it is not how the compiler is invoked.

### Lexical rules

Model text is read by `read-model-text` (`lisp/aux.lisp`), which enforces a **closed lexical vocabulary** — the text can never execute code when read (no reader macros) and can never exhaust the stack (depth cap). Every site that reads model text goes through it: `set-model`, Deploy and Generate (`validate-deploy-model-text`), and `compile_model` in `scripts/data-ui`. Violations are one-line validation errors naming the line number.

- **Outside strings and comments**, only these characters are allowed: ASCII letters and digits, `-`, `:`, `.`, `(`, `)`, and whitespace. Anything else — `#` (so all reader macros: `#.`, `#|...|#`, `#\a`), `|`, `\`, backquote, comma, non-ASCII letters — is rejected.
- **Strings** may contain anything; `\"` and `\\` are the escapes. A `\` outside a string is rejected.
- **Comments** are `;` to end of line only. No block comments (`#|...|#`).
- **Exactly one leading `'`**, followed by `(`. No second quote anywhere.
- **Tokens** are keywords (`:name`, `:create` — no second colon), integers (`-42`), simple floats (`digits.digits`, at most 7 digits in total, e.g. `0.0005`, `-0.25`; single precision — no exponents like `1e3`, no `1d0`/`1f0` suffixes, no bare points `.5` or `1.`), and `t` / `nil`. No other symbols, no package prefixes (`a:b`), no dotted pairs.
- **Nothing after the closing paren** — a plain `read` silently ignores trailing forms; the scanner rejects them.
- **Caps**: 262,144 characters (comments count) and nesting depth 64.

Adding new syntax or value kinds means a deliberate change to the allow-lists in `valid-model-shadow`, `valid-model-tokens`, and `valid-model-data` (all `lisp/aux.lisp`).

What a number literal may look like: see the token rule above — the "any number" in the discrete-filter row and the "`:precision` must be a number" rule both mean a **simple float or integer literal**, not arbitrary Common Lisp number syntax.

A list that stops being a well-formed plist — usually a key that lost its value — is caught by the next pass, `preliminary-model-check` (`lisp/model.lisp`), and reported the same way: one line naming the path, the element found where a key was expected, and the pair before it — `Invalid value in model definition at :todos: a string where a key is expected (3rd element); the pair before it is :table :page-description`. An odd length is reported only when every key position holds a keyword.

---

## Top-level keys

Recognized keys: `*top-level-keys*` = `(:title :publisher :name :version :domain :domain-stg :repl :guest-allowed :guest-auto :api-roles :landing-page :new-roles :usage)`.

`:types` is required alongside those settings but is handled separately by `compile-model`. Any other root key is ignored by `top-level-settings`.

| Key | Required | Value | Consumed by |
|-----|----------|-------|-------------|
| `:title` | yes | string (display title; restricted charset) | page title, deploy |
| `:publisher` | no | non-empty plist with `:name` (required, non-blank string, no control chars), optional `:url` (absolute `http://` or `https://` URL, no whitespace/controls/userinfo), optional `:logo` (site-absolute `/p/files/<type>/<path>` with lowercase image extension `png`/`jpg`/`jpeg`/`gif`/`webp`, safe segments, no query/fragment/trailing `/`, where `<type>` names a `:tree t :is-leaf t :fs-backed t` type in `:types`); explicit `nil` or `()` is a compile error | public page footer, JSON-LD `publisher` (`Organization` + absolute `ImageObject` logo), public `<link rel="icon">`, `GET /favicon.ico`, `/api/public-info` (`favicon` when `:guest-allowed t`), `/api/info` (`publisher` omitted when absent) |
| `:name` | yes | string `^[a-z][-a-z0-9]*`; `profile` and `profile-*` are reserved | deploy tag/namespace `dataui-<name>` |
| `:version` | yes | string (semver-ish) | image tag |
| `:domain` | yes | FQDN-like string | HAProxy map, TLS host |
| `:domain-stg` | no (default: `-stg` suffixed onto the first DNS label of `:domain`) | FQDN-like string | staging exposure (`profile expose`); must differ from `:domain`; requires `:domain` when written explicitly |
| `:repl` | no (default `nil`) | boolean | Swank port iff `t`; **nil in production** |
| `:guest-allowed` | no (default `nil`) | boolean | passwordless guest login via `/api/login`; see [Guest login](#guest-login) |
| `:guest-auto` | no (default `t`) | boolean | whether the frontend may auto-login as guest without showing the login page (only meaningful with `:guest-allowed t`; `nil` keeps the login page as the first screen). Served as a JSON boolean by `/api/public-info` |
| `:api-roles` | no (default `("logged-in")`) | non-empty list of role-name strings, no duplicates | app-level REST endpoints; see [API roles](#api-roles) |
| `:landing-page` | no | type keyword present in `:types`, or nil; cannot name a page with `:hide-tab t` | `/api/info` via `be-landing-page`; among the caller's visible tabs, falls back to the first non-built-in type, then the first remaining type, then `null` |
| `:new-roles` | no | plist: role-name keyword → non-empty list of permission strings | `ensure-declared-roles` at `set-model` time |
| `:usage` | no (defaults `:state :on`, `:retention-days 7`, `:retention-entries 20000`) | plist — `:state` (`:on` / `:off`), `:retention-days`, `:retention-entries`, each optional; the two numbers are positive integers | `record-usage` gate; the usage sweeper; see the [`:usage` type](#built-in-types) paragraph |
| `:types` | yes | plist of type-key → type-def | compiler |

`:name` values `profile` and `profile-*` are reserved for host-profile HAProxy backends (`scripts/data-ui profile expose`); models using them fail compilation. Similar words (e.g. `profiles`) are fine.

Minimal skeleton:

```lisp
'(:title "To Do List"
  :name "todos"
  :version "0.1"
  :domain "todo.demo.data-ui.com"
  :domain-stg "todo-stg.demo.data-ui.com"
  :repl t
  :guest-allowed t
  :landing-page :todos
  :types
  (:todos
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :type-roles ("todo-users")
      :fields
      (:name
        (:type :text :identity t
          :ui (:label "To Do" :widget :textbox)
          :validations (:required)
          :source (:view :main :column :name :agg :first)
          :column t :not-null t :unique t))
      :list-form (:fields t)
      :update-form (:fields t)
      :add-form (:fields t))))
```

---

## Type definitions

Under `:types`, each entry is `type-key` → plist.

### Author-facing type keys

| Key | Meaning | Notes |
|-----|---------|-------|
| `:table` | Type is backed by a DB table | Always `t` in real models |
| `:create` | Insert strategy | `:auto` \| `nil` \| function (base-model only). Author models use `:auto` |
| `:update` | Update strategy | `:auto` \| `nil`. Exposed to FE as boolean |
| `:delete` | Delete strategy | `:auto` \| `nil` \| function. `:auto` + path field → FS delete |
| `:display` | Include in `/api/types` | `t`/`nil`. Also requires a non-internal type, read permission and satisfaction of any `:visible-only-to` rule. For a page without a tab, keep `:display t` and use `:hide-tab t` |
| `:type-roles` | RBAC roles for the type | list of role-name strings, or `(role-name perm…)` forms. Missing roles are created. `"admin"` is always added. A model that is not a public app names a read-only role beside the standard access role on every type — see [Ship a read-only role in every non-public app](#ship-a-read-only-role-in-every-non-public-app) |
| `:visible-only-to` | Include the type in `/api/types` only for the listed roles and administrators | Non-empty list of role-name strings, each declared in the type's `:type-roles` (compile error otherwise). Leaves the type resource, its rows and `/p/` eligibility untouched. Compile error on `:internal t`, `:display nil`, or a table type omitting `:display`; a rollup and a page may carry it. See [Narrowing the tab](#narrowing-the-tab-visible-only-to) |
| `:default-sort` | Sort used when a list request sends none | `(:field :asc\|:desc)`; direction optional, defaults `:asc` (**always write the direction**: omitted means `:asc` even on measures, where the automatic policy is `:desc`). Field must exist and be `:sortable t` (compile error otherwise). Absent = current behavior (id-ASC on base types, first-sortable-measure `:desc` on rollups). An explicit request sort always wins. Applies to every `be-list` read of the type with no request sort, including `allowed-values` FK option lists targeting it |
| `:title-field` | Names a row for the `:usage` log detail | a field keyword; the field must exist and be `:column t` (compile error otherwise; forbidden on rollups — usage events never target one). The `:usage` `:detail` prefix for `view` / `insert` / `update` / `delete` / `action` becomes `"<title-field value> / <uuid>"` (plus the button key for `action`) when the row's value is non-blank; per-row fallback to the identity coalesce when blank, and models without `:title-field` keep the identity coalesce unchanged |
| `:author-field` | Declares the field supplying a record's public author | a field keyword naming a singular `:target` field (targeting any type such as `:authors` or `:users`) or a plain `:type :text` field (non-`:join-table`, non-`:list`), excluding base fields (`:id`, `:created-at`, `:updated-at`), `:roles`, `:password`/`:file`/`:button`/`:list` types, and `:hidden`/`:image`/`:image-list`/`:markdown`/`:html`/`:file`/`:button`/`:password-new`/`:password-read` widgets; must appear in `:view-form`; forbidden on rollups, pages, `:internal`, `:is-joiner`, `:tree`, and `:user-setting` types. Populates the public meta line (linked to `/p/<target>/<uuid>` when targeting a non-`:users` public type whose referenced row is guest-readable), JSON-LD `author` (`Person`, with `url` when public), `<meta property="article:author">`, and RSS `<dc:creator>`, and is omitted from the bottom `<dl>`. Authoritative when declared (no fallback when NULL/blank); when omitted, falls back to the first singular `:target :users` field in `:view-form` order |
| `:keywords-field` | Declares the field supplying a record's public keywords | a field keyword naming a list field (`:join-table` or `:type :list`) or a `:type :text` field (comma-separated or single value), excluding base fields, `:roles`, `:password`/`:file`/`:button` types, and `:hidden`/`:image`/`:image-list`/`:markdown`/`:html`/`:file`/`:button`/`:password-new`/`:password-read` widgets; must appear in `:view-form`; forbidden on rollups, pages, `:internal`, `:is-joiner`, `:tree`, and `:user-setting` types. Feeds JSON-LD `keywords` (array of strings), `<meta property="article:tag">`, and RSS `<category>` (never `<meta name="keywords">`); stays visible in the page's `<dl>`. When omitted, no keywords are emitted — never guesses from a field named `:tags` |
| `:featured-link-field` | Names the URL field for a prominent link beside a public record's title | A stored `:text` column on an ordinary type, included in `:view-form`, with a non-blank label and its own column as a `:first` source. A `:link` uses its `:open-label` for the button; a `:textbox` uses its `:label`. The caption is link text, not field chrome, so `:hide-label` never affects it. See [Public pages](#public-pages). |
| `:views` | Named join views | plist; see [Views](#views). Default if omitted (non-joiner): `(:main (:tables (<type-key>)))` |
| `:fields` | Field definitions | plist; see [Fields](#fields) |
| `:list-form` / `:add-form` / `:update-form` / `:view-form` | FE form specs | `(:fields t)` or `(:fields (:a :b))`; absent/nil → no form. Absent `:view-form` means no row click opens a record (no fallback); forbidden on rollups |
| `:tree` | Tree-structured type | requires `:parent-type` |
| `:is-leaf` | Leaf vs directory | requires `:tree t` |
| `:parent-type` | Parent type-key | existing non-base type; requires `:tree t` |
| `:fs-backed` | Filesystem-backed paths | requires `:tree t` |
| `:user-setting` | Per-user settings type | auto-sets `:suppress-roles t`; category `:settings` if `:category` omitted. One row per user; lifecycle creates/deletes that row with the user. On a base `:user-setting` type the rows have no resources row, so their existing-row gate is ownership: only the user a row's `:user` field names and admin-role holders may read, update or act on it, whatever role the type carries |
| `:suppress-roles` | Hide injected `:roles` field | auto when `:user-setting t`; can set alone |
| `:category` | Type-selector group (author key) | `:user` \| `:settings` \| `:system`. Put a type under the Settings tab with `:category :settings`. Derived if omitted |
| `:base` | RBAC/base type (no `resources` row) | normally only in `*base-model*` |
| `:built-in` | Built-in table name (no `rt_` prefix) | base-model / secrets |
| `:internal` | Hidden from public BE API | default = `:is-joiner`; joiners are internal |
| `:is-joiner` | M2M join table | fields are `:reference` pairs; no public CRUD SQL |
| `:rollup` | Read-only analytical type (no table) | see [Rollup types](#rollup-types-read-only-analytical); with `:grain` and type-level `:filter` |
| `:page` | Read-only projection of one content row, rendered as a full page | `t` is the sole declaration; see [Page types](#page-types-editable-content-pages); with `:of` and type-level `:filter` |
| `:hide-tab` | Omit a page from Home tabs and automatic selection | `t` or `nil` (default); page types only, even when `nil`. [Pages without a tab](#pages-without-a-tab) |
| `:of` | The content type a page projects | page-only key (`:page t`); names an ordinary author table type. Compile error anywhere else |
| `:page-description` | Markdown intro block on the type's list page | non-blank string; collapsed by default, rendered above the Add row via the shared markdown renderer. List mode only — add / edit / view forms never render it. The type must be visible (compile error on `:user-setting` types — the settings view auto-opens the single-record form so the block could never render — and on non-visible types: `:display nil`, a base type omitting `:display`, or `:internal t`, none of which reach the wire). A `:category :settings` list type *without* `:user-setting` (the secrets shape) carries the key fine; a `:page t` type may not declare it (the page's content *is* the description) |
| `:page-description-open` | Expanded default for the block | `t` or `nil`; **requires** `:page-description` (compile error alone). An explicit `nil` is legal and serializes as `false` end to end — never dropped, never `[]` |
| Lifecycle slots | Custom logic | `:pre-create` `:post-create` `:pre-update` `:post-update` `:pre-delete` `:post-delete`; see [Hooks](#hooks) |

### CRUD strategy values

For author models, use `:auto` or `nil`:

- `:auto`: generated SQL path (`insert-normal` / update / `remove-resource`, with FS branches when applicable)
- `nil`: operation disabled
- raw functions: internal base-model escape hatch only; prefer lifecycle hooks

### Type roles

```lisp
:type-roles ("todo-users")
;; or with explicit permissions:
:type-roles (("models-user" :create :read :update :delete))
```

String form gets full CRUD permissions when the role is created. Every type that participates in RBAC also receives `"admin"`.

A `:type-roles` entry gates *creating* a row of the type (`be-insert`) and *seeing the type* (the type selector); operations on an existing row — reads included — are decided by the roles on that row, not by the type resource (`be-rec` / `be-id` / `be-update` / `be-action` / `be-delete` are row-level, and the REST endpoints behind them authorize the same way). A list of an ordinary type needs only an authenticated caller and returns exactly that caller's readable rows; rollups and built-in types keep a type-level list gate (`be-list`). The backend does not copy `:type-roles` onto a new row: it attaches only the roles explicitly supplied by the caller, plus `"admin"` and the creator's exclusive role. The built-in Add form preselects the type's roles as a convenience — all but `public`, which it never preselects — and the user may change them before submission; an API caller must name any desired row roles explicitly. Consequently, type-level create does not imply update on rows created by others, and a role with `:create` and `:read` but not `:update` can still edit an existing row when that role is attached to the row's resource. For the operation→resource decision table, the three paths that put a role onto a row, and recipes for common authoring goals, see [`docs/roles.md`](roles.md).

#### Ship a read-only role in every non-public app

Sooner or later a third party needs read-only access to an app — someone who should see the work without changing it — and a model whose only roles carry write permissions cannot give it. So a model that does not result in a public app (one where the guest logs in and reads, [`:guest-allowed t`](#guest-login)) ships two roles and names both in every type's `:type-roles`: a **standard access role**, with write and create permissions, and a **read-only role**, with `read` alone. Permissions belong to the role, never to the type or the row: a role with `read` alone cannot create, update or delete a row wherever it is attached, so no number of rows carrying it gives its holder a write. `public` is not that role. Every user holds it and the guest holds it with them, so it cannot be given to the people chosen, and in an app that is not public it belongs in no `:type-roles` and on no row.

Naming both roles in `:type-roles` is what makes a single grant enough. Every new row is born carrying them: the Add form pre-ticks the type's roles, all but `public`, and a child region's Add and Reply panel sends the same set. So when someone is to be given read-only access to the whole app, the one step is granting them the read-only role — no row needs revisiting. The Business app is the worked example, with `business-team` beside `business-support` ([its model in Model Bank](https://modelbank.demo.data-ui.com/#/app?type=models&id=a062a063-b008-4005-b039-3e9cd2bcddf6)).

Declare the read-only role under [`:new-roles`](#declared-roles-new-roles) with `("read")` as its whole permission list, name it in `:type-roles` as a plain string, and add it to [`:api-roles`](#api-roles) wherever the model declares that key — a user who holds none of its roles is refused `/api/types` and gets an empty type selector, whatever the rows carry:

```lisp
:api-roles ("admin" "todo-users" "todo-readers")
:new-roles (:todo-readers ("read"))       ; read-only: no create, update or delete

:types
(:todos (:table t ...
          :type-roles ("todo-users" "todo-readers")))
```

A declared role that does not exist yet is created with exactly the permissions it declares, and `ensure-model-roles` then leaves it alone, so naming it in `:type-roles` does not raise it to the full CRUD the string form gives a new role.

The pre-tick covers the forms only. An API insert pre-selects nothing, so a caller of `POST /api/insert` who wants readers to see the row names both roles, as it names any row role. And `be-insert` requires a caller that is not an admin-role holder to hold every role it names (another user's shareable exclusive role excepted), so a writer holds both roles: grant a writer the read-only role beside the standard access role, or the form's own pre-ticked submission is refused — and a child region's panel, which has no Roles box, cannot untick the role to recover. A row created without the role is invisible to its holders, the empty-list trap of [`docs/roles.md`](roles.md); and when the role is added to an app that already has rows, each older row needs it attached once.

Full access to particular rows, for someone who holds only the read-only role, is a grant on the rows rather than a change to the model: attach that person's exclusive role (`<login>:exclusive`, which carries full CRUD) to those rows. The Edit form's Roles palette offers every user's shareable exclusive role for this purpose ([`docs/roles.md`](roles.md)). The grant gives update and delete on those rows alone; create stays with the type's declaration.

#### Narrowing the tab (`:visible-only-to`)

The type selector follows `:type-roles` because a tab needs read on the type resource — but editing the declaration to hide a tab changes four other things with it. `:visible-only-to` hides the tab alone. A type that declares it is offered as a tab only to a user who holds read on the type resource *and* one of the listed roles; everyone else is not offered the tab and keeps every access they have. Model Bank is the first user, keeping its Images, Tags, Notes and Directories tabs from guest:

```lisp
:notes
(:table t ...
  :type-roles ("models-user" "public")
  :visible-only-to ("models-user"))
```

The key creates no role and never touches the type resource, so the four things that read `:type-roles` keep reading it unchanged:

- **Who may create a row.** Create is `:type-roles` alone (`be-insert` asks the type resource for `"create"`). Taking a role out of the declaration to hide a tab also takes create from that role's holders — the key leaves the declaration, and with it create, as it is.
- **The roles a new row is born with.** The Add form pre-ticks the Roles checkboxes from the type's `:type-roles`, and a child region's Add and Reply panel sends the child's declared roles with no Roles box to change them. Take `public` out of a declaration and every row added afterwards is born private — a note added under a model could not be made public from the panel. With the key the declaration stands, so the pre-tick stands.
- **The root folder.** `/` is born with the directory type's `:type-roles`, and a new folder can take only roles its parent has. Take `public` out of a directory type's declaration and, on a fresh database, nothing under its Images can be made guest-readable until a folder is edited by hand. With the key it can.
- **`/p/` eligibility.** A type publishes under `/p/` only when guest holds type-level read (`public-type-p` reads the type's roles alone). Take `public` from the Notes or Tags declaration and their public documents go, and the notes region under each model's public page with them. With the key every record page, index, feed, the sitemap and the notes region stay.

Editing the declaration is also no longer a change only a fresh database sees: `add-type-roles` reconciles each type resource to the declaration at every start ([Overriding defaults on built-in types](#overriding-defaults-on-built-in-types)), so a role removed there is detached everywhere. When the want is a hidden tab, the key is the tool.

The rules of the key:

- **The key is tab-only, not access control.** A user without the tab still reads a public row of the type through `/api/list`, `/api/item` and `/api/file`, and a model that wants a type closed to guest changes the row's roles or the declaration, not this key.
- **Holders of the admin role always pass this gate.** `add-type-roles` attaches `admin` to every type resource. That covers a second admin, which holds none of the roles created after its grant. A page's separate `:hide-tab t` still hides its tab for administrators.
- **Every listed role must be in the type's `:type-roles`, and the list is never empty.** Roles are created after validation, so a role name cannot be existence-checked at compile time; membership in the type's own declaration is the one compile-time catch for a misspelled role, which would otherwise hide the tab from everyone but admin. A `(role-name perm…)` entry counts by its role name.
- **A role added to the type later must be added here too.** Otherwise its holders get the type without the tab: the empty-list trap of [`docs/roles.md`](roles.md), seen from the selector. The compiler cannot see the omission, because the role is legal in `:type-roles`.
- **A child region withdraws its two hops for a user without the child's tab.** The footer "All N <child> »" link and each expanded row's "Open »" permalink both land on the child type's own surface, so both render only when the child type is in the viewer's `/api/types`; the region keeps its rows, and Add and Reply when the envelope allows.
- **The landing page falls back.** A configured landing page of a kind the user is not offered resolves to the first type the user can reach (`be-landing-page`), like any other invisible type.

Compile errors, each from `valid-visible-only-to`: a value that is not a non-empty list of role-name strings (`()`, `nil`, a bare string, a keyword or an integer entry) — "must be a non-empty list of role-name strings"; an empty string — "role names … must be non-empty strings"; a repeated name — "has repeated role names"; a role the type does not declare in `:type-roles` — "Role … is not in that type's `:type-roles`; declare it there or drop it here"; `:internal t` — "on internal type … never reaches a tab"; and `:display nil`, or no `:display` on a table type — "without `:display` t never reaches a tab". A rollup that omits `:display` (it defaults to `t`) and a `:page t` type may carry it. A redeclaration of a built-in type may not: `valid-base-type-overrides` rejects every key but `:type-roles`, naming the key.

#### Default type-roles for built-in types

| Type | Default `:type-roles` | Rationale |
|------|----------------------|-----------|
| `:users` | `("logged-in" "user-creator")` | All authenticated users can read; creators get full CRUD |
| `:permissions` | `("logged-in" "permission-creator")` | Same pattern |
| `:roles` | `("logged-in" "role-creator")` | Same pattern |
| `:settings` | `("settings")` | Gated behind the `settings` role |
| `:secrets` | `("settings")` | Same as settings |
| `:saved-views` | `("settings")` | Same as settings — a signed-in user, never a guest |
| `:resources` | *(none; internal, no CRUD)* | |
| `:role-permissions` / `:resource-roles` / `:role-users` | *(none; internal joiners)* | |
| `:tokens` | `("admin")` via the no-declaration default | `:display nil` (hidden from the selector) but **not** internal, so it still gets a `type-tokens` resource — and is overridable |

Types with no explicit `:type-roles` default to `("admin")`. The `"admin"` role is always appended by `add-type-roles` regardless of what the model declares.

#### Overriding defaults on built-in types

A model may redeclare a non-internal built-in type with **only** `:type-roles`; the author's list **replaces** the default above (it is not unioned). The redeclaration is a partial overlay — fields, views, and RBAC CRUD functions come from the base model, so you never restate them:

```lisp
:types
(:items (...)                             ; ordinary author types
 :users (:type-roles ("admin"))           ; hide Users from non-admins
 :roles (:type-roles ("admin"))
 :permissions (:type-roles ("admin")))
```

Rules (all compile errors via `report-e`):

- `:type-roles` is the only legal key on a redeclaration ("you may retarget who sees a built-in type; you may not reshape it"). `:display` included — visibility is `:type-roles`, and hiding the tab would not close the API.
- Internal base types (`:resources`, the three joiners) cannot be overridden. `:tokens`, `:settings`, and `:secrets` can.
- The value must be a non-empty list (same shapes as any `:type-roles`); `nil`, `()`, a bare string, or a redeclaration without `:type-roles` is rejected.
- `"admin"` is still always granted by `add-type-roles`, and never detached by it.

Tightening roles on an **existing** database takes effect at the next start: `add-type-roles` detaches from the type resource a role the type no longer declares in `:type-roles` — never `admin` — and logs one warning per role; rows and memberships are untouched, and redeploying the earlier model brings the grant back. Read the log after a deploy: a role dropped or misspelled by mistake is a lockout at that start, and that warning line is what shows it ([`docs/migration.md`](migration.md) → What the reload adds, and what it reports).

When the acting user cannot read a palette's target type (e.g. `:users` restricted while listing a type with a `:target :users` field), `allowed-values` returns an **empty palette for that field** (key present, value `null`) and logs a `palette suppressed` p-log entry instead of failing the parent list / `/api/item`. A direct `be-list` on the restricted target still signals.

### Declared roles (`:new-roles`)

```lisp
:new-roles (:ai-user ("read")
            :bank-admin ("create" "read" "update" "delete"))
```

Optional top-level key declaring additional roles the model needs. Keys are role-name keywords (downcased to the rbac string, `:ai-user` → `"ai-user"`); values are non-empty lists of permission **strings** from the closed set `"create" "read" "update" "delete"` — keywords (`(:read)`) are a compile error.

At `set-model` time the compiler creates each declared role that does not yet exist, granting exactly the declared permissions. Roles that already exist are **never modified** — a role an admin has since edited keeps its edits, and redeploying or re-running `set-model` is idempotent. New roles are auto-assigned to admin (rbac `add-role` behavior), so they are immediately usable and appear in the Roles UI / assignment palettes.

A declared role does not have to appear in any `:type-roles` — badge roles (e.g. `:ai-user` for the model-generator button, which gates on membership, not permissions) are declared exactly so they exist with known permissions. When a declared role is *also* named in a `:type-roles` string list, the declared permission list wins over the full-CRUD default that `:type-roles` would otherwise grant.

Reserved role names (`"admin"`, `"settings"`, `"logged-in"`, `"public"`, `"guest"`, `"user-creator"`, `"role-creator"`, `"permission-creator"`, anything ending `:exclusive` or prefixed `admin:` / `guest:`) are compile errors: they already exist or carry rbac semantics of their own.

### Guest login (`:guest-allowed`)

```lisp
:guest-allowed t
```

Optional boolean, default `nil`. When `t`, `POST /api/login` accepts the seeded `guest` user with **any password** (including blank): the login handler short-circuits password verification and issues normal access and refresh tokens for the guest user id.

- The model is the switch: `t` opens the door even if an admin later changes the guest password, and removing the key (or setting `nil`) closes it again — guest login then requires the actual password.
- Guest stays read-only: it carries only the seeded `public` and `guest:exclusive` roles, and roles are resolved from the database per request, not baked into the token.
- Login is not access. Guest still sees only types whose resources carry a guest-readable role — resources created by `add-type-roles` are admin-plus-declared-roles only, so without `:type-roles` (or admin role-editing, which lasts until the next start) that names a guest role, guest sees an empty type selector. That selector is tab visibility, not access: a row whose resource carries `public` is directly readable by guest through the item / id / value / column / list endpoints even when the type itself is admin-only. Combine with [`:api-roles`](#api-roles) (so guest can even reach `/api/types`) and `"public"` in a type's `:type-roles` (so guest can read that type) for a browse-only guest demo. Row visibility is still per-record: the Add form preselects the type's roles but never `public`, so a row added by hand stays private until the user ticks `public`, before submission or on the row's Edit form; the user may change that selection before submission, the backend does not copy `:type-roles` automatically, API callers must name row roles explicitly, and pre-existing rows need their resources edited. A `:visible-only-to` type is absent from guest's `/api/types` even when `public` is declared, while its public rows stay readable ([Narrowing the tab](#narrowing-the-tab-visible-only-to)).
- The flag flows to the frontend through `/api/public-info` (no auth) as `guest-allowed` (JSON boolean), so the login screen can offer — and the app auto-run — a guest sign-in without further backend support.

### API roles (`:api-roles`)

```lisp
:api-roles ("logged-in" "public")
```

Optional list of role-name strings, default `("logged-in")` (via `model-api-roles`; the default lives in the accessor, the model plist stays verbatim). Names the roles required by the **app-level** REST endpoints that have no type to consult: `/api/types`, `/api/info`, and `/api/css-variables`. A request whose user holds none of the roles gets **401**.

- Shape validation only: non-empty list of non-empty, unique strings. Role *existence* is not checked at `set-model` time (`:new-roles` / `:type-roles` roles are created after top-level validation runs, so an existence check would reject first loads). `"logged-in"` and `"public"` always exist after database initialization.
- Data endpoints are outside this gate. Create and pre-row validation consult the type's own roles (`get-type-roles` — `/api/insert`, `/api/upload`, `/api/validate-field`, `/api/validate-form`); existing-row reads and writes authorize on the row's own resource, and ordinary lists return the caller's readable rows (see `docs/roles.md` → REST entry points).
- `/api/login`, `/api/refresh`, and `/api/public-info` stay unauthenticated / token-only.
- Adding `"public"` here does not open any type or row: it only lets the seeded guest user past the app-level gates. Pair it with `"public"` in `:type-roles` (see [Guest login](#guest-login)).

### Category

`:category` is an author-facing key, not reserved. Valid values: `:user`, `:settings`, `:system`.

- `:settings`: type appears under the frontend Settings tab (e.g. `:secrets`)
- `:system`: Admin / system group. An author type here may host an embedded child region (`:children`); a `:settings` type may not.
- `:user`: main app type selector

If `:category` is omitted, it is derived:

| Condition | Category |
|-----------|----------|
| `:user-setting t` | `:settings` |
| `:built-in t` | `:system` |
| else | `:user` |

`:user-setting t` is a stronger flag (one row per user + lifecycle hooks + `:suppress-roles`). Multi-record types that only need the Settings tab should set `:category :settings` without `:user-setting`.

`/api/types` returns `:category` so the frontend can group the type selector.

---

## Rollup types (read-only analytical)

A `:rollup t` type is a read-only analytical view: **no physical table, no DDL/DML, no CRUD**. Rows are one per grain record, with measures aggregated in SQL (`GROUP BY` + `SUM`/`COUNT`/`AVG`), not collapsed in Lisp.

```lisp
:user-leaderboard
(:rollup t
  :grain :users                          ; one row per user
  :type-roles ("leaderboard-viewers")    ; the only type-level gate
  :filter ((:chores :completed :eq t))   ; only completed chores count
  :views (:main (:tables (:users :chores)))
  :list-form (:fields t)
  :fields
  ((:name (:source (:view :main :table :users :column :name :agg :first)
             :ui (:label "User")))
   (:total-points (:type :integer
                   :source (:view :main :table :chores :column :points :agg :sum)
                   :ui (:label "Points")))
   (:chores-done (:type :integer
                  :source (:view :main :table :chores :column :id :agg :count)
                  :ui (:label "Completed")))))
```

Note the `:fields` form on a rollup is a **list of `(field-key def)` pairs** (not the plist used by table types).

### Type keys

| Key | Meaning | Notes |
|-----|---------|-------|
| `:rollup` | Declares the type a rollup | `t` is the sole declaration; `:type :rollup` / `:table nil` are compile errors |
| `:grain` | The grain type-key | must be a type with a physical table; must appear in `:views :main :tables` and be **first** (it is the `FROM` anchor) |
| `:filter` | Model-declared row predicates | list of 4-tuples; see below. Rollup-only; absent is legal, `nil`/`()` are not |
| `:list-form` | Required | `(:fields t)` or a non-empty field list; missing / nil / `(:fields nil)` is a compile error |

Compiler-injected (not author-set): `:phase-a-shape :measure` (every type compiles with `:phase-a-shape` `:base`, `:measure`, or `:page`), `:suppress-roles t`, `:display t` (default; explicit `nil` honored), category `:user` (via the normal derivation), and a single injected `:id` field: a grain pass-through (`users.id`, `:agg :first`), not a column. No `:created-at` / `:updated-at` are injected, and the compiled type has **no `:table-name`**: a rollup has no physical table.

### Single fact table

A rollup has exactly one fact table F. Every real measure (`:sum` / `:count` / `:avg` / `:list` / `:distinct`) reads from F; `:tables` is exactly the path grain → … → F. Compile errors (all `report-e`):

- grain-only rollup (no non-`:first` measure)
- a real measure reading from the grain
- `:agg :first` on a non-grain table (`:first` is grain-only)
- measures on two different fact tables (mixed-depth)
- a table in `:tables` but not on the path grain → F (extra arm / star)
- F not last in `:tables` (a hop past F)
- no xref path from grain to F (name intermediate hops explicitly)

### Field `:type` vs `:agg`

The default-to-`:text` rule stands (no inference). Validate against the grain / source column:

| `:agg` | Required `:type` |
|--------|-------------------|
| `:first` | equals the grain field's `:type` (text pass-throughs may omit) |
| `:count` | `:integer` only |
| `:avg` | `:real` only |
| `:sum` | same numeric type as the source column (source must be numeric) |
| `:list` / `:distinct` | same type as the source column |

### Model-declared `:filter`

Always a list of 4-tuples, `(table column op value)`, even for one clause. No singular form, no 3-ary, no sugar. The operator set is separate from the request-time one (`:like` / `:in` never appear here):

| Family | Operators | Rules |
|--------|-----------|-------|
| Discrete (boolean / text / integer / real / uuid) | `:eq`, `:ne` | value is a real literal matching the column type (any number for real columns — a [lexical-rules](#lexical-rules) simple float or integer); booleans are Lisp `t`/`nil`; password columns count as text |
| Rolling date (timestamp) | `:last-days` | integer `1..1825`; `ratings.created_at >= NOW() - INTERVAL 'n days'` |
| Calendar date (timestamp) | `:calendar` | value `:month` only (the value slot is the extension point) |

`:eq` / `:ne` on a date/timestamp column is a compile error. The referenced table must be in `:views :main :tables` and the column must exist on it. Grain-table clauses are not orphans (they become `WHERE`); non-grain clauses on the path grain → F bind into every real measure (`FILTER`), never a global `WHERE`; that would drop zero-fact grain rows.

### Incompatible keys

`:table`, type-level `:type`, `:tree` / `:fs-backed` / `:is-leaf` / `:parent-type`, lifecycle slots, `:write-to`, `:title-field`, `:author-field`, `:keywords-field`, `:featured-link-field`, `:create` / `:update` / `:delete`, `:add-form` / `:update-form` / `:view-form` (even nil), extra views beyond `:main`, author `:id`, `:column t`, `:button` fields, `:suppress-roles nil`, type-level `:user-setting` / `:is-joiner` / `:built-in`, and on fields: `:action`, `:validations`, `:compose-string`, `:compose`, `:autofill`, `:source-all`, `:write-to`, `:join-table`, `:target`, `:identity t`. `:grain` or `:filter` on a non-rollup type is also a compile error.

### Runtime behavior

Rollups are fully readable. `be-list` / `GET /api/list` on a rollup runs **measure Phase A**: one `GROUP BY` grain query with aggregates, no per-record RBAC resources, no Phase B hydration. The same paging / sort / `filters` request surface and the same `:total` / `:sort` response shape apply (see [List queries](#list-queries-paging-sort-search)).

- **SQL shape.** Grain-table `:filter` clauses become `WHERE`; every non-grain clause binds into each real measure as `FILTER (WHERE …)` — never a global `WHERE` on a joined table, which would drop zero-fact grain rows.
- **Zero-fact grain rows are retained.** `:sum` → 0, `:count` → 0, `:avg` → SQL NULL (JSON `null`; frontend renders "N/A"), `:list` / `:distinct` → empty.
- **`:total`** is the live grain-row count (users in a users-grain board), never the fact count.
- **Sort** runs on the measure's SELECT alias with `NULLS LAST` on `:avg` (zero-fact rows trail); every measure ORDER BY appends the grain primary key ASC as a stable-paging tiebreaker. The **default sort** (request sent none, no `:default-sort` declared) is the first sortable non-pass-through measure, descending; it is what the `:sort` echo reports. A declared `:default-sort` overrides this policy.
- **Request-time `filters` on a rollup** accept grain-column pass-throughs only: a field whose table is the listed rollup type with `:agg :first`, or the injected `:id`. Filters on fact tables, intermediate tables, or measure fields (`HAVING`) → 400. A bare UUID is rewritten to a grain-id filter — a one-row fetch is `be-list` with a grain-id `filters` value.
- **`search` is rejected** on rollups (no `:searchable` fields exist on a rollup).
- **View-level `:scope :user`** on `:main` is honored at runtime on the grain table (grain `:users` → `users.id = <you>`; otherwise the grain's `:user` column).
- **Endpoint restrictions.** Only list-family reads work on a rollup: `GET /api/list` and `GET /api/column` are allowed; `/api/item`, `/api/id`, `/api/value`, `/api/value-id`, `/api/validate-*`, `/api/actions`, and `/api/upload` reject it (400), and `be-insert` / `be-update` / `be-delete` on a rollup signal a validation error. The response carries `:create` / `:update` / `:delete` all `false`, so the frontend renders a read-only board (no Add / Edit / Delete controls).
- **Timezone stance.** `:last-days` / `:calendar` windows remain UTC windows: they compare against the database's clock, which `init-database` now pins to UTC by decision (`ALTER DATABASE … SET TIME ZONE 'UTC'`, verified at startup) instead of leaving it to the server's default. A window in the caller's time zone is a known limitation and is post-MVP; the REST API's caller-zone reading of `:timestamp` values ([Timestamps and the caller's time zone](#timestamps-and-the-callers-time-zone)) does not reach these filters.

---

## Page types (editable content pages)

Prose an app user is meant to edit — About page, house style guide, landing blurb — is a **row**, not model text. An ordinary content type holds the rows (markdown body, an `:identity t` slug, edited in-app through the normal forms under RBAC); a sibling `:page t` type is a **read-only projection of one of those rows**, rendered as a full page in the type selector: no list chrome, no Add / Edit / Delete controls, always expanded, and an empty state ("This page has not been written yet.") when the selected row does not exist. Tabs stay model-declared — a content row with no page type is just a row, and a second page is another `:page t` type with another identity literal, not a generated tab. Static `:page-description` is the author-prose counterpart; a page type may not declare one (compile error — the page's content *is* the description). v1 is a read-only projection: editing happens on the content type's update form; in-page editing waits on the per-field editability machinery.

```lisp
:pages
(:table t
  :create :auto :update :auto :delete :auto :display t
  :type-roles ("editor")
  :fields (:slug (:type :text :identity t :not-null t :column t :ui (:label "Slug"))
           :title (:type :text :not-null t :column t :ui (:label "Title"))
           :body (:type :text :column t :ui (:widget :textarea :label "Body"))
           :published (:type :boolean :column t :ui (:label "Published")))
  :list-form (:fields t)
  :add-form (:fields t)
  :update-form (:fields t)
  :view-form (:fields (:title :body)))
:about
(:page t
  :of :pages
  :filter ((:pages :slug :eq "about")
           (:pages :published :eq t))
  :type-roles ("public")
  :view-form (:fields (:title :body))
  :fields (:title (:ui (:label "Title"))
           :body (:ui (:widget :markdown :hide-label :everywhere))
           :slug (:ui (:label "Slug"))))
```

(The worked model omits the `:source` / `:column t` house idiom every fixture declares on content fields — see any `models/test/` fixture for the full spelling. The body's `:hide-label :everywhere` is the spelling new models use; `t` is its deprecated alias and still compiles.)

### Declaration and keys

`:page t` is the sole declaration (the `:rollup t` precedent): `:type :page`, `:table nil`, and an explicit `:page nil` are compile errors, and `:page t` with `:rollup t` is a compile error. `:of` names the content type and is page-only vocabulary (a compile error anywhere else, including on rollups). `:of` must name an ordinary author table type: present in the model, not the page itself, not a rollup, not another page, not `:base` / `:built-in` / `:internal` / `:is-joiner` / `:tree` / `:fs-backed`. A page of `:users` or of a directory is out of v1.

Rejected on a page, even as `nil` where noted: `:table`, type-level `:type`, `:grain`, `:views`, `:tree` / `:fs-backed` / `:is-leaf` / `:parent-type`, `:user-setting` / `:is-joiner` / `:built-in` / `:base` / `:internal`, lifecycle slots, `:write-to`, `:title-field`, `:author-field`, `:keywords-field`, `:featured-link-field`, `:default-sort`, `:page-description` / `:page-description-open`, `:list-form` / `:add-form` / `:update-form` (key membership — absent `:list-form` is already structurally list-less, so no suppression mechanism is needed, and the page does not use `:hide-list` because it has no list to hide), a type-level `:children`, a type-level `:via`, and the compiler-owned keys (`:table-name`, the DDL/DML artifacts, and the computed `:page-table` / `:page-columns` / `:page-where` / `:page-params`). `:create` / `:update` / `:delete` must be absent or nil; author `:suppress-roles nil` and `:display nil` are errors. Pages always have `:category :user`, including pages with hidden tabs.

### Pages without a tab

Use `:hide-tab t` for a page readers reach through a link. For example, set `:category :system` on the `:pages` table above so an editor can maintain a Privacy page in Admin → Pages, and add this projection:

```lisp
:privacy
(:page t :hide-tab t
 :of :pages
 :type-roles ("public")
 :filter ((:pages :slug :eq "privacy") (:pages :published :eq t))
 :view-form (:fields (:title :body))
 :fields (:title (:ui (:widget :heading))
          :body (:ui (:widget :markdown :hide-label :everywhere))))
```

In a guest-enabled app with guest read on this page, a matching row gives `/p/privacy/` a document, a public footer link, a root index entry when that index is served, and a sitemap entry. Without a matching row the document returns 404 and those links disappear. In either state, a viewer who receives `privacy` in `/api/types` can open `/#/app?type=privacy`, including through Open in app. The app shows the usual empty page when the filter matches nothing.

The tab stays hidden for everyone, including administrators. Automatic landing choices skip it. If the viewer has only hidden pages, opening the app without a target leaves the selection empty. The designated `:landing-page` must never declare `:hide-tab t`. Omit the key or use `nil` for the usual behavior. `:visible-only-to` still controls inclusion in `/api/types`; neither option changes read permission or publication.

### Row selection (`:filter`)

Row selection reuses the model-level `:filter` 4-tuple `((table column op value))` with the rollup operator set (`:eq` `:ne` `:last-days` `:calendar`); every clause's table must be the `:of` type. Two rules beyond the shared validator:

- **Stored scalar columns only.** Declared field type is not storage: a `:target` field declares `:type :text` while storing a UUID, a `:column nil` virtual field has no column, and a `:join-table` field's storage lives on another table. Every clause column (and every projected field) must be a stored scalar column of `:of` — an author field with `:column t`, no `:target` / `:join-table`, and type in `(:text :integer :real :boolean :timestamp :uuid)` — or an injected default field (`:id` / `:created-at` / `:updated-at`, all stored scalars; a `:last-days` ride-along on `:created-at` is legal whether or not the page projects it).
- **The at-most-one-row rule is an identity-set rule.** The content-type fields pinned by `(of field :eq literal)` must be exactly the whole `:identity t` set of `:of`: identity columns form one composite unique index, so one pinned column of two guarantees nothing, and a composite identity containing a `:target` identity field cannot be pinned by a scalar literal at all (compile error naming the field). Clauses that are not identity `:eq` pins — `:eq` on a non-identity column, `:ne`, `:last-days`, `:calendar` — are ride-alongs: legal on storage-legal columns, never counting toward the pin. A filter whose every `:eq` is a ride-along dies as an unpinned identity set.

`:eq` / `:ne` on a timestamp column is a compile error (the shared validator's rule); use `:last-days` / `:calendar`.

### Fields, forms, and widgets

`:fields` on a page is a non-empty **plist of presentation overlays** (not the rollup pair-list form): `:title (:ui (:label "Title"))`. Each key names a column on the content type, same name — no renaming in v1. The only author key on a page field is `:ui`; an omitted `:ui` does **not** inherit the content field's widget (the page author owns presentation) — `finalize-ui` defaults it to `:textbox` plus a humanized label. Projectable columns are the same stored scalar set as filter columns; not `:password`, `:file`, `:button`, `:list`, `:target`, `:join-table`, or a virtual field. Author `:id` and `:id` named in `:view-form` are compile errors: the compiler injects `:id` itself, as a non-displayed pass-through of the content row's id.

Widgets are a **positive allowlist** — the finalized widget must be one of `:textbox`, `:textarea`, `:code`, `:markdown`, `:html`, `:link`, `:stars`, `:checkbox`, `:select`, `:heading` — with content-column type rules: `:markdown` / `:html` / `:textarea` / `:code` / `:link` / `:heading` need `:type :text`, `:checkbox` needs `:boolean`, `:stars` needs `:integer` / `:real`, and `:select` requires a non-empty static `:options` list (relation mode needs `:target`, which a page field cannot declare). `:heading` renders the field as the page's headline — a bigger font, no property-sheet row, and the document's `<h1>` under `/p/` — and is at most one per page (a second is a compile error, not first-wins: a page is title and body, the title is the one heading, and the markdown body makes all the headings it wants). On ordinary types the same widget is a record's title — see `:heading` under [`:ui` subkeys](#ui-subkeys). Anything else in the widget vocabulary is a compile error. `:filter-with`, `:enabled-when`, `:directory-type`, `:caption`, and `:table` on a page field's `:ui` are compile errors.

`:view-form` is **required** (the rollup-requires-`:list-form` precedent — the reader may not hold read on the content type, so the page cannot borrow its forms) and is what renders as the page. `:fields` on it is `t` (the page type's own fields) or a non-empty list naming declared page fields. `:hide-list` and `:children` on the view form are compile errors even as `nil`.

### Runtime

`be-list` / `GET /api/list` on a page runs one parameterized select against the content table (`select <content>.<col> as <field>, ..., <content>.id as id from <content> where <compiled predicates> limit 2`) and returns 0 or 1 record. The SELECT list is capped at the effective View-form projection plus `:id` — never the full declared `:fields` when the view form omits one. String / UUID / integer `:eq` / `:ne` literals are bind parameters (never embedded in quotes); booleans use truthiness forms (`:eq t` → bare column, `:eq nil` → `not column`, `:ne` the mirror), and `:last-days` / `:calendar` use clock SQL, so a page compiled Monday still filters against now.

- **No row-level RBAC on content rows.** The page's own type-resource read is the whole authorization (`be-list`'s page shape; the rollup precedent). The content type's type resource and the content row's roles are never consulted — an author who writes `:filter ((:pages :slug :eq "about"))` with `:type-roles ("public")` has declared that row public by projection; a private row is a row no page selects. See [`docs/roles.md`](roles.md).
- **Request surface.** `filters` (including the bare-UUID shorthand), `sort`, and non-blank `search` are 400s (a page's selection is model-declared; page fields are not searchable). `limit` / `offset` are ignored — a page is not a page of a list. The frontend knows this: page tabs fetch a bare `/api/list?type=<page>` URL.
- **Not record-addressable.** `/api/item`, `/api/id`, `/api/value`, `/api/value-id`, the validate endpoints, `/api/actions`, and writes (`/api/insert`, `/api/update`, `/api/delete`, `/api/upload`) all reject a page type (400), the way they reject a rollup; `/api/column` rejects one too (a page is not a column source). Address a page by its type name alone, even when it has no tab. An `id` on the URL is dropped on the next URL write.
- **Wire flags.** `/api/types` and the list envelope carry `page-type` (pagination owns `page`). Only `/api/types` carries `hide-tab`. Both flags are booleans emitted only when true.
- **No table, no views.** The compiled page has no `:table-name`, no DDL / DML, and no `:views` (`:phase-a-shape :page`); runtime reads use the compiled `:page-table` / `:page-columns` / `:page-where` / `:page-params` keys. A page renders under `/p/` as a document of its own (see [Public pages](#public-pages)): `public-type-p` still excludes it because it has no record page, type index, or feed, and the sibling `public-page-type-p` admits it. The content type may still be public on its own terms — that is a different surface.

---

## Views

```lisp
:views (:main (:tables (:models :images :ratings))
         :tags (:tables (:tags))
         :scoped (:tables (:images :users) :scope :user))
```

| Key | Meaning |
|-----|---------|
| `:tables` | Ordered list of type-keys to JOIN (linear/star graphs only; **diamond joins unsupported**) |
| `:scope` | View-level row filter. Runtime implements bare `:user` only |

### View-level `:scope :user`

`be-list` adds a filter so only rows owned by the current user are returned (via the users join / user id). Distinct from [field-level scope](#field-level-scope).

A plist form of scope is accepted by validation (`valid-view-scope`) but **not** implemented at runtime; use the keyword `:user`.

Compiler injects per view (not author-set): `:sql`, `:aliases`, `:columns`, normalized `:scope`.

Join emission is deterministic: **field declaration order within a type does not affect the generated view SQL.** The join walk skips redundant FK edges whose both endpoints are already joined and never re-joins a table that is already in the view (each table joins exactly once, through one edge). **Diamond join graphs remain unsupported.**

The `:tables` order is load-bearing where a listed type holds a foreign key into a table the view has already joined. The walk gives each table its turn in list order and joins it through the first edge with exactly one endpoint already joined, preferring an edge anchored at the view's first table (`ordered-xrefs`, `find-joinable-xref-connecting`, `lisp/model.lisp`). So list a joiner before the type it joins. A type listed before its joiner joins through its own foreign key instead — a `:contacts` view listing `:items` before `:item-contacts` joins items through `items.opportunity` as soon as `:opportunities` is in the view, and the roster column quietly shows the opportunity's items — and nothing reports it: the compile passes and the hydrate plan resolves.

Joiners get no views.

---

## List queries: paging, sort, search

Every list read — `be-list` from Lisp, `GET /api/list` over HTTP — accepts the same paging / sort / search parameters and returns the same response shape regardless of whether the type is a normal table type or a [rollup](#rollup-types-read-only-analytical). The caller does not choose an execution path; the compiled type declaration does.

### `be-list` keyword arguments

| Argument | Default | Meaning |
|----------|---------|---------|
| `:limit` | `20` | Max records to return. Server clamps any larger value to `200`. `nil` means **all rows** (no LIMIT clause) |
| `:offset` | `0` | Records to skip |
| `:sort` | `nil` | `(:field :asc)` or `(:field :desc)`; direction optional (defaults `:asc`); `nil` = no requested sort |
| `:search` | `nil` | Free-text string, ILIKE-matched against the type's `:searchable t` fields |
| `:form` | `list-form` | Form key to render (`:list-form` / `:update-form` / `:add-form`) |
| `:filters` | `nil` | List of `(type-key field-key operator value)` 4-tuples (see below); a bare UUID string is also accepted (single-record fetch) |

**Filter operators** (`operator-sql`): `:eq :ne :gt :lt :gte :lte :like :ilike :not-like :not-ilike :in :not-in :has-all`. `:in` / `:not-in` take a non-empty list of the field's atom type; nil elements are rejected; `:eq` / `:ne` nil means *is [not] null* (translated to `IS NULL` / `IS NOT NULL`, no placeholder). `:has-all` is field-scoped to M2M list fields (every value must be attached; the chip picker's emission). A filter row may target a joined table's field (including a join-table field); that pulls the join into Phase A (`SELECT DISTINCT id … JOIN …`). The joined table must be one of the listed type's `:main` view `:tables` — the set `phase-a-join-sql` joins — or the listed type itself: a cross-type row naming any other type is a validation error (a 400 over REST) raised before any SQL runs, where it used to reach PostgreSQL and fail with 42P01 (missing FROM-clause entry), because the join SQL selects from no other table. A type reached only through a joined table's own reference — a reference of a reference, as a `states` row is from a `notes` list whose view joins `items` but not `states` — is such a row. The message names the supported spelling when one exists: a row on a singular `:target` field of a joined type (the listed type included) that targets the wanted type, e.g. `(:items :status :in ("10 Open"))` where `(:states :name :in ("10 Open"))` cannot be emitted; when no joined type carries such a field, the filter cannot be expressed against that listed type. This is the list's sibling of a rollup's request-time grain rule ([**Request-time `filters` on a rollup**](#runtime-behavior), `measure-request-grain-filters`), and it stands down on rollups so that rule stays theirs alone. A target-keyed `:in` / `:eq` row — target type key + target identity column, e.g. `(:users :name :in ("admin"))` — compares display values directly against the joined target table; that is the row the reference chip picker and list-cell chips emit. `:eq` / `:ne` / `:in` / `:not-in` on a singular `:target` field of the listed type (no `:join-table`) compares the FK storage column: a non-UUID display name resolves to the target row's UUID (`resolve-reference-id`) — element by element under `:in` / `:not-in`, which render `IN` / `NOT IN` against that column, so `:not-in` never matches a row whose FK is NULL — a UUID-shaped string binds as a UUID without an existence check, null keeps `IS NULL` / `IS NOT NULL` (`:eq` / `:ne`), and no join is pulled in. An unknown non-UUID display name is a validation error there, and under `:in` / `:not-in` one such element rejects the whole row (the reference picker must not replace its target-keyed `:in` row with this row — that guidance stands: the chip row is the picker's emission, and its unknown names match zero, not 400).

```lisp
(be-list :todos "admin" :limit 20 :offset 40 :sort '(:name :desc)
         :filters '((:todos :done :eq :false)))
```

**List chips (filter, then open):** a click on an unhighlighted list-cell chip applies its filter (`:has-all` on M2M fields, a target-keyed `:in` on `:filter-with :reference` fields); a click on a highlighted chip showing the arrow glyph opens the record behind the chip's value — the tab switches to the target type and the record's view form opens, the filter untouched; a click on any other highlighted chip (no arrow) removes that filter, and so does a click anywhere on a chip in the filter region. The arrow is the rule the user learns, and the two chip families earn it differently: a reference chip shows the arrow whenever the row carries the target id — a target row the viewer cannot read still shows it, and the open lands on the record-not-found error, exactly the view form's target-link behavior — while an M2M chip shows it when `/api/value-id` resolves the value to exactly one row the viewer can read (no match, an unreadable row, or more than one match means no arrow; see the `:checkbox-list` bullet and the `:filter-with` row below). The arrow promises the next click opens that record — a chip with no arrow behaves exactly as before. Back from the opened record returns to the filtered list, filter and highlights intact.

### `/api/list` query parameters

| Param | Default | Meaning |
|-------|---------|---------|
| `limit` | `20` | Non-negative integer; clamped server-side to `200` |
| `offset` | `0` | Non-negative integer |
| `sort` | — | `"field:asc"` / `"field:desc"`; direction optional (defaults `asc`). Unknown field, non-`:sortable` field, or bad direction → **400** |
| `search` | — | Trimmed; blank/whitespace-only ignored; silently clamped to 200 characters |

### Response: `:total` and `:sort`

Every successful `be-list` / `/api/list` response carries:

- `:total` — **always present**, the pre-paging count of matching records (RBAC + scope + filters + search applied, no LIMIT/OFFSET). May exceed the number of returned records.
- `:sort` — the **effective** sort as `{"field": "...", "dir": "asc"|"desc"}` (JSON), or JSON `null`:
  - the requested sort, when one was sent;
  - the type's `:default-sort` declaration, when none was sent and the type declares one;
  - otherwise the **default sort** on a rollup (first sortable non-pass-through measure, `desc`);
  - JSON `null` when none was sent, the type declares no `:default-sort`, and it is a base (non-rollup) type;
  - the primary-key tiebreaker that stabilizes paging is **never** echoed.

### `:sort` default and the echo

A type may declare `:default-sort` (see the type-key table above). When a request sends no sort, that declaration applies on both base and rollup types; an explicit request sort always wins. The `:sort` echo always reports the **effective** sort (request, declaration, or rollup policy), never the tiebreaker, so the frontend paints the applied order without asking. The declaration also orders every `allowed-values` FK option list targeting the type: the palette reader applies the same ORDER BY a `be-list` read of the target would.

### Ordering of operations

Authorization → RBAC read permissions → view scope → request filters + search → sort → page. Filtering always runs on the id-selection query, never on the collapsed result; paging is the last step. The authorization step is category-gated: rollups and built-in types require `read` on the type resource (rollup rows have no resources; built-in types keep their system contracts — a denied list is a validation error), while an ordinary author-defined type needs only an authenticated caller and proceeds straight to the RBAC row filter, so the result contains exactly the rows that caller can read — possibly none, which is a successful empty result, not an error.

### Phase A / Phase B (normal types)

List reads on ordinary table types run in two phases:

- **Phase A** selects the page of primary ids with SQL `WHERE` / `ORDER BY` / `LIMIT` / `OFFSET` — fast and indexed. Joins appear in Phase A **only when filters reference joined tables or the sort field is a `:target` field**, in which case it becomes `SELECT DISTINCT id FROM … JOIN …`; with a sort, the ORDER BY column joins the `SELECT DISTINCT` projection, `:total` counts `COUNT(DISTINCT id)`, and the base id stays the tiebreaker before paging.
- **Phase B** hydrates only those ids, using one bound `uuid[]` per statement. It reads the root and requested to-one columns together, then each requested to-many segment separately across the whole page. A nested collection includes its ancestor joins. The same planner serves single-record reads. Lisp collapses each segment's rows per id; the list retains Phase A order. Neither path orders values within a collection. Captions and scope checks use the same physical rows as their values.
- To preserve existing aggregates, a `:list`, `:sum`, `:count` or `:avg` with any to-many edge outside its source path uses the full flat view, even if that edge isn't requested. Missing or ambiguous projections and dependencies spanning segments also use the flat view. Separate statements can observe different snapshots under concurrent changes. See [performance](performance.md).

**Collapse is not paging.** Collapse reduces fan-out rows to one record per id; it is a display-shaping step, not a result-limiting step. Paging happens entirely in Phase A; the count query runs the same predicates without ORDER BY / LIMIT / OFFSET.

On [rollup types](#rollup-types-read-only-analytical), the same request surface is served by measure Phase A (`GROUP BY` grain) instead — same `be-list` contract, no Phase B.

### Errors

- Sort on unknown field, non-`:sortable` field, or invalid direction → 400
- Non-blank `search` on a type with zero `:searchable` fields → 400 (rollups compile to zero searchable fields, so they reject `search`)
- Non-integer `limit` / `offset` → 400
- A filter row naming a type outside the listed type's `:main` view `:tables` → 400, raised before any SQL (the reachability rule under **Filter operators**, above; its message names the supported spelling when one exists)

REST-specific details (auth, error envelope) live in `docs/rest.md` → `GET /api/list`.

---

## Fields

Under `:fields`, each entry is `field-key` → plist (except joiner `:reference` entries; see [Join tables](#join-tables-m2m)).

**Reserved field keys:** `:update`, `:delete`, `:hide-list`, and `:public-url` are reserved — the first two collide with the per-record capability flags injected onto every record, `:hide-list` with the form option `fe-fields` appends beside the field entries in each form object, `:public-url` with the public-page permalink `be-list` / `be-rec` decorate on records of a public type (see [Forms](#forms) and [Public pages](#public-pages)). A same-named author field is a compile error with a rename message.

### Core field keys

| Key | Meaning |
|-----|---------|
| `:type` | Field type keyword (see below). Compile default: `:text` |
| `:ui` | plist passed through to the frontend. **Required** for a column to participate in insert/update SQL and for `fe-fields` emission (needs `:widget`) || `:column` | `t` → physical DB column. Forced `t` if `:target`; forced `nil` if `:type :button` |
| `:default` | Default value. Booleans: `:true`/`:false`. Timestamps: `:now`. UUID: `:generate-uuid`. An absent key at insert takes its default: `:now` stamps the moment of the insert (through `dt:timestamp-string`, the `:spawn` `:now` precedent — always a UTC wire string, whatever the caller's time zone: a default is a server-made value and never passes the REST edge's conversion) and `:generate-uuid` a fresh UUID. Both are reserved keywords the validators admit only on their own field type, so declare them on `:not-null t` columns — on a nullable column a stored NULL is re-stamped by an update that does not mention it. On a column the reload adds to an existing table the default rides along; on an existing column a changed default is neither applied nor reported (Known gap 17) |
| `:not-null` | DDL `NOT NULL`. Optional on `:target` fields (see [Foreign keys](#foreign-keys-target)) |
| `:unique` | DDL `UNIQUE` — written when the table is created. A `:unique t` field added later gets its column but not its index: that is reported (`:unique-index-missing`) and stays hand SQL — index healing covers the identity and sort indexes, not a `:unique t` constraint (Known gap 17) |
| `:identity` | Natural-key participant. See [Identity fields](#identity-fields) |
| `:compose` | Format string for server-side field composition. See [`:compose`](#compose) |
| `:required` | Legacy: if truthy, compiler prepends `#'v-required`. Prefer `:validations (:required)` |
| `:validations` | list of validation hook forms |
| `:source` | how to read the field from a view |
| `:source-all` | options source for select / checkbox-list (`allowed-values`) |
| `:join-table` | M2M joiner type-key; field is a virtual list |
| `:target` | FK to another type (UUID + `ON DELETE CASCADE`). Display value resolved via target identity. Table creation is dependency-ordered; declaration order does not constrain FK targets |
| `:write-to` | write-through spec (see [Write-through](#write-through)) |
| `:autofill` | currently only `:user` → current username at write time |
| `:force-sql-name` | override generated column name string (e.g. `"rating_user"`) |
| `:path` | marks the FS path field on fs-backed types (at most one per type) |
| `:action` | **only** on `:type :button`; single action hook form |
| `:sortable` | `t` → field is eligible for `ORDER BY` in list queries (clickable header). Base (non-rollup) types: only valid on `:column t` fields; compiler emits a sort index when no covering index exists. The compiler injects `:sortable t` on `:created-at` / `:updated-at` for every non-rollup type — an author need not declare it (restating `:sortable t` inside an otherwise valid override is a legal no-op; a bare `(:created-at (:sortable t))` without `:ui` is still a compile error; an explicit `:sortable nil` on either timestamp is a compile error until Model value vocabulary lands `:false`). Rollup types only: the `:column t` rule is relaxed — pass-throughs and `:sum` / `:count` / `:avg` measures are legal; `:list` / `:distinct` measures are a compile error. On a hybrid (regular type with aggregated fields) `:sortable t` on a Phase B measure stays a compile error. Compile error on `:target` (FK) fields of a base type only when the relaxed rule does not hold: `:sortable t` on a `:target` field sorts the list by the target's joined display column (Model Bank `:models` Owner), not the stored UUID; legal only when the field's display `:source` names the target's table, the target is in the type's `:main` view `:tables`, the field neither shares its target with another singular `:target` field on the type nor targets its own type, the display source resolves to a real column of the target (the source view lists the target and the column is one of its column fields — `:id` and timestamps included, M2M fields such as `:users`' `:roles` not), and the target is not `:resources` (the injected `:id` field's edge would claim the join) — each a compile error otherwise (the join walk joins every table once, so those sorts would follow the wrong row, or no column at all); no sort index is emitted for a `:target` field (the ORDER BY column lives on the joined table) |
| `:searchable` | `t` → column is included in free-text `:search` (ILIKE OR-group in Phase A). Only valid on `:type :text` base columns without `:target`. Independent of `:sortable`. Distinct from type-level `:search-sql` (write-through identity lookup). Serialized as a JSON boolean (`true`/`false`, never `[]`). See [List queries](#list-queries-paging-sort-search) |
| `:default-from` | `:user` → copy username when creating user-setting rows |
| `:css-value` | `t` → included in CSS-vars API (e.g. settings `:dark-mode`). A misnomer for the other rider: any settings value the frontend reads at sign-in goes the same way, `:timestamp-format` included — a data value, not a CSS variable |
| `:primary-key` | DDL primary key (injected on `:id`) |

### Field types (`*field-types*`)

| `:type` | General | SQL | Storage / behavior |
|---------|---------|-----|--------------------|
| `:text` | `:text` | `text` | ordinary string column |
| `:password` | `:text` | `text` | hashed on write; omitted from update payload if absent |
| `:real` | `:number` | `real` | |
| `:integer` | `:number` | `integer` | |
| `:boolean` | `:boolean` | `boolean` | values `:true` / `:false` |
| `:uuid` | `:text` | `uuid` | |
| `:timestamp` | `:text` | `timestamp` | stored as a UTC wall clock in the zone-less `YYYY-MM-DDTHH:MM:SS` shape (SQL `timestamp without time zone`); seconds required on write; the REST API reads and renders it in the caller's time zone, UTC by default ([Timestamps and the caller's time zone](#timestamps-and-the-callers-time-zone)); the form widget is `:widget :date-time`; where it is only read — list cells and tooltips, View mode, read-only fields, the picker's trigger — the app displays it in the user's Settings **Timestamp Format** (`YYYY-MM-DD h:mm AM/PM` by default, or `YYYY-MM-DDThh:mm:ss`), a string transform; the wire never changes shape |
| `:list` | `:list` | _(none)_ | virtual M2M list via `:join-table` |
| `:file` | `:text` | _(none)_ | upload token flow; excluded from list-form |
| `:button` | `:button` | _(none)_ | control only; requires `:action` |

### Timestamps and the caller's time zone

A `:type :timestamp` value is stored as a UTC wall clock. The wire shape carries no zone and no offset (`YYYY-MM-DDTHH:MM:SS`, a `T` or a space between the parts), so the zone is a property of the caller, not of the value: the built-in `:settings` type carries `:time-zone`, a validated text field holding an IANA name (`America/Los_Angeles`, `Asia/Kolkata`, `Europe/London`), defaulting to `UTC`. Blank, NULL, a missing settings row and a name the system zone repository does not hold all mean UTC; an unknown name cannot be written (the `:time-zone` validation rejects it), and one introduced by hand SQL is logged once and read as UTC. A settings change applies to the caller's next request.

- **At the REST edge only.** Every authenticated handler reads a timestamp the caller sends in that caller's zone and renders every timestamp it returns in it, on records, single values, `:allowed-values` palettes and `/api/column` values alike. Storage, the `be-*` functions, `view-result`, lifecycle and action hooks, write-through and the public pages stay UTC: a hook, a `:compose` string or a direct `be-insert` call receives and must pass UTC wire strings. The full contract — endpoints, filters, reference display columns, join-table lists, the 400s — is `docs/rest.md` → Timestamps and the caller's time zone.
- **Display is the frontend's.** The wire always carries `YYYY-MM-DDTHH:MM:SS` in the caller's zone. Where the built-in app only reads a value — list cells and tooltips, View mode, read-only fields, the picker's trigger — it renders it in the user's Settings **Timestamp Format** (`:settings :timestamp-format`, a static select): `YYYY-MM-DD h:mm AM/PM`, the default — a space for the `T`, a twelve-hour clock, no seconds — or `YYYY-MM-DDThh:mm:ss`, the wire string as it stands. A string transform on the value's own digits, with no zone arithmetic: a string outside the wire shape is shown as it stands. Inputs, filters, reference lookups and the picker's form state keep the wire shape. Every form field entry carries `timestamp`, the boolean that says which values take the format — an own timestamp column, a reference field or join-table list displaying one, and a rollup's timestamp measure alike (`docs/rest.md` → `GET /api/list`).
- **Real calendar times only.** The shape check stays the loose `*timestamp-regex*`, but a wall clock that names no real day (`2026-02-30T10:00:00`, `24:00`) or that falls in a spring-forward gap of the caller's zone is rejected with a 400, where before it reached PostgreSQL. Outbound, a stored string that names no real wall clock — a text column's leftover — is returned as it stands, as it is to a caller on UTC. In a fall-back fold, when two instants share a wall clock, the later one is stored — the instant PostgreSQL's own conversion picks.
- **Server-made timestamps are UTC.** A `:default :now`, the `created-at` / `updated-at` defaults and trigger, `record-usage`, a `:spawn :close (:… :now)` and the model's literal timestamps never pass through the conversion: they are UTC by convention and merely render in the caller's zone.
- **Existing rows are not rebased.** A timestamp typed before this change carries no record of its author's zone and is read as UTC: for a caller outside UTC it moves by that offset, calendar dates included. Machine accounts (agents' own accounts) stay on UTC unless their zone is set by hand.
- **What does not convert.** `:last-days` / `:calendar` windows, sorting (chronological on the stored UTC either way), free-text search (a timestamp is never `:searchable` — use range filters), public pages, the sitemap and feeds, and an offset or `Z` on the wire: all remain UTC and post-MVP.

### `:source`

```lisp
:source (:view :main
         :table :ratings      ; optional; default = owning type
         :column :rating      ; required when source is present
         :agg :first          ; aggregation
         :scope :user)        ; optional field-level scope
```

If `:source` is omitted but `:column t`, the compiler defaults to:

```lisp
(:view :main :column <field-key> :agg :first)
```

**`:agg` values** (`aggregate-values` in backend):

| Agg | Result |
|-----|--------|
| `:first` | first non-null |
| `:list` | list of non-null |
| `:distinct` | distinct non-null |
| `:avg` | float average |
| `:sum` | sum |
| `:count` | count of non-null |

For M2M list fields (`:type :list` + `:join-table`), the row-display `:source :agg` **must be `:distinct`** — it is a compile error to write any other value there (see [Join tables (M2M)](#join-tables-m2m)).

### Field-level scope

```lisp
:source (... :scope :user :agg :first)
```

Filters aggregated rows to the current user's UUID (via the view alias of the source table's `:user` field). Used for "my rating" style fields.

**M2M list fields (`:type :list` + `:join-table`) have set semantics: the row-display `:source :agg` must be `:distinct`** (omitting `:agg` is allowed — the compiler fills `:distinct`; writing `:list` or any other agg is a compile error). `:source-all` keeps `:agg :list`. A flat LEFT JOIN view with two or more one-to-many arms yields the cross product of the arms, so `:agg :list` duplicates every value; see [M2M row-display is `:distinct`](#m2m-row-display-is-distinct-fan-out-duplicate-guard).

**Does not** control field visibility or editability in the UI.

Requires the source table to expose a `:user` field in that view's aliases.

### `:source-all`

Same shape as `:source`. Feeds `allowed-values` for dropdowns and checkbox lists (distinct from the row-display `:source`). Runtime prefers `:source-all` when present, otherwise falls back to `:source`.

```lisp
:source     (:view :main :table :tags :column :name :agg :distinct)
:source-all (:view :tags :table :tags :column :name :agg :list)
```

`allowed-values-for-field` reads `:table` and `:column` from that plist and loads the options from the related type. Simple targets (no view-level `:scope`, `:default-sort` not on a `:target` field, display column a stored local text/integer/real field in the target's `:list-form`) are read with one ordered column query restricted to the readable ids — the same rows in the same order a `be-list` read of the target would show, minus everything but the display column. Scoped, join-sorted, rollup, and computed-display targets fall back to `be-list-column` on the related type. The plist's `:view` is not used either way. Authors should still set both as in todos/modelbank: `:source` for row display, `:source-all` for the options contract. Preferring `:source-all` alone does not break bidirectional M2M (recursion is handled by the `:skip-allowed-values` flag in the backend, which the fallback path uses).

For M2M list fields, the column used for options and join lookup must be the **single identity field** of the related type (see [Identity fields](#identity-fields)).

### `:ui` subkeys

The `:ui` plist is passed through to the frontend **verbatim** (plus a few keys injected by `fe-fields`). The key set is **closed** (`*ui-keys*` in `lisp/model.lisp`): an unknown subkey is a compile error naming the key and the legal set. Per-key value rules: `:label` must be a string, `:read-only` must be `t` or `nil`, `:hide-label` must be `nil`, `t` (deprecated — the alias for `:everywhere`), or one of the scoped keywords `:add`, `:update`, `:view`, `:everywhere` (`*hide-label-scopes*`; never a string or a list), `:hidden-by-default` must be `t` or `nil`, `:help` must be a non-blank string, `:precision` must be a number (a [lexical-rules](#lexical-rules) simple float or integer literal), `:table` must be a keyword, `:filter-with` must be `:boolean`, `:reference`, `:date`, or a plist `(:kind <kind> [tail])` (`:boolean` takes an optional `:default :true | :false`; the `:reference` and `:date` tails are empty), `:caption` must be a keyword naming a stored text column of the type that supplies the image (legal only with `:widget :image` / `:image-list`; see the row in the table below), `:enabled-when` must be a non-empty list of `(<field> <op> <value>)` rows (see the row in the table below).

| Subkey | Values / meaning |
|--------|------------------|
| `:label` | display label string (auto-generated from field key if omitted) |
| `:widget` | `:textbox` \| `:textarea` \| `:code` \| `:markdown` \| `:html` \| `:link` \| `:stars` \| `:select` \| `:search-select` \| `:file` \| `:file-path` \| `:checkbox` \| `:checkbox-list` \| `:password-new` \| `:password-read` \| `:hidden` \| `:button` \| `:image` \| `:image-list` \| `:heading` \| `:date-time` |
| `:open-label` | Nonblank string for a `:link` widget's Open button. Defaults to `"Open"`. The field label (`:label`) is independent. Rejected on other widgets. |
| `:read-only` | boolean (`t` / `nil`); renders display variant instead of editor |
| `:hide-label` | `nil` (default, shown), or one scoped value: `:add` hides the label on the Add form alone, `:update` on the Edit form alone (a settings edit included), `:view` on the read-only surfaces alone — the View form, a page type's body, a child region's expanded row, and the public record and page documents — and `:everywhere` hides on all of them. `t` is a **deprecated alias for `:everywhere`**: still accepted, kept verbatim in the compiled model and never normalized, with no compile warning — existing models keep working; new models and examples spell `:everywhere`. Legal on any widget. The cell stays and only its text (and its `:help` icon, which follows the label) is hidden, so a form whose every rendered label is hidden collapses its gutter. List column headers, the Columns control and child-region table headers never read the key and always show the label; public FK / M2M relation rows, figures, headings and markdown are untouched, even for `t`. On a page field `:add` and `:update` are legal but inert (a page has no Add or Edit form), and any value on a rollup measure is legal but inert. Wire form (fe-fields passes the value through verbatim on every form's entry): `"hide-label": "add"` / `"update"` / `"view"` / `"everywhere"` as lowercase strings, `"hide-label": true` for `t`, and `"hide-label": false` for an explicit `nil` (not `[]`) — `:everywhere` is deliberately not `true`, so an older bundle shows a scoped label rather than losing one, while `t` keeps hiding everywhere |
| `:hidden-by-default` | boolean (`t` / `nil`, default shown). With `t` the column is available but hidden until the user turns it on from the Columns control, which lists it in its pinned (hidden) section. Legal on any field; only a list's column set reads it. **Wire form:** `"hidden-by-default": true` on every form's field entry — the verbatim `:ui` passthrough, so an explicit `nil` serializes `false`, not `[]`. **Where it is inert:** the Add / Edit / View forms, the public pages and list headers ignore it, and the main list applies it only where the Columns control renders — on a rollup, or an ordinary type declaring no add / update / view form, every column shows, because nothing could bring a hidden one back. **Storage:** a browser that already holds a stored hidden-columns entry for the type keeps exactly what it stored; only a browser with no entry gets the default. Toggles and Show all store the array, `[]` included, so a field flagged later stays visible on a browser that has stored an entry. **Child region:** the embedded child region has no Columns control and drops default-hidden columns; the value stays readable on the child's view form, so do not flag every column of a child type. **Injected timestamps:** a Created / Updated column that is available but hidden by default is declared through the override grammar in "Presenting the timestamps" — naming the timestamp in a form without the override still emits nothing |
| `:help` | non-blank string of markdown; help text rendered beside the field label on Add / Edit / View forms via a click-to-toggle "?" button (collapsed by default; inline code for option names, bullets for choices; Esc and click-outside close the panel). Compile error together with a `:hide-label` that hides the label on every form — `t` or `:everywhere` — because the icon anchors to the label; a scoped `:hide-label` compiles, and the icon is suppressed only on the forms where that value hides the label. Legal on every widget, including inert cases: `:widget :hidden` fields never reach the wire and help on a rollup field never renders (rollups have no add/update form and list headers ignore it) — both are legal, documented, not rejected. List column headers ignore `:help` (the list-form payload still carries it, verbatim passthrough). Wire form `"help": "<markdown>"` |
| `:precision` | number; JavaScript `toFixed` for numeric display (e.g. average rating) |
| `:options` | list of non-empty strings; static dropdown values (requires `:widget :select`) |
| `:table` | keyword; **overwritten on the wire by `fe-fields`** from source table / type-key; used for `/api/file` URLs. Still authorable (compile-checked as a keyword) but normally left out |
| `:filter-with` | `:boolean` or `(:kind :boolean [:default :true \| :false])` — legal solely on a `:type :boolean` field with `:column t`; renders a three-state Any / Yes / No select on the list toolbar. Yes/No sends an `:eq` filter with the string `":true"` / `":false"` (`parse-filters` coerces these to the keywords on boolean fields). `:default` is optional — it seeds the select's initial state on first entry to the type (and Clear filters restores it); omitted means Any, and `:default :any` itself is a compile error (Any is unspellable). Wire forms: `"boolean"` vs `{"kind":"boolean","default":true}`. The default is frontend initial state only — `/api/list` without filter rows returns everything. `:reference` or `(:kind :reference)` (empty tail — every tail key, not just `:default`, is a compile error; a reference filter starts unfiltered, no `:default` analogue) — legal solely on a `:target` field (no `:join-table`) that the list form includes (compile error otherwise; M2M fields get automatic chip filtering instead). Renders the list-toolbar chip picker over the field's `allowed-values` palette and the field's list-cell value as a click-to-filter chip (a NULL FK renders the plain cell); the picker emits one target-keyed `:in` row per field — `[["users","name","in",["admin"]]]`, first element the field's `:target` type key, second the target's identity display column (the wire `:column`) — union within the field (a single-value FK has no intersection reading), AND across fields *except* two reference fields sharing one target, which compare the one shared join column against both IN lists (distinct selections typically match nothing; per-field same-target rows are not expressible in v1 — the fix is the joined-column-aliasing relaxation, post-MVP) and with M2M chips (which keep `:has-all` intersection within their own field). For cell chips to match rows, the field's `:source` must display the target's identity column — cell chips filter on the displayed value — and `:source-all` must agree so the picker's palette holds the same names; a `:source` pointing at any other column renders chips (and palette entries) that do not reliably identify the referenced row — zero matches, or wrong matches when a displayed value coincidentally equals another row's identity; nothing in the compiler enforces the agreement yet. Values are display names compared directly against the joined target table — nothing resolves them, so an unknown name matches zero rows, never a 400. Do not "fix" the row into a listed-type row (`[tasks,assigned-to,in,…]` names a display column the join-free base SQL never joins — Postgres 42P01) or a `resolve-reference-id` story (that is the write path's mechanism). A highlighted reference cell chip also opens the referenced record in its type's tab — the click navigates instead of unfiltering, through the record's own `"<field>-id"` list sibling (each row's FK, so two rows showing the same display value open their own records; suppressed shapes — two FKs to one table, self-FK — emit no sibling and stay filter-only, no arrow; an unreadable target row still shows the arrow — the open lands on the record-not-found error, like the view form's target link). Wire forms: `"reference"` vs `{"kind":"reference"}` |
| `:enabled-when` | non-empty list of `(<field> <op> <value>)` rows, legal solely on `:type :button` fields. Gates the button by **record state**: the frontend renders it disabled and `be-action` rejects (validation error, checked before `"running"` is stamped) when any row fails. Operators (v1 closed set): `:eq :ne :gt :lt :gte :lte :in :not-in`; `:like` family / `:has-all` are rejected as deferred. Rows are AND-composed (appending a row only restricts). `:eq`/`:ne` with an empty literal (`""`) compare against the single empty class — nil, `:null`, or `""` — so `(:model :ne "")` disables until a model is set and `(:model :eq "")` is its mirror; ordering ops fail closed on type mismatch; `:in`/`:not-in` take non-empty literal lists. A row naming a field absent from the record or holding NULL fails the row (**fail closed**). The typical gate targets the button's status companion — `(:complete-status :ne "complete")` disables only after a successful run; `"failed: …"` keeps the button live (the re-run recovery path) — but any field on the type works (gate the status companion, not a `:completed` boolean, so failed runs stay re-runnable). Wire form (keywords serialize as strings): `"enabled-when": [["complete-status","ne","complete"]]`. `:enabled-when` is the one dual-consumed `:ui` subkey (backend enforcement + frontend disable); the rest are presentation-only |
| `:directory-type` | keyword; **required** with `:widget :file-path` and with `:widget :image` on a `:path t` leaf field, and forbidden everywhere else (including non-path `:image` and `:image-list` — the `:options`/`:select` precedent). Names the type whose rows fill the widget's folder select; must name an existing type in the model (compile-checked). The frontend reads that type's list form for the `:path t` field (the folder column — schema-derived, not assumed to be `:name`) and lists it via `/api/list`, so options are exactly the directories the current user can read; `/` is always offered and is the default when the path is empty. No filtering beyond what `/api/list` already enforces |
| `:caption` | keyword; **optional**, legal only with `:widget :image` or `:image-list` (a compile error on any other widget, and a present `nil` is an error — the key is either a keyword or absent). Names the field whose stored text captions the image — an **authored caption**. The named field must be a stored text column (`:column t`, `:type :text`, no `:target`) of **the type that supplies the image value**: the field's `:source :table`, else the owning type. One rule then covers an own-row cover (`:cover` beside `:cover-caption`), a `:target` image field, a one-to-many gallery and an M2M list. It cannot be the image field itself, and the key is rejected on a rollup measure (measure values come from SQL `array_agg`, where the row-aligned pairing is not implemented). Compile errors name the image field, the owning type, the supplying type and the bad key. **Wire:** the field's own value keeps its shape (an `:image-list` stays a list of paths); the captions ride a record sibling, `"<field>-captions"` — a list of `{name, caption}` pairs, each built from one view row so a caption never drifts onto another image. A row whose caption is null or blank yields no pair, and the key is **omitted entirely** when there are no pairs (never `[]`). The sibling rides `GET /api/list` and `GET /api/item` records and the public pages' guest reads, for every form that names the field; `/api/column` is unaffected. The lightbox shows the authored caption with the full stored path as the fallback, and matches a caption to its image by exact name, never by position. On a public page (`/p/`) the caption is the figure's `<figcaption>` and its alt text. A derived key that collides with a declared field (`:gallery` beside `:gallery-captions`) is a compile error. Markdown in a caption is not rendered. See `docs/rest.md` → `GET /api/list` |

#### Date range filters (`:filter-with :date`)

`:ui (:filter-with :date)` and `:ui (:filter-with (:kind :date))` are legal only on a stored `:type :timestamp` field with `:column t` that the type's list form includes; a missing column, a relation or join-table shape, a field omitted from that form, a rollup, or a page field is a compile error. The empty plist tail is the only plist form: `:default` and every other tail key are rejected, and there is no `:default` in v1. An injected `:created-at` / `:updated-at` presentation override can carry the declaration when its existing read-only timestamp override rules are satisfied. Page fields reject the presence of any `:filter-with`, including the existing kinds, because they bypass the ordinary field compiler and have no list toolbar.

A range from `2026-12-01` through `2026-12-31` emits the existing half-open rows `[["events","starts-at","gte","2026-12-01T00:00:00"],["events","starts-at","lt","2027-01-01T00:00:00"]]`: the lower bound is inclusive, the upper bound is the day after the inclusive To date and is exclusive, and every operand carries full `YYYY-MM-DDTHH:MM:SS` seconds. A bare `2026-12-01` operand is not a timestamp and is rejected; `lte` with `23:59:59` is not used. The rows AND with every other filter row and with another pair on the same field. The REST edge's existing `inbound-filter` / `inbound-filters` path reads the zone-less operands in the caller's configured zone, so this declaration needs no new operator, route, or backend SQL change.

The list toolbar gets one compact calendar-icon trigger per declared field, one removable active-range chip, and a panel with presets and typed From / To boxes. Today, This week (Sunday through Saturday), This month and Last month cover whole calendar periods. Next 7 days includes today and the following six days. Last 7 days and Last 30 days both end today. Presets use civil dates, apply immediately, leave the panel open and recalculate when a saved view is applied later.

Typed text applies only after an edit, on Enter in either box or on a dismiss that is not Escape / ×, when both boxes are real dates with From ≤ To; an equal apply is a no-op, while an invalid, incomplete, reversed, or untouched draft is discarded on close. The active chip's × and Clear filters clear the range.

Range state rides the canonical URL as a `dates` JSON object keyed by field key: a preset is `{"preset":"last-30-days"}`, and a typed range is `{"from":"2026-12-01","to":"2026-12-31"}`. Parsing pads typed dates to ISO civil dates, checks From ≤ To, canonicalizes field keys and entry key order, omits empty state, and warns and drops only a malformed `dates` param. A well-shaped entry for a field not declared `:date` in the arrived list form is retained like other URL state, emits no rows, and renders no control or chip; a later form that declares it activates it. Clear filters removes it. Saved views use the same canonical query projection, so a saved preset remains rolling while a saved typed range stays fixed.

The browser's civil today and the caller's configured zone can differ near midnight; that is a documented v1 limitation. A midnight bound inside a spring-forward gap is also a documented second v1 limitation: the existing time-zone path rejects that wall clock and returns 400 for the whole list. If Donnie approves the plan without a Note choosing gap resolution, this documented-400 behavior is pinned; resolving `:gap` operands would be a separate REST/time-zone change, not part of this filter declaration.

Widget semantics:

- `:textbox`: single-line `<input type="text">`
- `:link`: a single absolute HTTP(S) URL in a stored `:text` column, without `:target`, `:join-table` or `:path t`. An ordinary field reads its own column from a view with `:agg :first`. Add and Edit use a one-line URL input. In the app, a list or read-only field shows an Open link styled as a button and a small **Copy URL** icon. Open takes the reader to a new tab, and Copy puts the full address on the clipboard. Neither invokes an action. Public pages show only Open. Missing or unsuitable addresses have no controls.
- `:textarea`: multi-line `<textarea>` (~8 rows, resizable); on a public page (`/p/`) its value keeps its line breaks (`class="prewrap"`)
- `:code`: a monospace `<textarea>` (~12 rows) when editable, a compact preview in list cells, and a wrapping listing in read-only fields and on [public pages](#public-pages). The listing highlights Lisp and JSON and offers **Copy Code** for the original text, including indentation and line breaks. Other languages and listings above the model size limit stay plain and copyable.
- `:markdown`: renders the value as Markdown (react-markdown + remark-gfm: tables, strikethrough, task lists, autolinks) in list cells and View mode; Edit and Add stay a plain `:textarea` (~8 rows, same as `:textarea`). Legal only on `:type :text` + `:column t` fields, never on `:target` fields (compile error; rollup fields are covered by the column rule — a rollup has no table). No raw HTML (default escaping, no `dangerouslySetInnerHTML` — anyone with update permission writes the field, so XSS would be privilege escalation); links open in a new tab (`target="_blank" rel="noopener noreferrer"`). List cells clamp to ~4.5em with overflow hidden (the `:code` treatment; View mode is the reading surface); an empty list cell renders nothing, an empty View renders an em dash. A body can embed pictures as [Markdown image blocks](#markdown-image-blocks), a video as a [Markdown video block](#markdown-video-blocks), and an inline image with company in its paragraph renders as an [icon](#markdown-inline-icons)
- `:html`: a source-edited HTML fragment, sanitized to a restricted grammar on save (tags, `lp-` classes, `title` / `aria-label`, safe `href`, and `/p/files/` image or MP4 sources — never scripts, styles, forms, ids or inline styles). Edit and Add are a monospace 16-row textarea; the View form and the page body mount the server-cleaned fragment; everywhere else — a list cell, a tooltip, a child region's row — it reads as plain text. Legal only on a stored `:type :text` + `:column t` field reading its own column (`:view … :agg :first`), or on a page field over one; never on a `:target`, `:join-table` or `:path` field, and never an `:author-field` or `:keywords-field`. Whoever may write the row may write the field — no Styling permission is involved. On `/p/` the fragment is published as content under `<div class="html-body">`, without the runtime skin. The grammar, with the stylesheet slot's and the selector contract's, is [docs/styling.md](styling.md)
- `:stars`: interactive StarRating (editable) or static (read-only / list)
- `:checkbox`: single boolean checkbox
- `:checkbox-list`: multi-select from `allowed-values`; the frontend adds client-side search once the option set reaches 10. On list views, chip-filterable fields (the same widget, joined table) also offer a searchable per-field chip picker fed by `allowed-values` (its search box appears once the option set holds 9 or more values — the forms' threshold of 10 or the panel's 8-row cap hiding rows, whichever binds; the panel stays open across picks and applies each one immediately), applying the same `has-all` filter a cell chip applies — M2M chips keep emitting `has-all` (intersection within the field, unchanged); the reference picker's target-keyed `:in` row is the union spelling, and both operators stay wire-legal for direct API use. A highlighted list-cell chip on a join-table field also navigates: when its value resolves through `/api/value-id` (on the field's wire `record-lookup` key) to exactly one row the viewer can read, the chip shows an arrow and the click opens that record in its type's tab; otherwise — no match, an unreadable row, or more than one match — it behaves as before: no arrow, the click unfilters
- `:select`: `<select>` dropdown. Two modes:
  - **Relation** (default): options from `allowed-values` via `:target` (foreign key). Requires `:target` + `:source` + `:source-all`.
  - **Static**: options from `:options` (a list of non-empty strings). Requires `:ui (:widget :select :options (...))`. No `:target` or `:join-table`. The stored value is the option string itself. See `models/test/static-select-test.lisp` for an example.
  - A bare `:widget :select` with neither `:options` nor `:target` is a compile error (empty dropdowns are not a valid mode).
- `:search-select`: searchable single-select picker for `:target` fields — the single-select twin of `:checkbox-list`'s search, with the same selected-above / search / unselected-below anatomy; radios (mutually exclusive options, the selected section capped at one row) in place of checkboxes. Opt-in for large target tables (`:select` stays the default rendering). Client-side filter over the same `allowed-values` palette `:select` consumes (v1; server-side palettes are post-MVP). The current selection always renders in full above the list as a checked option row (even when absent from the palette); search box at ≥10 options; scroll box capped at 100 rendered rows with a "N more — type to narrow" hint. Picking an option below moves it to the top row and drops the old selection back into the list. Clicking the checked option (or its ✕) clears the value **only when the field is nullable**: `fe-fields` emits `:not-null` as a JSON boolean, and clearing submits JSON `null`, which arrives as Lisp `nil` and writes SQL NULL (`resolve-reference-id`). Required (`:not-null t`) targets get no clear path at all, same as today's `<select>`. Requires `:target` (compile error otherwise); static `:options` is **not** legal here (the `:options` + `:search-select` combination signals in `valid-options-value` — static lists stay `:select`).
- `:file`: multipart file picker on an fs-backed leaf type (`POST /api/upload` → `file-token` → `POST /api/insert`), paired with the type's `:path t` field (`:widget :image` for image types, `:widget :file-path` for generic file types). Picking a file prefills the paired `:path t` field's editable filename box with the file's basename and, when that field uses `:widget :image`, drives its live local thumbnail preview before upload
- `:file-path`: folder select + editable filename for the `:path t` field of a generic (non-image) fs-backed leaf type such as `models/file-server.lisp` (for image types, put `:widget :image` directly on the `:path t` field instead; see [Types that take uploads](#tree-and-filesystem-backed-types)). Splits the stored path at the last `/` (folder = everything up to and including it, filename = the remainder), joins them back on every change, and submits the same one-string value a `:textbox` submits — the API is unchanged. Folder options come from `/api/list` on the `:directory-type` type (default `/`, always offered); the filename is prefilled from the basename of the sibling `:widget :file` field's picked file and stays editable. Requires `:ui (:widget :file-path :directory-type <type>)`; see `:directory-type` above
- `:date-time`: date-time picker for a `:type :timestamp` field — legal only there (compile error otherwise). A trigger shows the committed value in the user's Timestamp Format (Settings; `YYYY-MM-DD h:mm AM/PM` by default — [Timestamps and the caller's time zone](#timestamps-and-the-callers-time-zone)) and the panel edits the wire shape; clicking the trigger opens a panel of the app's own, drawn in the page out of ordinary labelled controls — a **Date** box, a month grid of day buttons (today outlined, the picked day filled; `«` `‹` `›` `»` step a year or a month), **Hour** (1–12) / **Minute** / **Second** boxes with **AM** / **PM** buttons — a twelve-hour clock in every browser, whatever the platform's own preference — and a **Clear** / **Cancel** / **OK** footer. No browser-native control is in it, so it looks and behaves the same in every browser and on every platform, and nothing can open over its buttons (the native calendar it replaced was an OS-level window that covered the footer and closed differently in Chrome, Firefox and each platform). The panel edits a draft: **OK** applies it and Enter in any box is OK; **Cancel** (or Escape) drops it; any other close — a click outside the panel, the trigger again, Tab out of it — keeps what was edited but never clears, so a pick is not lost by going straight to the form's Submit, and changes nothing in a panel that was only opened and looked at. Pick or type: the panel opens filled in on an unset field — today's date in the Date box, the time on the clock as the panel opened in the time boxes — so **OK** alone submits that wall clock; a day click sets the date and leaves the time as it stands, giving that day the current time; with the date cleared since there is no date, and the time boxes hold that same clock time; in the grid the arrow keys move among the month's days and pick the one they land on; each box takes one or two digits per field (the Date box `YYYY-MM-DD`), shows what was typed until it loses focus and then its padded form, and moves the draft as soon as it holds a real value (5 in Minute is `05`); in a time box the up and down arrows step, an hour turning AM to PM and back as it passes between eleven and twelve. A box that cannot become a real value (25 in Minute, 13 in Hour, 30 February, another format) turns red, the draft never takes it, and it goes back to its last real value when it loses focus; OK waits while a box is red or a time box is blank. The draft omits zero seconds, so the frontend pads `:00` before submitting — the backend requires seconds and rejects a minute-only value. **Clear** empties the date — the time boxes go back to the clock's time — and **OK** then applies it, the one way to clear the field, which on Edit submits `null` (clear-to-NULL on a nullable field); a `:not-null` timestamp offers no **Clear**, and its **OK** waits until it has a date (the backend rejects a null there). Zone-naive: the picker does no zone arithmetic — no conversion to or from browser-local time — and its wire value is a wall clock in the caller's configured time zone (the Settings **Time Zone** field; UTC by default), exactly as if the same string were typed into a `:textbox`: the API reads a typed value in that zone, stores UTC, and renders the stored value back in it. For a UTC caller the picked wall-clock time is what is stored and what the picker shows again; for any other zone the stored UTC differs from the pick by the zone's offset ([Timestamps and the caller's time zone](#timestamps-and-the-callers-time-zone)). Add and Edit forms, main form and region panels alike. Read-only fields, View mode, and list cells show the value in the user's Timestamp Format, as `:textbox` does where it is read-only; an editable `:textbox` on a timestamp field shows and takes the wire string
- `:password-new`: masked input + confirmation box for creating / replacing a stored secret; on edit forms an untouched (blank) value means "keep current password"; `autoComplete="new-password"`
- `:password-read`: single masked box for typing an *existing* secret that is not stored by this form (e.g. settings Current Password); no confirmation, no placeholder, `autoComplete="current-password"`
- `:button`: action button (update form only)
- `:hidden`: omitted from form entirely
- `:image`: two roles depending on whether the field is the `:path t` field of an fs-backed leaf type (see [Types that take uploads](#tree-and-filesystem-backed-types)). On a leaf `:path t` field, `:image` is editable and takes uploads itself — no `:column nil` mirror field is needed: it requires `:directory-type <type>`, omits `:read-only t` (explicit `:read-only nil` is legal; explicit `:read-only t` is a compile error), renders the folder select and editable filename beside a thumbnail on Add, Edit, and child-region Add forms (a local preview for a newly picked file; the persisted stored thumbnail on Edit), renders the thumbnail beside the full stored path on View forms, and draws a thumbnail + basename in list cells. On a non-leaf (directory) `:path t` field, `:image` is a compile error (`valid-path-field-widget`). Everywhere else (a `:target` cover field, a non-path mirror, a non-fs-backed type, or a page type), `:image` is a display-only thumbnail (`:read-only t` injected; `:read-only nil` and `:directory-type` are compile errors). Optional `:caption <field>` supplies an authored caption on both roles — see the `:caption` row above. A stored file the browser cannot draw (a PDF beside a gallery's screenshots) renders as a file tile in the thumbnail and as a file card with a Download link in the lightbox, and so does a file that fails to load — never the browser's broken-image icon. An MP4 keeps its tile in the thumbnail and, in the app, plays in the lightbox — a native `<video controls>` player where the picture goes, under the same links and caption strip, with no autoplay; Left / Right page the gallery there and never seek the film; paging away from it or closing the lightbox stops it; and a player whose file fails to load is the card, as a failed picture is. On a form the non-path tile has its file name beside it (a `:path t` View row shows the full stored path instead). On a public page (`/p/`) a non-image is a file card
- `:image-list`: display thumbnail grid (always read-only for MVP — still a compile error on a `:path t` field because a path field holds a single scalar path, never a list; see [Types that take uploads](#tree-and-filesystem-backed-types)); optional `:caption <field>` — an authored caption per image in the list, see the `:caption` row above. A stored file the browser cannot draw (a PDF beside a gallery's screenshots) renders as a file tile in the thumbnail and as a file card with a Download link in the lightbox, and so does a file that fails to load — never the browser's broken-image icon. An MP4 keeps its tile in the thumbnail and, in the app, plays in the lightbox — a native `<video controls>` player where the picture goes, under the same links and caption strip, with no autoplay; Left / Right page the gallery there and never seek the film; paging away from it or closing the lightbox stops it; and a player whose file fails to load is the card, as a failed picture is. A list cell shows the first image of the list, or its first file when there is none. On a public page (`/p/`) a non-image is a file card, and the list is ordered by its stored path
- `:heading`: the record's title rendered as a headline. On an ordinary type it is a single `:type :text` value of the record's own (an omitted `:type` reads as text), never on a `:target` field (another record's name), a `:join-table` field (a list), or a rollup measure (a rollup has no record to headline) — each a compile error naming the field — and at most one per type (a second is a compile error naming the field, not first-wins: a type has one heading, a record's title). It need not be `:identity t` — on a public record page the heading is the record's title, so a slug or a code may stand beside it as the identity. Add, Edit and the child region's panel edit it as a `:textbox`. The record View form and a page body render it bare — no property-sheet row and no label — as the document's headline carrying the `:styling` `heading` slot's style (see [`:styling`](#built-in-types-base-model)); a list cell prints plain text. On `/p/` it is the record's title (see [Public pages](#public-pages)). `:hide-label` is inert on the view surfaces, where a heading draws no label anyway, and `:help` shows on Add and Edit alone. On a page field the same widget is the page's headline (see [Page types](#page-types))

Compiler default injection (missing keys get safe compile-time defaults):

- Missing `:widget` → compiler injects `:widget :textbox`
- Missing `:read-only` on `:image-list` or non-path `:image` → compiler injects `:read-only t` (both are display-only for MVP; leaf `:path t` `:image` fields stay editable)
- Explicit `:read-only nil` on `:image-list` or non-path `:image` → compile error (editable non-path image widgets are post-MVP); explicit `:read-only t` on a leaf `:path t` `:image` field → compile error (an upload form must send the path)
- Missing `:label` (when `:ui` is present) → humanized field key: split on `-` / `_`, title-case each word, join with spaces (e.g. `:average-rating` → "Average Rating", `:name` → "Name")
- Missing `:open-label` on a `:link` → `"Open"`
- `:hidden` is never implied by omission; it must be set explicitly
- Principle: the compiler injects safe defaults for missing keys so author models stay small and syntax can simplify later (AI/no-code tiers)

Abolished keys and values (compile-time errors if present):

- `:input-type`: renamed to `:widget`
- `:render-as`: deleted; presentation derives from `:widget`
- `:form-control`: rejected name; never shipped
- `:line` as a widget value: use `:textbox`
- `:text` as a widget value: use `:textarea`
- `:password` as a widget value: split by intent — `:password-new` to create/replace a stored secret, `:password-read` to collect an existing one (the field *type* `:type :password` is untouched)
- `:read-only` as a widget value: use `:read-only t` boolean flag

Notes:

- `:widget :hidden` → excluded from `fe-fields`
- `:widget :button` is required on button fields so the FE renders a control

### Markdown image blocks

A `:markdown` body can embed pictures that look and behave like the `:image` and `:image-list` widgets: a top-level fenced code block whose opening line is `image` (one picture) or `image-list` (a run of pictures). Each picture is a thumbnail inside the prose that takes a display width the block gives, and in the app a click enlarges it in place. No model key declares a block — the type is inferred from each path — and any other Markdown tool shows it as a code block of file paths. Thumbnail generation is not part of it: the surfaces scale the stored file.

````markdown
Some prose.

```image 320
/p/files/images/home-demo.png "The home page as a visitor first sees it" https://demo.example
```

More prose.

```image-list 160
/p/files/images/scenebook-cast.png "The cast board, sorted by scene"

/p/files/images/scenebook-schedule.png "A shooting day"
```
````

**The spelling.** It is deliberately narrow, because two independent parsers must agree on it — CommonMark in the app, 3bmd on `/p/` — and a block is a picture only where both read one.

- A block is a **top-level fenced block**: its opening fence is exactly three backticks at the first column, on the first line of the body or on the line after a blank line (a line of spaces and tabs only), and it closes with a line of exactly three backticks. A tilde fence, an indented fence, four or more backticks, an unclosed fence, a closing line with trailing spaces, indentation, or extra backticks, and a fence inside a list item or a blockquote are not blocks. Leave a blank line before a block: glued to the line above it, a block is a figure on `/p/` after a heading, a table, or another fence and a code block in the app.
- The opening line is `image` or `image-list` (lowercase, exact), optionally followed by whitespace and a **width**: one or more digits that do not start with `0`. Nothing else — no sign, no unit, no second number.
- Every other line names **one picture**: its public path `/p/files/<type>/<path>` (the **MD** copy icon on a file row copies this root-relative path, without a hostname or Markdown delimiters), then optionally a **caption** in double quotes, then optionally a **link**, which is one URL with no spaces. Blank lines between pictures are ignored, and a list keeps the order written (where an `:image-list` *field* sorts by stored path).
- `image` names exactly one picture; `image-list` names one or more. Every picture of a block is of one type: the first path segment after `/p/files/` is the same on every line, compared without regard to case.
- The **picture line**: spaces, tabs, and carriage returns at both ends are trimmed. The path is the leading run of characters that are not a space, a tab, or a double quote, and it must be printable ASCII; everything from its first `?` or `#` is dropped, as the public file route drops both. Each path segment is percent-decoded the way the route decodes it (UTF-8; `+` is never a space), and a segment that fails to decode, is empty, is `.` or `..`, or holds a control character, a slash, or a backslash makes the line malformed. After the path, a double quote opens a caption that runs to the **last** double quote on the line, so a caption may itself hold them; runs of spaces and tabs inside a caption collapse to one space, and an empty caption is no caption. What follows the last quote is the link; with no quote, the rest of the line is the link.
- **Line endings**: a line may end with a newline or with a carriage return and a newline, and a body may mix the two. A carriage return that is not followed by a newline is not a block on either surface.
- A block whose opening line is not recognised, that names no picture, that holds one malformed line, a second picture under `image`, or two types is **not a block**: an ordinary code block on both surfaces, so its lines stay visible and nothing an author wrote disappears silently.

**In the app** — view forms and page bodies, region rows, `:help` panels, and `:page-description`: every surface that renders Markdown, with none opting out.

- The bytes come through `/api/file`, as the widgets' do, so they serve by the signed-in reader's permission: a reader sees any image they may read, a private one included, where an inline Markdown image at the same `/p/files/` path shows only once the image is public.
- The width is the picture's width in pixels and an upper bound: a picture never exceeds the column and shrinks on a narrow screen, and it is never cropped or distorted — its height follows its own proportions. Omitted, the defaults are the widget sizes: 60px for `image` and 80px for each picture of `image-list`. In `image-list` the width is each picture's, not the row's.
- The caption is the picture's alt text and sits under it; without one the alt is the file name and nothing sits under. The image row's stored caption (`:ui :caption`) is never looked up: a block's caption is written in the block. A caption wraps within the picture's width, so a block that captions should give a width.
- A click on an unlinked picture opens the lightbox over the text at that picture; an `image-list`'s lightbox pages through the block's pictures with the arrows and the keys, and Esc or a click closes it. The lightbox's caption strip shows the block's caption and, without one, the stored path.
- A picture with a link is an anchor that opens in a new tab — the app's rule for every Markdown link — and not a lightbox trigger. A link the app's URL policy drops leaves the picture unlinked.
- A file the browser cannot draw (a PDF) is a file tile, and in the lightbox the file card with its Download link, as for the widgets.
- An MP4 is a tile in the block and plays in the lightbox, as the widgets' does.
- The one-line list-cell preview still shows a block's raw lines, as it shows a code block's.

**On `/p/`** the public renderer lifts each block out of the body and prints it through the figure printers: one `<figure>` per picture for `image`, a `<div class="gallery">` row for `image-list`, in written order, and no lightbox there. The bytes come from `/p/files/<type>/<path>` as written, and the route authorizes the file row as guest at fetch time, so a private image is a path on the page and a 404 at fetch — as for every figure. A given width is the figure's `width` (an inline style with `max-width:100%`, and a `width` attribute on the `<img>`); omitted, the picture is up to the column, as every figure is. The caption is the `<figcaption>` and the alt text; without one the file name is the alt and there is no caption. A link is an anchor around the `<img>` through the walker's URL policy — `target` and `rel` for an absolute http(s) URL, none for a `/p/` path or a fragment — and a dropped link leaves the picture with no anchor. A file the route does not serve as an image (a PDF or an MP4) is the file card whatever width or link its line gives, and an SVG or HTML file is the card with no anchor. A block's captions, never its paths, are what the plain-text walkers read (the meta description, the feed description, and the title fallback), and a block's image pictures join the preview-image candidates below.

### Markdown video blocks

A `:markdown` body can embed a video that plays inline: a `video` fence, which is the [Markdown image block](#markdown-image-blocks) spelling under a third keyword. The opening line is `video` (lowercase, exact), optionally followed by whitespace and a **width** in pixels (the image block's rule: one or more digits that do not start with `0`); the body names exactly **one** `/p/files/<type>/<path>` source (what a file row's **MD** copy icon gives), an optional quoted **caption**, and an optional **link** — the picture line's six steps, unchanged. Nothing else about the block grammar changes: the same top-level three-backtick fence on the first line of the body or after a blank line, the same line-ending rule, and a fence that breaks any of it — `Video`, `video-list`, two sources, a malformed line — is an ordinary code block on both surfaces, so its lines stay visible.

````markdown
```video 640
/p/files/files/demos/introduction.mp4 "Data UI in 30 seconds"
```
````

The two parsers recognise the grammar alone; what a `video` fence draws is decided when it is drawn, by what its one source is:

- **An `.mp4` is a native HTML player** — `<video controls>` with no JavaScript, no autoplay, and `playsinline`, asked to preload only the file's metadata. It fits the column: a width from the fence is the player's width in pixels and an upper bound, and with no width the player takes its own width up to the column; either way it keeps the film's proportions and shrinks on a narrow screen. The picture blocks' default widths (60px and 80px) do not apply — they are thumbnail sizes. Until the browser has the file's dimensions the player is a 300×150-proportioned box, and it reflows when the metadata arrives: nothing probes the file. In the app an MP4 also plays in the lightbox when an `image` / `image-list` block or an `:image` / `:image-list` widget names it.
- **Anything else falls back.** A `.mov`, a `.webm`, a name with no extension, and a picture named by a `video` fence are not video: on `/p/` the fallback is the file card (as a PDF in an `image` block is), and in the app the file tile with the file's name. In the app a player whose file fails to load falls back to the tile too. One spelling differs by surface: an uppercase `.MP4` plays in the app and is the card on `/p/`, where the route refuses every uppercase extension.

**The caption and the link.** The caption sits under the player and is its accessible name; without one the file name is the accessible name and nothing sits under. The link sits in the caption row, never around the player — an anchor around a player would turn every click on a playback control into a navigation. With a link the caption is the anchor's text, or the file name when there is no caption. In the app the anchor opens in a new tab, the app's rule for every Markdown link, wherever the href points.

**The link rule is the public pages' URL policy, on both surfaces.** Kept: a relative `/p/` path, a `#` fragment, a clean `mailto:`, a clean `tel:` number, and an absolute `http` / `https` URL with no credentials. Dropped: `javascript:`, `data:`, `file:`, protocol-relative (`//host/…`), `mailto:` in any other case or with more than one `@`, `tel:` in any other case (see [Public pages](#public-pages)), and any URL with userinfo — and a dropped link leaves the caption as plain text, with no anchor. One rule decides this link on both surfaces because the app's ordinary Markdown links (and an image block's picture link) follow react-markdown's own URL transform, which keeps what the public pages' policy drops (`//host/…`, a URL with credentials); that difference predates video blocks, and only a video caption takes the public pages' rule here.

**The bytes, and who may read them.** In the app the bytes come through `/api/file`, as the image widgets' and the image blocks' do, so they serve by the signed-in reader's permission: a reader sees any video they may read, a private one included. On `/p/` the bytes come from `/p/files/<type>/<path>` as `video/mp4`, the route answering byte ranges so a visitor can seek, and the page's content security policy admits same-origin media (`media-src 'self'`). The fence does not publish the file: the route authorizes the file row as guest at fetch time, so a private MP4 is a player on a public page and a 404 at fetch — the author makes the file row guest-readable, as for an image.

**An author's recipe.** Upload the MP4 in **Files** (nothing restricts an upload by type) and give the file row the `public` role when the video is to play on a public page. Click the **MD** copy icon and paste the path into the fence. Encode H.264 with AAC and put the moov atom first (`ffmpeg`'s `-movflags +faststart`), so a browser can start before it holds the whole file; nothing transcodes — the extension is the only fact on the wire, and an `.mp4` that is not H.264 with AAC is a player that will not play.

**The walkers.** A video block's caption, never its path, is what the plain-text walkers read — the page's meta description and the feed's description — and the feed's `content:encoded` carries the `<video>`. A video block is never the preview image (`og:image` and the JSON-LD `image`). The one-line list-cell preview still shows the block's raw lines, as it shows an image block's.

### Markdown inline icons

An inline Markdown image written **with company** — text, a second image, a link beside it — renders as an **icon**: a fixed square, about the text's height, sitting on the middle of its line instead of the baseline. An image **alone** in its container keeps its natural size, as before. There is no new spelling and nothing to write in the Markdown: the size is one fixed size, and neither renderer reads the image's title or its pixel dimensions. This is how the blog's contact call to action is written — an envelope icon in front of a link — without a stray 50×50 glyph on the baseline.

````markdown
[![Email icon](/p/files/images/email-icon-2.png) Let's talk about your application.](mailto:hi@example.com)

![The home page](/p/files/images/home-demo.png)

[![The home page](/p/files/images/home-demo.png)](https://demo.example)
````

The first is an icon: its paragraph holds the link's text. The next two are pictures, at their natural size, as before.

**The rule.** The container is the paragraph, the heading, the tight list item, or the table cell the image sits in — not the line it sits on. Each renderer decides once per container, by the same three steps on the container's inline content: whitespace counts as nothing; an image counts as one picture; a link, emphasis, and strong are looked through at their own content; anything else is company. One picture and no company: that image is a picture. Otherwise every image in the container is an icon.

- **A picture**: the container's whole content is one image and nothing else that shows — whitespace and the image itself, under any nesting of links, emphasis, and strong. Alone in its paragraph with or without a link, a title, or padding spaces; alone in a heading, a tight or loose list item, a block quote, or a table cell.
- **An icon**: any other image in a container — with text anywhere in that container, before or after it, on its line or on another line of the paragraph, across a soft or a hard line break; with a second image; beside a link, inline code, an autolink, an entity, or raw HTML; under strikethrough; or inside link brackets the renderer prints (a reference link that does not resolve).
- **Each container decides for itself**: an image alone on its own line inside a paragraph that has text is an icon. A loose list item's paragraphs are each a container, and so are a block quote's. A second image makes both icons.

**Whitespace** is exactly five characters: space, tab, newline, carriage return, and form feed. A non-breaking space and every other character is company on both surfaces. In the app the parser has already decoded a character reference, so `&#32;` after an alone picture is a space. On `/p/` an entity is a node of its own, so there a character reference counts as whitespace exactly when it is one for those five — `&#32;`, `&#9;`, `&#10;`, `&#12;`, `&#13;`, their hex spellings, leading zeros allowed, and `&Tab;` and `&NewLine;` — and `&nbsp;` is company, as the app's decoded non-breaking space is.

**The rendering.** An icon is the ordinary `<img>` with the class `md-icon`, and each surface's stylesheet sizes the class: a square of `1.5em` — 24px at the 16px body text — with `object-fit: contain`, so a picture that is not square keeps its proportions, and `vertical-align: middle`. In em, so an icon tracks its text: as large as a heading it sits in, proportionally smaller in smaller print. A picture carries no class. To show a picture at size, put it alone in its paragraph or in an [image block](#markdown-image-blocks); an image written mid-sentence is an icon, whatever its pixel size, because neither renderer knows them. A feed reader, or anything else that takes the HTML without the stylesheet, shows an icon at its natural size, as it shows every inline image.

**Where the two parsers part.** The app parses with CommonMark (micromark) and `/p/` with 3bmd, and two places where they already read a body differently show here. Each surface keeps its own reading, as it does for every block.

- A body whose lines end with a carriage return alone is one paragraph to 3bmd, so every picture in it is an icon on `/p/`; in the app each picture is alone in its own paragraph.
- A thematic break directly followed by the picture's line: micromark ends the break at its own line, so the picture has a paragraph of its own; 3bmd reads the two lines as one paragraph, so the picture is an icon on `/p/`. A blank line after the break makes it a picture on both.

### Foreign keys (`:target`)

```lisp
:user
(:type :text
  :autofill :user
  :force-sql-name "image_user"
  :ui (:label "Owner" :widget :textbox :read-only t)
  :target :users
  :source (:view :main :table :users :column :name :agg :first)
  :source-all (:view :users :table :users :column :name :agg :list)
  :column t :not-null t)
```

- SQL type becomes `uuid` with `references <target>(id) on delete cascade`; a field that declares `:on-delete :set-null` gets `on delete set null` instead — deleting the target row keeps this row and writes NULL into the column (the built-in `:usage` actor reference; a reminder that outlives its item). The default cascade deletes this row with its target.
- **A row a cascade deletes takes its resources row with it.** Every ordinary row owns a `resources` row through its `id` (`references resources(id) on delete cascade`), and the `dui_delete_row_resource` trigger — an `AFTER DELETE` row trigger that `create-tables` installs on every such table, new and standing — deletes that resource in the same statement, and the resource's cascade takes the row's role links. It fires whatever removed the row: `be-delete`'s `:auto` arm, a custom `:delete` function (`:users`), a usage purge, direct SQL. So deleting a parent leaves no orphan behind its notes and plans. DELETE only: `DROP TABLE` and `TRUNCATE` fire no row triggers (`reset-tables` deletes row resources before its drops for that reason), and `SET NULL` deletes no row, so the survivor keeps its resource. Orphans older than the trigger are not swept by it. Installation, repair and the per-database check: `docs/migration.md` → Row-resource delete triggers.
- **A row a cascade deletes takes its stored file with it, for a delete made through `be-delete`.** The trigger above works inside the database and cannot reach the file system, so `be-delete` does that half itself. Before its delete it collects the stored paths of the rows the cascade will take: the compiled cascade foreign keys are walked breadth first from the record asked for, by type and id and with no permission filter (the one authorization decision is the caller's, on that record) — every `on delete cascade` column onto an fs-backed tree leaf, and through plain rows, directory rows and other file rows to one. `on delete set null` keeps its row and is not walked; an M2M link is not an edge; from a type no such edge leaves, no descendant query runs at all. After the database has removed the rows — and before `:post-delete` runs — each collected file is removed, only when no surviving row of any leaf stored under the same tree still names its path. Each entry of a directory's recursive listing is a root of its own, so a file outside the directory that points at one inside it goes too. Only leaf files: a directory row a cascade takes never takes its folder, which may hold files of rows that still stand. Only `be-delete` — the `:delete :auto` arm and a custom `:delete` function alike: rows removed by raw SQL, `reset-tables` or a snapshot restore keep their files, as does a crash between the delete and the removal, and nothing sweeps, because `/api/upload` stores bytes at their final path before any row exists. Failures split at the delete: a collection that fails signals before anything is deleted; a file that cannot be removed afterwards is logged with its row and path and left, and never fails a delete that has happened.
- Target type must have exactly one `:identity t` field
- UI typically shows the identity display value (often `:name`), not the UUID
- `:autofill :user` fills the current username on insert
- **`:not-null` is optional**: the compiler respects the author's `:not-null` setting on `:target` fields. Set `:not-null t` for a required FK (the common case); omit it (or `:not-null nil`) for a nullable / optional FK reference. When `:not-null` is absent, the generated DDL omits `NOT NULL`, and the backend accepts `nil` / `:null` values on insert and update (writing SQL `NULL`). Validation (`v-type`, `value-type-p`) also passes `nil` for nullable fields without complaint.
- For "zero or more" references, use an M2M list field (`:type :list` + `:join-table`); the join table can be empty, so the relationship is naturally optional.
- `:sortable t` sorts the list by the target's display column through the FK join — Model Bank's `:models` Owner header — not by the stored UUID. The target must be in the type's `:main` view `:tables` and the display column must resolve on the target (full rule in the `:sortable` row); NULL references sort last ascending, first descending.
- **A display column that is a `:timestamp`** (the target's `:created-at`, or one of its own timestamp fields) is converted at the REST edge like any timestamp: its cell, its palette and the values matched against it are read and rendered in the caller's zone, so a picked option still resolves. A wire string carries whole seconds, so such a reference resolves only against a column whose values stand on exact seconds — a `created_at` carrying microseconds from `now()` does not resolve in any zone (`docs/rest.md` → Timestamps and the caller's time zone).

### Identity fields

`:identity t` marks natural-key participants. It also rides the wire: every form field entry the API serves (list-form, add-form, update-form, view-form) carries `identity` — `true` on declared identity fields, `false` on every other field — and the frontend uses it as its first rung when naming a row (delete confirmations, failure banners); see `docs/rest.md` → `GET /api/list`. Beside it rides `timestamp`, the second unconditional per-field boolean — `true` where the field's value is a timestamp cell, `false` on every other field — emitted as an explicit `:true` / `:false` and deliberately not a registered JSON boolean key, since the registry matches every plist by key at any depth and would reach record data (an empty list under a field named `timestamp` would read `false` instead of `[]`); it tells the frontend which values to render in the user's Timestamp Format where they are only read. Backend behavior depends on **how the type is used**:

| Use | Multiple `:identity t` fields? | Mechanism |
|-----|--------------------------------|-----------|
| Uniqueness / write-through search | **Yes**: all identity columns form one composite unique index `ix_<table>_identity` | `create-table-sql`, `search-sql`, `identity-keys` |
| Type is a **`:target`** of an FK | **No**: exactly one identity field | `valid-target` (compile error otherwise) |
| Type is the other side of an **M2M** list | **No**: join insert/update resolves checkbox values via `identity-field` → single key, then `list-ids` | `insert-join-table-rows`, `update-join-tables` |

One narrow storage-edge exception to the `:target` rule: a **pre-rename `:reference` field declared on the internal joiner type** (the `(:reference (:target …))` idiom, before `compile-fields` renames it) may target a type with **zero** author-declared identity fields — the joiner row stores bare UUIDs and no display resolution ever runs on that edge. A field merely *named* `:reference` on an ordinary type does not qualify, a joiner `:reference` to a multi-identity target still fails, and an ordinary `:target` to a zero-identity type is still a compile error. The blog's `:post-tags` joiner (references to zero-identity `:comments` and identity-carrying `:tags`) is the canonical case. This is not a display path onto comments: `fe-fields` is unchanged, and a later ordinary `:target` to a zero-identity type remains illegal.

Separately, a **join-table list field whose `:source :table` other side has zero identity fields is a compile error** at the `compile-field` join-table validation point:

```text
Join-table list field :COMMENTS on :TAGS requires an identity field on other side :COMMENTS; got zero identity fields
```

Without the guard, `identity-field` returns nil and the existing `list-ids` / `be-value-id` validation fails at runtime as "Invalid field key NIL". This is not a generalized M2M zero-identity list-value contract: `insert-join-table-rows` and `unknown-values` retain their `identity-field` calls, no source-column write-resolution change exists, and no zero-identity round trip is promised.

**Composite identity is real** (Model Bank `:ratings` uses `:book` + `:user` both `:identity t`). That works because ratings are matched by write-through search, not by a single display string in a checkbox list.

**Referenced types need a scalar display identity.** If authors (or any type) appear in another type's `:type :list` / `:join-table` field or as a `:target`, they must have **exactly one** `:identity t` field. That field's values are what the UI sends and what the backend looks up.

**Do not** mark only `:last-name` (or any non-unique part of a name) as identity when the type is M2M-referenced: the unique index is then on that column alone, so two "Cameron" rows collide (`23505` on `ix_rt_<type>_identity`), and the checkbox list cannot distinguish them.

**Workaround for structured names (first / middle / last):**

1. **Single full-name field:** one full-name field as the sole identity (e.g. `:name` = "Donald Roy Cameron"). Optionally keep first/middle/last as ordinary non-identity columns if you still want them on the form.
2. **Composed identity field (preferred for structured names):** keep the parts as ordinary fields and add a stored identity field whose value is composed server-side via `:compose`. The compiler synthesizes `:compose-string` lifecycle hooks for `:pre-create` and `:pre-update` that build the composed value before validation and write:

   ```lisp
   :first-name (:type :text ...)
   :middle-name (:type :text ...)
   :last-name (:type :text ...)
   :full-name (:type :text :identity t :unique t :not-null t
                :compose ":first-name :middle-name :last-name"
                :ui (:label "Full Name" :widget :textbox :read-only t)
                ...)
   ```

   See [`:compose`](#compose) below for the format language and constraints.
3. **Not supported yet:** multi-column reference lookup (composite identity as the M2M/FK display protocol).

**Rule of thumb:** if another type's list or select must point at this type, give it one unique identity string. Use composite identity only for types that are write-through targets (or otherwise searched by full identity key sets), not for checkbox-list labels.

---

## `:compose`

The `:compose` field attribute is sugar for the `:compose-string` lifecycle hook. It lets the compiler build a stored field value from other fields on the same type, most commonly to create a single composed identity string from structured parts (e.g. full name from first / middle / last).

### Format

```lisp
:full-name (:type :text :identity t :unique t :not-null t
             :compose ":first-name :middle-name :last-name"
             :ui (:label "Full Name" :widget :textbox :read-only t)
             :source (:view :main :column :full-name :agg :first)
             :column t)
```

The `:compose` value is a **template string** using the same format language as `:compose-string`:

- Placeholders are bare keyword tokens: `:first-name`, `:last-name`, etc.
- Each placeholder is replaced by the string value of that field in the record's data.
- Missing, `nil`, or `:null` placeholders become empty string.
- Whitespace is collapsed (runs of spaces → single space) and trimmed.

### What the compiler does

For each field with `:compose`, the compiler synthesizes `:compose-string` forms and appends them to the type's `:pre-create` and `:pre-update` hook lists **after** any author-declared hooks. The composed value is therefore available to validation and written to the database like any field value.

### Constraints

- **Placeholders must name existing fields** on the type (compile-time error).
- **The `:into` target is the field itself**; no separate `:into` needed.
- **Self-reference is a compile error**: a field's `:compose` template may not reference itself.
- **Duplicate is a compile error**: if a field has `:compose` *and* the same field is targeted by a manual `:compose-string` hook (via `:pre-create` or `:pre-update`), compilation fails.

### Type-level `:compose-string` (alternative)

For cases needing more control (e.g. composing into a field from a different hook, or conditional logic alongside composition), use the `:compose-string` lifecycle hook directly on `:pre-create` / `:pre-update`:

```lisp
:pre-create (:compose-string
              :format ":first-name :middle-name :last-name"
              :into :full-name)
```

See `docs/hook-registry.md` → Registered Lifecycle Hooks for the full `:compose-string` contract.

### Form guidance

- **`:add-form`:** omit the composed field. The server builds it from the parts; showing it is redundant and it has no value until save.
- **`:update-form`:** include the composed field with `:read-only t` so users can see the derived value but not edit it directly (editing would be overwritten on the next save).

---

## Forms

```lisp
:list-form   (:fields t)
:add-form    (:fields (:name :description :model))
:update-form (:fields t)
:view-form   (:fields (:title :body))
```

Keys under each form: `:fields` selects fields; `:hide-list` suppresses the list; `:children` declares the embedded child region (`:view-form` only — below). The closed set is (`:fields`, `:hide-list`, `:children`); any other key is a compile error. `:default-sort` may ride `:list-form` (the tab spelling) and is validated there by `valid-default-sort`; on the other forms it is a compile error:

| Value | Meaning |
|-------|---------|
| `t` | all eligible fields |
| list of keywords | explicit set; `:id` is always prepended by `form-field-keys` |
| absent / nil | no form |

`:hide-list t` (sibling of `:fields`, legal on `:view-form` / `:update-form` / `:add-form` only — compile error on `:list-form`, even as an explicit nil) suppresses the list table, the pagination, and the record count while that form is open: the public reader of a post has no business seeing the table, and half-hidden chrome would look broken. Omitted means show (the writing-aid default keeps the table under an open form — the shape of an ISBN, a date, the last post is guidance). The key is per form, not per type, and not view-only: view and edit of the same type can disagree (an author adding a post may want the last one underneath — forbidding the key on add/update would make a focused editor unspellable), and an explicit `:hide-list nil` is a legal show that survives the wire. The tab with no form open still shows the list — that is what keeps a `:posts` type a list type rather than a page type. A page type does not use it; it has no list. A declaration on a type whose form never opens is inert and legal.

### Eligibility (`fe-fields`)

A field is emitted when:

1. the form includes it (`t` or explicit list; non-base `:roles` always eligible when shown on `:add-form` / `:update-form` — never `:list-form`, never `:view-form`)
2. it has `:ui :widget` (or is injected roles)
3. widget is not `:hidden`
4. not (`:list-form` and `:type :file`)
5. not (`:list-form`, `:add-form`, or `:view-form` and `:type :button`)

Buttons appear on the **update form only** (an explicit `:button` in a view-form field list is compile-legal, v1 unused — the wire excludes it).

If an explicit `:update-form` lists a button field, the compiler auto-appends the companion `:<button>-status` field (`augment-update-form`). A view form gets no auto-append; under `:fields t` the status companions land in the view form (accepted feature — a read surface showing a deploy outcome is desirable), and a view form that wants one names it.

Emitted field meta includes `:default`, `:path`, `:table`, and the full `:ui` plist.

### `:view-form` specifics

Absent `:view-form` means **no view surface** — the frontend row click opens a record only when the `/api/list` payload carries `view-form`; the View form's Edit button renders only when the fetched record's `update` flag is true (row-level — a creator can edit rows their role sits on without type-level update); there is no fallback to `update-form` or `list-form` (same uniformity as absent `:add-form` meaning no Add surface). Payload presence ⇔ declaration: `fe-fields` emits `:view-form` only for types that declare it, so an undeclared type's payload stays byte-identical. In the app the edit form's **Update** button lands on that view form: a successful update reopens the record by id in view mode — the saved values, the Edit button, a declared `:children` region — with the list refreshed behind it. On a type with no `:view-form` an update closes to the list, as every update did before; the Add form's Submit closes to the list whatever the type declares. Rollup types must not declare it (compile error; only `:list-form` is legal there). A view form may declare `:hide-list t` so a reader opening a record does not see the table; the list returns on close.

### `:update-form` specifics

The Edit form is the form whose heading reads "Edit <type>", reached from the View form's Edit button, an edit permalink (a pasted link, Back and Forward), the settings auto-open of an update-capable `:user-setting` type, and the reopen after a `:button` is pressed. Each open puts the text cursor in the form's **first field that takes typing**, with the caret at the end of the existing text so typing appends: the first text input or `<textarea>` in form order — a `:textbox`, a `:heading` (a text input on Add and Edit), a password box, the filename box of a `:file-path` or `:path t` `:image`, a picker's search box, or a `:textarea`, `:markdown` or `:code` — among fields that are enabled. Fields that cannot take a caret are skipped, not chosen: read-only fields (plain text, no control), `:checkbox`, `:select`, the radio and checkbox rows of `:search-select` and `:checkbox-list`, `:file`, `:stars` and `:button`. A checkbox takes no letters but Space toggles it, and letters type-ahead into a select, so the cursor never starts on one: on the built-in `:settings` form it lands in Real Name, past the read-only Login and the Dark Mode checkbox, and on `:styling` in the Value textarea, past the Slot select. A form with no text-entry field opens with no focus move, as before. Form order is the type's field declaration order, so an author chooses the first field by field order. Enter in a single-line field does nothing: the form has no submit button and never submits natively — Update and Submit are `type="button"` and every write goes through the API — and it cancels the browser's implicit submission, which would otherwise navigate the page away from an unsaved edit on a form holding exactly one single-line input. The Add form gets no cursor move, and it is the same `<form>`, so it carries the same guard: Enter in a single-line field does nothing there either.

### Embedded child region (`:children`, view-form only)

```lisp
:posts (:table t ...
  :view-form (:fields (:title :body)
              :hide-list t
              :children ((:type :comments
                          :via :post
                          :sort (:created-at :asc)))))
```

`:children` embeds one child region in the parent's reading form (the blog comments-under-post surface). Legal **only on `:view-form`** — the same key on `:add-form` / `:list-form` / `:update-form` is a compile error even as an explicit nil, and a type-level `:children` (with no `:view-form`) is the missing-`:view-form` compile error. The value is a list of **exactly one** region spec plist; zero, two, an atom, a dotted list, or a non-plist spec are compile errors. `:hide-list t` is a required companion on the same `:view-form` (an explicit `:hide-list nil` is the same error — key membership, not truthiness).

Spec alphabet (v1): `:type` (required, the child type), `:via` (required, the child's FK field), `:sort` (optional, the request-sort shape — `(:field)` or `(:field :asc|:desc)`; an omitted direction is legal, a present nil direction is a compile error for `:children :sort` and type-level `:default-sort` alike). `:sort` validates against the **compiled** child in a post-stage-1 cross-type pass (`validate-model` → `stage-1` → `valid-children`, which returns the compiled model), because stage-1 compiles each type against the raw model and a child's injected `:sortable t` on `:created-at` is not visible during the parent's own compile. The omitted default is `(:created-at :asc)` and is deliberately **not** validated in that pass (injected timestamps are sortable on every legal type; a present `:sort` naming another field is what the shared `valid-sort-declaration` checks).

Parent/child surface contract (compile checks, not doc hopes — `valid-children-region-surface`): both sides need a declared non-nil `:list-form` (the parent's because `App.tsx` returns its no-data shell without one; the child's because it is both the tab the escape hatch opens and the collapsed-row column set the region renders — the app's region columns honor the child's `:list-form :fields`, the public page region renders through the child's `:view-form`), truthy `:display` and non-internal compiled defs (the model-side half of `be-types`' visibility gate; per-user RBAC `allowed` remains runtime), and a compiled category of `:user` or `:system` on the parent and `:user` on the child (per `compute-category`: explicit `:category` wins, `:user-setting` → `:settings`, `:built-in` → `:system`, everything else `:user`); a `:built-in` parent is rejected whatever its category. A region may therefore sit on an Admin-strip content type — the blog's `:pages` carries its notes region there — but its child is always a Home-strip type, a settings type is neither side, and a `:page t` type never hosts a region. The child additionally needs declared non-nil `:view-form` and `:add-form` (`fe-fields` emits only declared forms; the region renderer has no update-form fallback). `:via` names a singular `:target` field on the **compiled** child whose target is the declaring parent, with no `:join-table` — anything else is a compile error, and a stray **type-level** `:via` (which survives compilation) is rejected. `:children` is not legal on tree / fs-backed types: the tree vocabulary uses `:parent-type` and must never grow a `:children` key (a compile check, not a doc line). At runtime the region's two hops — the footer "All N <child> »" link and each expanded row's "Open »" permalink — render only when the child type is in the viewer's `/api/types`: a `:visible-only-to` child, or one whose type resource the viewer cannot read, keeps its rows in the region and loses both hops.

Wire: the spec rides `be-rec`'s `:view-form` payload beside `:fields` (never `rec`, never `list-result`, never `fe-fields`), triple-guarded — inside the record guard, only for `:view-form`, only when the type declares `:children`. `:type` / `:via` go out as downcased strings and `:sort` as a two-element string pair (an omitted or direction-less sort normalizes to `("created-at" "asc")`); `plist-to-json` emits:

```json
"children":[{"type":"comments","via":"post","sort":["created-at","asc"]}]
```

The string pair — never a sort plist, which would serialize as `{"field":"dir"}` (the `json-sort-echo` trap) — is what 03's region fetch builds its `fk-eq` tuple and request sort from. The compiled def keeps the author spec verbatim (omitted `:sort` stays omitted); normalization happens at attach time only. Between 02 and 03 the key is inert by design: nothing consumes it until the region renderer lands.

Panel widgets: the region's Add/Reply panel renders every widget `fe-fields` can emit on an add-form with the main Add form's markup and semantics — `select`, `search-select`, `checkbox`, `checkbox-list`, `code`, `file` + `file-path` or `:path t` `:image` (the two-phase upload: `POST /api/upload` for a `file-token`, then `POST /api/insert` carrying it, with a live local preview on `:image`), `password-new` with its confirm box, `password-read`, beside the original `hidden`, read-only, `markdown` / `textarea`, `stars`, `date-time`, and `textbox`. That is the panel's **widget** alphabet — a different alphabet from the region **spec** alphabet above (`:type` / `:via` / `:sort`), which it does not change.

---

## Join tables (M2M)

Virtual list field on the owning type:

```lisp
:tags
(:type :list
  :ui (:label "Tags" :widget :checkbox-list)
  :validations (:join-items-exist)
  :source (:view :main :table :tags :column :name :agg :distinct)
  :source-all (:view :tags :table :tags :column :name :agg :list)
  :join-table :todo-tags)
```

On `:type :list` + `:join-table`:

- Row-display `:source :agg` must be `:distinct` (omit `:agg` and the compiler fills `:distinct`)
- `:source (... :agg :list)` is a compile error
- `:source-all` stays `:agg :list` (dedicated single-table view; no fan-out)
- Other `:agg` values on that `:source` are compile errors
- This is set semantics, not a multi-chain special case. Write `:distinct` even on a one-joiner view (todos tags) so a later second arm does not duplicate values
- Chip-to-record navigation (see `:checkbox-list` above) looks each chip's displayed value up in the `:source :column` column itself — like with like — so declare the target's single, unique-indexed identity column there: a non-identity display column still navigates exactly while its values are unique, but a duplicated value is non-navigable (no arrow — `be-id`'s more-than-one-match), never a wrong link

Joiner type:

```lisp
:todo-tags
(:table t :is-joiner t :internal t
  :fields
  (:reference (:target :todos)
    :reference (:target :tags)))
```

- Each `:reference` is rewritten to `:<singular-target>-id` (e.g. `:todo-id`, `:tag-id`)
- Joiners are internal: no public insert/update/delete SQL, hidden from type selector
- Author `:internal t` on joiners is conventional but redundant (`:is-joiner` defaults internal)
- A type may have multiple M2M joiners (e.g. chores has both `:chore-tags` and `:chore-users`). Each joiner's insert/update/delete SQL is isolated to its own two FK columns. List field keys need not match the target type key; `:source :table` identifies the other side (e.g. `:completed-by` → `:users`).

### M2M row-display is `:distinct` (fan-out duplicate guard)

The compiler enforces the rule above: on any `:type :list` field backed by a `:join-table`, the row-display `:source :agg` must be `:distinct` (`:list` or any other value is a compile error; an omitted `:agg` is injected as `:distinct`).

Why the rule exists: when a type's `:main` view includes **two or more one-to-many arms** (e.g. `:chores` joins both `chore-tags` → `tags` and `chore-users` → `users`; or `:books` joins authors plus ratings), the flat LEFT JOIN view SQL produces the **cross product** of the arms: a chore with 3 tags and 2 completers yields 3 × 2 = 6 rows, where every tag value appears twice and every user value appears three times.

`:agg :list` collects every non-null value from those rows, so the duplicates become visible in list cells and edit forms: a single completer renders as `("amanda" "amanda")` as soon as the chore has 2 tags. With only one arm in the view (e.g. todos: tags only) `:list` would show each value once; the bug is invisible until a second arm is added — which is why the rule is unconditional, not "two or more arms".

The stored data is not duplicated. Segmented hydration avoids sibling products, but the flat fallback still produces them. The set contract is unconditional, independent of the plan selected. `:source-all` stays `:agg :list`; it reads a dedicated single-table view, so it has no fan-out to dedupe.

```lisp
;; chores: main view joins chore-tags AND chore-users arms
:completed-by
(:type :list
  ...
  :source (:view :main :table :users :column :name :agg :distinct)
  :source-all (:view :users :table :users :column :name :agg :list)
  :join-table :chore-users)
```

Cousin (not covered by the rule): 1:N list fields **without** `:join-table` (Model Bank `:images`, FK-based) can still fan out when the view has another arm; authors should use `:agg :distinct` there too.

Related trap, **not** fixed by `:distinct`: numeric aggs (`:avg` / `:sum` / `:count`) over a sibling arm can still double-count the cross product (a book's average rating counts each rating once per author). That is a separate backlog item; do not treat `:distinct` on list fields as fixing it.

### Bidirectional M2M (list fields on both ends)

Both ends of a joiner may have `:type :list` fields. The backend breaks the `allowed-values` ↔ `be-list` recursion by skipping nested allowed-values computation when fetching column values in service of building options (`:skip-allowed-values t` on the inner `be-list-column` call — the fallback palette path; the simple-target fast path never enters `be-list` at all, so the flag describes the fallback only).

**Pattern** (both sides share one joiner):

| Side | `:type :list` + `:join-table`? | Main view joins through joiner? |
|------|--------------------------------|----------------------------------|
| Either end (e.g. `:books`) | Yes | Yes: `(:books :joiner :authors)` |
| Other end (e.g. `:authors`) | Yes | Yes: `(:authors :joiner :books)` |
| Joiner | n/a | `:is-joiner t` + two `:reference`s |

Each side needs:
- A `:type :list` field with `:join-table` pointing at the shared joiner
- `:source` joining through the joiner in the main view for row display
- `:source-all` pointing at a named view on the other type for options
- A named view (e.g. `:authors (:tables (:authors))`) for `:source-all`

Example (abbreviated):

```lisp
:books
(:table t
  :views (:main (:tables (:books :book-authors :authors))
           :authors (:tables (:authors)))
  :fields
  (:title (:type :text :identity t ...)
    :authors (:type :list
      :source (:view :main :table :authors :column :name :agg :distinct)
      :source-all (:view :authors :table :authors
                   :column :name :agg :list)
      :join-table :book-authors))
  ...)

:authors
(:table t
  :views (:main (:tables (:authors :book-authors :books))
           :books (:tables (:books)))
  :fields
  (:name (:type :text :identity t ...)
    :books (:type :list
      :source (:view :main :table :books :column :title :agg :distinct)
      :source-all (:view :books :table :books
                   :column :title :agg :list)
      :join-table :book-authors))
  ...)

:book-authors
(:table t :is-joiner t :internal t
  :fields
  (:reference (:target :books)
    :reference (:target :authors)))
```

Both ends share **one** joiner type; do not invent a second joiner for the reverse direction.

Unidirectional M2M (list field on one end only) continues to work as before. Base model follows that pattern: users have `:roles`, roles have `:permissions`; not users↔roles both as list fields.

### M2M value resolution

Checkbox-list values are the related type's **single identity field** values (strings). On insert/update, the backend maps those strings to UUIDs with `list-ids` + `identity-field`. The list field's `:source` / `:source-all` `:column` should be that identity field (commonly `:name`).

If the identity column is not unique in practice (e.g. last name only), join rows attach to the wrong row or inserts fail the identity unique index.

A related type's single identity field may itself be a `:timestamp` (such a model compiles; only rollup fields reject `:identity`). The list's cell, its palette and its `:has-all` operands are then read and rendered in the caller's time zone, and a list posted back is converted element by element before the write path resolves it, so a picked option still attaches. One caveat is the backend's, not the zone's: an update of the owner re-reads the record's list, and where the backend hands that list back as raw numbers rather than UTC strings the posted strings and the record's values never match — once such a list holds an element its owner row can no longer be updated (`docs/rest.md` → Timestamps and the caller's time zone, join-table lists). A list displaying some other timestamp than the identity field has no save round trip in any zone: the write path resolves posted values through the identity field alone.

---

## Write-through

Write-through lets a field on type A upsert a related row on type B when A is inserted or updated. Used by Model Bank ratings.

```lisp
:rating
(:type :integer
  :ui (:label "My Rating" :widget :stars)
  :validations ((:in-range :min 1 :max 5))
  :source (:view :main :table :ratings :column :rating
           :scope :user :agg :first)
  :write-to (:table :ratings
              :model :this
              :user  :user
              :rating :value))
```

### `:write-to` structure

| Key | Meaning |
|-----|---------|
| `:table` | target type (existing, non-internal) |
| other keys | field names on the **target** type |
| values | `:this` (primary record UUID) \| `:user` (current user UUID) \| `:value` (this field's value) |

Rules (`write-to` in `model.lisp`):

- a `:value` tag is required (the payload); with more than one, the first silently wins — write exactly one
- every `:identity t` field on the target must appear as a key
- compile-time validated

### Ratings pattern (my rating + average)

A plain integer `:rating` column on the parent type only stores one value per row, not per-user ratings and not an average. For multi-user ratings, follow Model Bank:

1. **Separate `:ratings` type** with composite identity (e.g. `:book` + `:user`, or `:model` + `:user`), each a `:target` FK, plus a `:rating` integer column. Include those types in views as needed.
2. **On the parent type (e.g. `:books`):**
   - **My Rating**: virtual/write-through field; `:source` from ratings with `:scope :user` and `:agg :first`; `:write-to` upserts the ratings row (`:book :this`, `:user :user`, `:rating :value`). UI label "My Rating", `:widget :stars`, `:validations ((:in-range :min 1 :max 5))`.
   - **Average (label "Rating")**: read-only `:type :real`, `:source` from ratings with `:agg :avg`, `:widget :stars :read-only t`, optional `:precision 1`. No `:write-to`, no `:column` required on the parent.
3. **Parent main view** must join the ratings table (and any M2M tables), e.g. `(:main (:tables (:books :book-authors :authors :ratings)))`.
4. **Forms:**
   - list: average only (not my-rating), e.g. `(:fields (:title :isbn :description :average-rating :authors))`
   - add: my-rating, not average: `(:fields (:title :isbn :description :rating :authors))`
   - update: both; `(:fields t)` is fine

Write-through target identity keys in `:write-to` must match the ratings type field names (`:book` / `:user` / `:rating`, not hard-coded `:model` unless the type uses `:model`).

See `models/modelbank.lisp` for the canonical example.

### Runtime (`execute-write-to`)

1. Primary insert/update **commits first**
2. Expand tags → `search-sql` on target identities
3. Update if found, else insert resource + row
4. A newly inserted related row **inherits the source record's role set** (plus `admin` and the creator's exclusive role), so its visibility matches what it was derived from (a rating inherits the rated model's visibility) with no author declaration
5. Best-effort `handler-case`; errors are logged, not rolled back

**MVP:** not transactional with the primary write. Clear-to-NULL and other edge cases are still open (see AGENT.md).

---

## Buttons and action hooks

```lisp
:deploy
(:type :button
  :ui (:label "Deploy Model" :widget :button)
  :action (:deploy-model :field :model))
```

| Requirement | Detail |
|-------------|--------|
| `:type :button` | no storage column |
| `:action` | single registry form (keyword or `(:name …params)`); **only** valid on buttons |
| `:ui :widget` | must be `:button` |

### Status field (compiler-synthesized)

For button field `F`, compiler injects `:F-status` if absent (else compile error):

| Property | Value |
|----------|-------|
| `:type` | `:text` |
| `:column` | `t` |
| `:default` | `"idle"` |
| `:not-null` | `t` |
| `:ui` | `(:label "<ButtonLabel> Status" :widget :textbox :read-only t)` |
| `:source` | `(:view :main :column :F-status :agg :first)` |

Status writes go through `be-set-field-value` only.

### Status protocol

| Status | Who sets | Terminal? |
|--------|----------|-----------|
| `idle` | column default | yes |
| `running` | `be-action` before hooks | no |
| `complete` | framework (sync) or worker via `set-status` | yes |
| `failed: <reason>` | framework (sync error) or worker | yes |

- **In-progress guard:** refuse to start if status is exactly `"running"`
- **State gate (`:ui :enabled-when`):** refuse to start when the gate fails against the current record (see [`:ui` subkeys](#ui-subkeys)); checked before `"running"` is stamped. The canonical gate — `((<button>-status :ne "complete"))` — disables only after a successful run, keeping `"failed: …"` re-runnable
- **Sync hooks:** framework sets `complete` / `failed: …`
- **Async hooks** (result includes `:async t`): worker must call `set-status`; process restart can leave `running` forever (no job queue in MVP)

### Placement and permissions

- Update form only
- Permission: record-level `update` access, same as `be-update` (the row's own resource; base types degenerate to the type resource, except a base `:user-setting` row, which only its own user and admin-role holders may act on)
- REST: `POST /api/actions` with `{"type", "id", "field"}`

Full contract and registered actions: `docs/hook-registry.md`.

---

## Tree and filesystem-backed types

```lisp
:directories
(:table t :create :auto :update :auto :delete :auto :display t
  :tree t :is-leaf nil :parent-type :directories :fs-backed t
  :type-roles ("directories-user" "public")
  :fields
  (:name
    (:type :text :identity t :path t
      :ui (:label "Directory" :widget :textbox)
      :validations (:required)
      :source (:view :main :column :name :agg :first)
      :column t :not-null t :unique t))
  ...)

:files
(:table t ...
  :tree t :is-leaf t :parent-type :directories :fs-backed t
  :fields
  (:name (... :path t ...)
   :file (:type :file
           :ui (:label "Select File" :widget :file)
           :validations (:required)))
  ...)
```

Constraints (`validate-tree`):

- `:is-leaf`, `:parent-type`, `:fs-backed` each require `:tree t`
- `:tree t` requires `:parent-type` naming an existing non-base type
- at most one `:path t` field per type (`mark-path-field`); if omitted, compiler picks `:name` or the sole user text field

Behavior:

- `add-root-fs-resources` inserts logical `"/"` for non-leaf tree types, with that type's `:type-roles` (plus `admin` and `admin:exclusive`)
- **Root is public; a private root is rare.** For the general case, put `"public"` in the directory type's `:type-roles`. Root is then born carrying it, and an insert can name it because the parent already has it (`valid-new-directory` refuses a role the parent lacks); the Add form lists it unticked on every new folder. A logo, a public page's image, and a guest-readable file all need a folder that carries `public`: the upload check refuses a tick of `public` on a file whose parent folder lacks it (`upload-requested-roles`, `docs/rest.md` → `POST /api/upload`). The folder does not grant the role — the file row is guest-readable only when its own insert names `public` — but without `public` on the folder that tick cannot land. Every folder the form creates is private until the user ticks `public`, so a guest-capable folder is the opt-in under a public root: tick it before creating the folder, or edit it on. A file stored in a private folder cannot be made guest-readable. Omit `"public"` only for the rare files-like type whose root itself must stay private. Parts, the file server, and SceneBook are that shape; Books and Model Bank are the general one (`("directories-user" "public")`).
- insert validates/stores directories; delete is recursive (FS + resources)
- a file row that a foreign-key cascade deletes loses its stored file too, for a delete made through `be-delete` — collected before the delete along the compiled cascade foreign keys, removed after it, and only when no surviving row of any leaf under the tree still names the path; a directory row a cascade takes never takes its folder (ordering, failure policy and limits: [Foreign keys (`:target`)](#foreign-keys-target))
- path values: directories end with `/`; leaves must not
- path fields are immutable after create — `be-update` rejects any change to a `:path` field's value with a validation error (directory moves are not supported; rename desynchronizes row / RBAC resource / filesystem)

**Types that take uploads.** `POST /api/upload` reads two multipart parts by field name: the picked file under the type's `:type :file` field, and the stored path under its `:path t` field. That makes an upload type two fields: `:file` (`:type :file :ui (:label "Select File" :widget :file)`) and the `:path t` leaf field (`:widget :image :directory-type <dir-type>` for an image type, or `:widget :file-path :directory-type <dir-type>` for a generic non-image file type such as `models/file-server.lisp`). On an image type, no `:column nil` mirror field is needed: the `:path t` `:image` field itself renders the folder select, editable filename, and live/persisted thumbnail on Add and Edit forms, the thumbnail beside the full stored path on View forms, and a thumbnail with its basename in list cells. `:widget :image` is rejected on a non-leaf (directory) `:path t` field (`valid-path-field-widget`), and `:widget :image-list` is rejected on every `:path t` field (a path field stores one file path, never a list).

Complete compilable example (an fs-backed `:directories` + `:images` pair with authored captions):

```lisp
:directories
(:table t :create :auto :update :auto :delete :auto :display t
  :tree t :is-leaf nil :parent-type :directories :fs-backed t
  :type-roles ("public")
  :views (:main (:tables (:directories)))
  :fields
  (:name
    (:type :text :identity t :path t
      :ui (:label "Directory" :widget :textbox)
      :validations (:required)
      :source (:view :main :column :name :agg :first)
      :column t :not-null t :unique t))
  :list-form (:fields t)
  :update-form (:fields t)
  :view-form (:fields t)
  :add-form (:fields t))

:images
(:table t :create :auto :update :auto :delete :auto :display t
  :tree t :is-leaf t :parent-type :directories :fs-backed t
  :type-roles ("public")
  :views (:main (:tables (:images)))
  :fields
  (:file
    (:type :file
      :ui (:label "Select File" :widget :file)
      :validations (:required))
   :name
    (:type :text :identity t :path t :sortable t :searchable t
      :ui (:label "Image" :widget :image
           :directory-type :directories
           :caption :caption)
      :validations (:required)
      :source (:view :main :column :name :agg :first)
      :column t :not-null t :unique t)
   :caption
    (:type :text
      :ui (:label "Caption" :widget :textbox)
      :source (:view :main :column :caption :agg :first)
      :column t))
  :list-form (:fields t)
  :update-form (:fields t)
  :view-form (:fields t)
  :add-form (:fields t))
```

**How other types reference the image.** Every reference reads the image type's `:path t` identity column directly (`:table :images :column :name` below, or whatever the image type and its `:path t` column are named) — the gone mirror field was `:column nil` and was never a join target:

- **Single image (`:target` field)** — e.g. `:cover` on `:articles` (with `:views (:main (:tables (:articles :images)) :images (:tables (:images)))`):

```lisp
:cover
(:type :text :target :images
  :ui (:label "Cover" :widget :image :caption :caption)
  :source (:view :main :table :images :column :name :agg :first)
  :source-all (:view :images :table :images :column :name :agg :list)
  :column t)
```

- **One-to-many gallery** — `:images` carries a `:target :posts` FK field, and `:posts` (with `:views (:main (:tables (:posts :images)))`) displays the child rows as a thumbnail grid:

```lisp
:gallery
(:type :list
  :ui (:label "Gallery" :widget :image-list :caption :caption)
  :source (:view :main :table :images :column :name :agg :distinct)
  :column nil)
```

- **Many-to-many list** — through a joiner such as `:part-files` (as in `models/parts.lisp`, with `:views (:main (:tables (:parts :part-files :files)) :files (:tables (:files)))`):

```lisp
:files
(:type :list
  :ui (:label "Images" :widget :checkbox-list)
  :validations (:join-items-exist)
  :source (:view :main :table :files :column :name :agg :distinct)
  :source-all (:view :files :table :files :column :name :agg :list)
  :join-table :part-files)
```

---

## Public pages

A model with `:guest-allowed t` can publish crawlable HTML beside the SPA. All content is readable without JavaScript. Guest-readable types that declare a `:view-form` render on request at `/p/`, `/p/<type>/`, and `/p/<type>/<uuid>`, public `:page t` types render as standalone documents at `/p/<page>/` (or `/p/` when named by `:landing-page`), with a per-type RSS 2.0 feed at `/p/<type>/rss.xml`, a `sitemap.xml`, and a `robots.txt`. The pages look a little like the app, carry OG / `article:` meta and a `BlogPosting` JSON-LD block (or `WebPage` for `:page t` documents), and a visible "Open in app" link leads to the SPA. Rendering is on request (nothing to rebuild after data changes or a snapshot restore), and the anonymous reach of `/p/` never exceeds the guest token's reach — it is a strict subset: eligibility also requires type-level guest read. The site header and footer on every public page read the `:styling` slots through `site-chrome` (see [Built-In Types](#built-in-types-base-model)) — the banner replaces the header's title link, the footer slot renders before "Open in app".

**No model key turns this on.** Publication is guest read on a row of an eligible type in a guest-enabled model. There is no `:public-form`, slug, or publication checkbox. The author controls the projection by what `:view-form` names, and **sensitive text is public exactly when the author puts it on that form and the guest can read the row** — the same reach the guest login already has.

A type is eligible when all of these hold:

- the model sets `:guest-allowed t` (a model with guest login off publishes nothing, whatever its `:type-roles` say — no documents, no files, no wire key)
- `"public"` (or whatever grant the guest holds) is among the type's `:type-roles` — a type whose `:type-roles` lack it publishes nothing even where a guest-readable row would show in the guest's API list
- the type declares a `:view-form` whose `:fields` is `t` or a non-empty list
- the type is not a tree / fs-backed type (directories and file types serve bytes through `/p/files/`, they are not documents), not a page (public `:page t` types are admitted by `public-page-type-p` — see Pages below), not a joiner, rollup, user-setting, built-in, or base type, and has no view-level `:scope` (a user-scoped view cannot be a public blog)

**Pages (`:page t`).** A page type is admitted by the sibling `public-page-type-p` when `:guest-allowed t`, `:display t`, and the guest holds read on the page's own type resource — with no row check on the content row (the API rule that a page is public by projection). `/p/<page>/` serves the page document (`/p/<page>` 301s to it; `/p/<page>/<uuid>` and `/p/<page>/rss.xml` are 404s); when `:landing-page` names a public page, `/p/` renders that page's document when written (falling back to the root index when unwritten) and both `/p/<page>` and `/p/<page>/` 301 to `/p/` whether or not it is written. Any other unwritten page is a 404 at `/p/<page>/` and omitted from the root index, footers, and `sitemap.xml`. The head carries `og:type` `website`, a canonical URL, a plain-text description from the first markdown field (falling back to the heading), `og:site_name`, optional favicon, and a `WebPage` JSON-LD block (no `article:` times, author, feed link, or image, and no sitemap `<lastmod>`). The body walks `:view-form` in form order through `public-view-field-keys`: `:heading` renders as `<h1>` carrying the `:styling` `heading` slot's `style` (falling back to the type label when blank or absent), `:markdown` renders through the walker, and consecutive scalar widgets share `<dl class="fields">` (`:textarea` with `class="prewrap"`, `:code` in `<pre><code>`, `:checkbox` as `Yes`/`No`, `:stars` as its number, a `:hide-label` of `:view`, `:everywhere` or `t` omitting the label text (`:add` and `:update` do not — the page document is a view surface), and nil/`:null`/blank fields omitted). The page's one record on `/api/list` carries `public-url` with no row check.

**The app shell.** When `:landing-page` names a public `:page t` type with a content row, the SPA shell at `/` describes that page: before `</head>` it carries `meta description`, `og:type` `website`, `og:title`, `og:description`, `og:site_name`, and `twitter:card` `summary` — the site title from `site-chrome` and the page's description, the values the page document at `/p/` carries — and first in `<body>` a `<noscript>` link to `/p/`, for crawlers without JavaScript. Every other model (guest login off, or a landing page that is not a written public page) serves the shell untouched.

The rendered projection is the type's own `:view-form`, filtered a second time: `:password`, `:file`, and `:button` fields, `:widget :hidden` fields, `:roles`, `:id`, and the timestamps never render. Timestamps come from a separate query — an explicit `:view-form :fields` list carries only the named fields, so nothing downstream could recover them. The document opens with the record's title as one `<h1>` (`public-title`, below): when the `:view-form` names a `:widget :heading` field, that field is the title and prints no row of its own, and the `<h1>` carries the `:styling` `heading` slot's `style` whenever the slot has a row — the page document's headline, the same slot — reading `<h1>title</h1>` when it has none. A declared `:view-form :children` region renders the child rows (unpaged, through the child's own `:view-form`, default sort `(:created-at :asc)` when the region omits `:sort`). Forward FK fields render as links to the target's public page when the target is itself eligible (targets of `:users` never link); two singular targets on one type render as text. Image widgets draw one `<figure>` per stored file after the Markdown fields: an image as `/p/files/<asset-type>/<path>` with its authored caption (`:ui :caption`) as `<figcaption>` and alt text, else the file name as alt text; an `:image-list` in stored-path order (codepoint order of the whole path, case-sensitive); a file the route does not serve as an image (a PDF) as a file card with a new-tab link when the route serves it; and never again in the relations list — neither a gallery's run nor a `:target` cover's row. The route authorizes the file row as guest at fetch time, so a private image is a 404 at fetch, never a leak; external and `data:` markdown images become alt text.

**Featured link.** On an ordinary record type, `:featured-link-field` moves a link from the scalar rows to beside the public title. A `:link` field supplies its `:open-label` for the button. A `:textbox` uses its `:label` as before. The field must be in `:view-form`, a stored, non-base `:text` column with a non-blank label, no `:target` or `:join-table`, and a `:source` reading its own column from a view with `:agg :first`. The label need only be non-blank, not visible: the caption is link text taken from `:open-label` or `:label`, never field chrome, so the field's `:hide-label` (`t` or a scoped value) compiles on it and changes nothing about the link — the record body skips the field and the caption never consults the key. The public renderer uses only the guest projection. It accepts an absolute HTTP(S) URL with a hostname and no userinfo, backslashes, embedded spaces or controls. A missing, blank or rejected URL gives no link.

For example, Model Bank declares `:featured-link-field :app-url` on `:models`. In **Application**, enter the verified public address of the working application, such as `https://second-take.demo.data-ui.com/p/`. Leave it blank for private or undeployed models. This address is separate from the prompt, the source, and Model Bank's own **Open in app** link.

```lisp
:app-url
(:type :text :column t
  :ui (:label "Application" :widget :link :open-label "Try the application")
  :source (:view :main :column :app-url :agg :first))
```

**Scalar rows on a record page.** The remaining scalar fields render after the figures in one `<dl class="fields">` in View-form order. The same printer handles page documents: `:textarea` keeps its line breaks (`class="prewrap"`), `:checkbox` prints `Yes` / `No`, and a `:hide-label` of `:view`, `:everywhere` or `t` omits the label text while `:add` and `:update` leave it (the record document is a view surface; the empty `<dt>` stays, and a `:code` row keeps its Copy Code control). A nil / `:null` value contributes no row, and neither does a blank `:code` field. The type's `:widget :heading` field, when the `:view-form` declares one, prints no row either: it is the record's title, the `<h1>` above.

**Code listings.** A `:code` field takes the full reading width with its label above it. The server sends escaped `<pre><code>` text with whitespace intact. Long lines wrap visually. One fixed, [hash-authorized module](rest.md#public-pages) adds **Copy Code** to each listing and highlights recognizable Lisp and JSON up to the model size limit. It copies the original text before decoration, including indentation and line breaks. If the browser denies clipboard access it selects the listing for manual copying. Without JavaScript the complete listing remains readable and selectable.

Markdown bodies are rendered by a custom walker that escapes all text and passes every URL through one policy: relative `/p/` paths, fragments, clean `mailto:`, clean `tel:`, and credential-free absolute `http`/`https` links render; `javascript:`, `data:`, `file:`, `vbscript:`, protocol-relative, and credentialed URLs print their label as text. A clean `tel:` number is `tel:` in lowercase, an optional `+`, then digits with `-` `.` `(` `)` allowed as separators and nothing else — `tel:+19194299377`, `tel:+1-919-429-9377`; write it in Markdown without spaces (a destination's spaces reach the policy percent-encoded, as `%20`), and `TEL:`, a letter, or an extension (`;ext=`) is dropped like any other scheme. The `:styling` slots keep the same `tel:` rule for an `href` ([Built-In Types](#built-in-types-base-model)), where raw whitespace inside the number is simply removed. Raw HTML in a body is visible escaped text, never markup. A link label is rendered like the text around it: emphasis, code, and an image inside a label render inside the anchor, and raw HTML in a label is visible escaped text like the rest of the body. A link written inside a link label — an autolink, an email autolink, or a link under emphasis — prints as one whose URL was dropped, so an anchor never holds another. Fenced code blocks and tables render (no syntax coloring), and a [Markdown image block](#markdown-image-blocks) renders as its figures. An inline image with company in its paragraph prints `class="md-icon"` and an image alone in its paragraph prints as before (see [Markdown inline icons](#markdown-inline-icons)).

Public files: only whitelisted extensions (png, jpg, jpeg, gif, webp as images, mp4 as `video/mp4`, and pdf as `application/pdf`; svg and html are refused, since both can run script on the site's origin) of a guest-readable fs-backed file row. Every file answer says `Accept-Ranges: bytes`, and a GET's one `bytes=` range is served so a visitor can seek a [video block](#markdown-video-blocks): 206 with `Content-Range: bytes <first>-<last>/<length>` (a last position past the end clamped to the file's last byte, a suffix longer than the file the whole file), 416 with `Content-Range: bytes */<length>` when the range names no byte, and anything else — several ranges, another unit, an empty range, a `Range` on a `HEAD` — the full 200. There are still no conditional requests. The preview image — `og:image` and the JSON-LD `image` alike — is the record's first image figure, else its first inline Markdown image or a picture of an image block the file route serves as an image.

The wire records of a public type (from `/api/list` and `/api/item`) carry a `public-url` string — the absolute `/p/<type>/<uuid>` page for that row, computed from a fresh guest-read check; a public `:page t` type's one record on `/api/list` likewise carries `public-url` (its absolute `/p/` or `/p/<page>/` URL, with no row check); the key is omitted when there is no public page. `:public-url` is a reserved field name (like `:update`, `:delete`, and `:hide-list`) — an author field of that name is a compile error naming the collision.

### Making a model findable

Only public-facing models such as a blog, publication, or public catalog should declare these keys; private and internal tool models declare none, and nothing in this section is required for a valid model.

Checklist for a public-facing model:

- Enable public access at the top level with `:guest-allowed t` and `:api-roles ("logged-in" "public")` (add `:guest-auto nil` if visitors should see the login screen first instead of auto-entering as guest).
- Make each public content type eligible by giving it `:display t`, including `"public"` in its `:type-roles`, and declaring a `:view-form` naming every field that should appear on `/p/` (and excluding internal or private fields). `"public"` goes on each row to be published too, and the Add form never pre-ticks it: tick it on the Add form, which lists it unticked, before submitting — or on the row's Edit form afterwards.
- Declare top-level `:publisher` with `:name` and optional `:url` and `:logo` (`/p/files/<type>/<path>` referencing a guest-readable image on a `:tree t :is-leaf t :fs-backed t` type, with `"public"` on its directory root and image row). `:publisher :logo` also drives the site favicon on both `/p/` and the SPA (`/favicon.ico` and `/api/public-info`).
- Model authors with a dedicated public `:authors` type (or a `:users` target or plain `:type :text` byline field) and declare `:author-field <field-key>` on the content type (included in `:view-form`). When targeting a non-`:users` public type whose row is guest-readable, the byline links to `/p/<target>/<uuid>`, JSON-LD `author` includes `url`, and the head emits `article:author`; a private author row or plain-text byline renders unlinked with name only.
- Model tags or topics with a `:join-table` / `:type :list` field or a comma-separated `:type :text` field and declare `:keywords-field <field-key>` on the content type (included in `:view-form`). Without `:keywords-field`, no keywords are emitted — the renderer never guesses from a field named `:tags`.
- Give image fields `:ui (:caption <caption-field>)` (or write meaningful inline Markdown alt labels) so figures and `og:image:alt` carry descriptive text rather than empty alt or raw filenames.
- Optionally populate the built-in `:styling` rows `"banner"` and `"footer"` at runtime for custom site header/footer HTML.

Positional rules the renderer applies automatically:

- **Record title (`public-title`)**: tries (0) the non-blank value of the `:view-form`'s `:widget :heading` field when the form declares one (the heading is the record's title, and the `<dl>` prints no row for it), else (1) the first `:identity t` field in model field order (not `:view-form` order) whose projected value is a non-blank string, else (2) the first non-blank plain-text line of the first string-valued prose field — `:widget :markdown` or `:html` — in `:view-form` order (`first-prose-field` skips prose fields whose value is not a string), else (3) the humanized type key plus the first eight characters of the UUID.
- **Meta description (`public-description`)**: takes the plain text of that same first string-valued prose field (`:widget :markdown` or `:html`, in `:view-form` order; an HTML fragment contributes its text nodes, an image its alt) — falling back to `public-title` when no prose field qualifies — collapsed to one line and capped at 200 characters (cutting on the last space at or after index 160 of the 200-character window when one exists, else hard-cutting at 200, and omitting description tags when empty).
- **Preview image (`og:image` and JSON-LD `image`)**: takes the first `:image`-kind figure in `:view-form` order (paths sorted within `:image-list`, skipping non-image file cards), else the first inline Markdown image or a picture of an image block accepted by the file route in `:view-form` and document order.
- **`og:image:alt`**: takes that preview image's `:ui :caption` (for figure images), or the caption written in its [image block](#markdown-image-blocks) line, or its non-blank collapsed inline Markdown alt label (omitted when blank).
- **Site name (`og:site_name` and `<title>` suffix)**: comes from top-level `:title`.
- **Undeclared author fallback**: when a type omits `:author-field`, the renderer falls back to the first singular `:target :users` field in `:view-form` order (unlinked).

| Head / JSON-LD / RSS output | Supplied by in the model |
|-----------------------------|--------------------------|
| `<meta name="viewport">`, `<meta name="twitter:card">` | Always emitted (`summary_large_image` when a preview image exists, else `summary`) |
| `<title>`, `og:title`, JSON-LD `headline`, RSS `<title>` | `public-title` (plus top-level `:title` on HTML `<title>`) |
| `<meta name="description">`, `og:description`, RSS `<description>` | `public-description` (or type `:page-description` on type index / RSS channel) |
| `og:site_name` | Top-level `:title` |
| `<link rel="icon">`, `GET /favicon.ico`, `/api/public-info` `favicon` | Top-level `:publisher :logo` (served when `:guest-allowed t` and guest-readable) |
| Site footer publisher, JSON-LD `publisher` (`Organization` + `ImageObject` `logo`) | Top-level `:publisher` (`:name`, `:url`, `:logo`) |
| `og:image`, JSON-LD `image`, `og:image:alt` | First `:image` figure (and `:ui :caption`), else first inline Markdown image or a picture of an image block (and non-blank alt label) |
| Meta-line byline, JSON-LD `author` (`Person` + `url`), `article:author`, RSS `<dc:creator>` | Type `:author-field` (or first singular `:target :users` field in `:view-form` order when omitted) |
| JSON-LD `keywords`, `article:tag`, RSS `<category>` | Type `:keywords-field` (omitted when undeclared; `<meta name="keywords">` is never emitted) |
| `article:published_time`, `article:modified_time`, JSON-LD `datePublished` / `dateModified`, RSS `<pubDate>` | Record `:created-at` and `:updated-at` timestamps |
| Site header banner and footer block | Built-in `:styling` rows `"banner"` and `"footer"` |

---

## Hooks

All custom logic attaches via the **registry** (data-only forms). Raw lambdas are not an author surface; register a custom hook with `register-hook` instead. Details: `docs/hook-registry.md`.

### Surface forms

```lisp
:required                            ; bare keyword
(:max-length :max 19)                ; parameterized
(:in-range :min 1 :max 5)
(:deploy-model :field :model)        ; action
```

### Attachment points

| Kind | Where | Compile | Runtime |
|------|-------|---------|---------|
| validation | field `:validations` | `compile-validations` (always prepends type check; optional required) | `validate-field-internal` |
| lifecycle | type `:pre-create` `:post-create` `:pre-update` `:post-update` `:pre-delete` `:post-delete` | `compile-lifecycle-hooks` | `run-lifecycle-hooks` in be-insert/update/delete |
| action | field `:action` on `:button` | → `:compiled-hook` | `be-action` |

Lifecycle may be a single form or a list. Validation is always a list.

### Registered validation hooks

| Name | Params | Behavior |
|------|--------|----------|
| `:required` | n/a | reject empty/nil |
| `:user-name` | n/a | username policy |
| `:password` | n/a | password policy |
| `:email` | n/a | email format |
| `:time-zone` | n/a | the `:settings` `:time-zone` field: nil, blank and `UTC` pass; anything else must name a zone the system zone repository holds (an IANA name such as `America/Los_Angeles`) — an abbreviation, an offset and an unknown name fail |
| `:join-items-exist` | n/a | each list item exists |
| `:exists` | n/a | single referenced value exists |
| `:max-length` | `:max` integer | string length ≤ max (no-op if empty) |
| `:in-range` | `:min` `:max` integers | numeric inclusive (no-op if empty) |

### Registered action hooks

| Name | Params | Behavior |
|------|--------|----------|
| `:check-model` | `:field` keyword | no role required (update permission on the row is the only gate); synchronous syntax check — validates the model text typed on the edit form (the action `:data`), or the row's saved `:field` when none is typed, in-process through `validate-deploy-model-text` (the validator `:deploy-model` runs before its handoff) and returns the verdict with `:keep-open t`, so the form stays open with its unsaved edits; saves nothing, deploys nothing; `:field` must name a `:text` field of the same type |
| `:deploy-model` | `:field` keyword | deployer role required; validate model text in-process; async deploy worker (writes `models/local/`, no git commit) |
| `:generate-model` | `:description-field`, `:model-field` keywords | ai-user role required; system prompt = model reference + `# Examples` section with all top-level `models/` demos verbatim; non-empty `:model-field` rides the user message as prior art; persists description/model from the action `:data` before generating; async LLM call writes a validated model into `:model-field`; each real LLM call logs its full prompt (structured: reference + examples) to `/data/k8s/data-ui/generate-log/` (one org-mode file, best-effort); on validation failure the failed model + `;; failed:` error line replace the field only when it is empty or already failed (config in the admin `llm-config` secret) |
| `:spawn` | `:close` plist, `:clear` list | close the record + insert a fresh successor (recurring-instance pattern); sync; reserved close values `:now` / `:user` |

Full contracts and per-hook detail: `docs/hook-registry.md`.

(Test-only hooks may also be registered in the live image: `:test-sync`, `:test-async`, `:test-error`.)

### Contracts (summary)

```text
validation: (type-key field-key value user) → nil | error-string
lifecycle:  (type-key data user &key id roles record) → nil | plist
            nil = no change; plist = merge into data; non-plist = error
action:     (type-key field-key record user &key roles status-field set-status)
            → nil | (:async t :message "…")
```

### MVP caveat

Lifecycle hooks, action hooks, and write-through are **not** transaction-wrapped with the primary write. A failing hook fails the operation without rolling back prior side effects. Design for eventual transactional wrapping; do not assume atomicity today.

---

## Compiler-injected behavior

### Default fields (`default-fields`)

Every non-internal type receives:

| Field | Type | Notes |
|-------|------|-------|
| `:id` | `:uuid` | PK; non-base → `:target :resources`, and the table carries trigger `dui_delete_row_resource`; base/joiner → `:default :generate-uuid` |
| `:created-at` | `:timestamp` | `:default :now`, `:not-null t`, `:sortable t` (injected) |
| `:updated-at` | `:timestamp` | `:default :now` + trigger `set_<table>_updated_at`, `:sortable t` (injected) |

Marked `:base-field t`. Not part of author field lists — but the two timestamps may be **redeclared as presentation overrides** (below); `:id` cannot be redeclared (v1; compile error). Both timestamps are server-made UTC wall clocks — the database's `now()` default and update trigger, on the clock `init-database` pins to UTC — and through the REST API they render in the caller's time zone like any `:timestamp`. Fresh `rt_` tables get `ix_<table>_created_at` / `ix_<table>_updated_at` at creation; pre-existing tables (built-ins, any leftover `rt_` table) sort correctly without them and gain them at the next `create-tables` pass — a process restart or `heal-model` (likewise the sort index for sortable `:name`/`:email`; see gotcha 17).

#### Presenting the timestamps (override grammar)

A field never reaches the wire without a `:ui` widget, so naming `:created-at` in a form does nothing by itself. Redeclare it in `:fields` to present it:

```lisp
:created-at (:ui (:label "Posted" :widget :textbox :read-only t))
```

The author plist merges over the injected def (author keys win). Legal keys are exactly `:ui` and `:sortable`; anything structural (`:type`, `:default`, `:not-null`, `:update`, `:source`, …) is a compile error — the injection's contract cannot be reshaped. `:ui` is required, must carry `:read-only t` (the field is never writable; an editable widget would drop the edit on save), and `:widget` must be `:textbox`, `:date-time`, or omitted (a hidden field never reaches the wire; `:date-time` renders the same raw string as `:textbox` there until a read-only presentation exists for it). A redeclaration without `:ui` is a compile error. `:sortable` need not be declared (the injected default is `t`); a `:sortable t` restated *inside an otherwise valid override* is a legal no-op, but an explicit `:sortable nil` is a compile error until "Model value vocabulary" lands the `:false` spelling. Duplicate redeclarations of the same injected key signal a compile error (no silent first-wins). Base-type `:fields` overlays remain `:type-roles`-only — presenting `:users`' timestamps is a separate question.

A Created / Updated column that is available but hidden until the user turns it on adds `:hidden-by-default t` to the same `:ui` — the `:hidden-by-default` row under [`:ui` subkeys`](#ui-subkeys).

### Roles field

Non-base types without `:suppress-roles` get a synthetic `:roles` checkbox-list on the add and update forms only (never the view form or list views). `allowed-values.roles` is filtered to roles the current user may assign: their own roles, "public", the type's `:type-roles`, and every other user's shareable exclusive role (point-to-point sharing). On the Add form the type's `:type-roles` arrive pre-ticked — all but `public`, which is never pre-ticked — and the journal's Add and Reply panel, which shows no Roles box, sends that same set.

### Table and column naming

| Kind | Table name |
|------|------------|
| built-in | `to_sql_identifier(type)` e.g. `users`, `settings` |
| user types | `rt_<name>` e.g. `rt_todos` |

Columns: `<singular_table>_<field>` unless `:force-sql-name`, default field, or simple joiner FK.

### Identity index

If any field has `:identity t`:

```sql
create unique index if not exists ix_<table>_identity
  on <table> (<identity columns>);
```

### Built-In Types (`*base-model*`)

Always merged into every compiled model:

| Type | Flags | Notes |
|------|-------|-------|
| `:users` | base, built-in | custom create/delete; settings row lifecycle; `:name` and `:email` are `:searchable t` and `:sortable t`; `:created-at` / `:updated-at` are `:sortable t` (injected) — its list form names them and they still do not render (no `:ui`); `:name` must be lowercase letters, digits, and dashes — start with a letter, end with a letter or digit (`^[a-z][a-z0-9-]*[a-z0-9]$`, 2+ chars) — login keeps the looser rbac policy so legacy names still work |
| `:resources` | base, built-in, internal | no CRUD; declares no forms at all (internal + display nil — no UI surface can request them) |
| `:permissions` | base, built-in | `:name` is `:searchable t` and `:sortable t` |
| `:roles` | base, built-in | `:name` is `:searchable t` and `:sortable t` |
| `:role-permissions`, `:resource-roles`, `:role-users` | base, built-in, joiner, internal | |
| `:settings` | base, built-in, user-setting | dark-mode, `:time-zone` (the caller's named IANA zone — a validated text field defaulting to `UTC`, blank meaning UTC; it drives how the REST API reads and renders every `:timestamp` for that user, see [Timestamps and the caller's time zone](#timestamps-and-the-callers-time-zone)), `:timestamp-format` (how a timestamp reads where it is only read — a static select whose stored value is the option string: `YYYY-MM-DD h:mm AM/PM`, the default, or `YYYY-MM-DDThh:mm:ss`; nullable with a default, so the reload path adds the column to existing settings tables; it rides `/api/css-variables` through `:css-value t`), display-name, bio; view scope `:user`; the row is its user's alone — only that user and admin-role holders read, update or act on it, whatever the `settings` role every user but guest holds; no-column `:current-password` (`:widget :password-read`) / `:new-password` (`:widget :password-new`) + `:change-password` button (self-service password change — see `docs/hook-registry.md` → `:change-password`; the password fields never persist via a normal Save) |
| `:secrets` | built-in, not base, suppress-roles, category `:settings` | per-user secrets; `:name` is `:searchable t` |
| `:saved-views` | built-in, not base, no display, suppress-roles | per-user saved list views (the filter bar's saved views); view scope `:user`; identity is user + list type + name (one unique index); the owner is stamped on write |
| `:tokens` | built-in, not base, no display | internal token store |
| `:usage` | built-in, not base, `:type-roles ("usage")`, append-only, category `:system` | admin-facing action log; `:ip` records the original caller address |
| `:styling` | built-in, not base, `:type-roles ("styling")`, category `:system` | site chrome slots (`banner` / `footer` / `heading`); `:value` is restricted HTML, sanitized on write; `:note` is a Markdown note for the person editing the slot, which the engine never reads |

`:usage` is the append-only action log. A helper (`record-usage`, called from the REST layer) writes one row per app event — `login`, `login-failed`, `list`, `view`, `insert`, `update`, `delete`, `action` — with the actor's name (`:user-name`, always filled, guest included), the actor's `:user` FK when the name is a real user (nullable; `on delete set null`, so deleting a user keeps their rows), the target type (`:on`), a capped 80-char `:detail`, and `:when`, the full UTC timestamp (`2026-11-02T10:14:03`) — a `:type :timestamp` column since the caller time zone work, text before it. `:detail` names the touched row for every write-shaped event: `view` / `insert` / `update` / `delete` store `"<identity> / <uuid>"`, `action` stores `"<field-key> / <identity> / <uuid>"` (which button, which row), and `list` stores the search string (the listing is many rows — no single identity; an absent search stores NULL, as do `login` / `login-failed`). The identity segment is the row-titling value: the type's `:title-field` value when one is declared and non-blank (per row), else the first non-blank `:identity t` value in declaration order. The uuid is always last and never truncated; a missing identity degrades to uuid-only. Read access is the `usage` role (`:type-roles ("usage")`; `admin` is force-attached to every type at compile time) — grant the role to widen who can read the log; the type's caps keep it read-only. Search is one ILIKE across the five searchable text columns (`:user-name`, `:event`, `:on`, `:detail`, `:ip`). The hour-prefix search is gone: `:when` is a timestamp now, and a timestamp is never `:searchable` (a compile error). A time range is a `:when` filter instead — `gte` / `lte` on `2026-11-02T10:14:03` — whose operands the REST API reads in the caller's time zone, so an hour is typed as that caller's wall clock of it. All six columns are `:sortable t` (`:user-name`, `:event`, `:on`, `:detail`, `:ip`, `:when`): the text columns sort lexicographically like any text column — no IP-aware collation — and `:when` chronologically on the stored UTC; the `:user` FK stays unsortable by choice — `:user-name` is the sortable spelling of the same fact. Repeated lists by the same user with the same event + type + detail collapse inside 60 seconds (sort and offset are not in the key); every other event always writes. `:ip` is the original caller address (`real-remote-addr`, the HAProxy `X-Forwarded-For` value), nullable text, searchable and sortable (text-column lexicographic order — `9.x` sorts after `203.x`; no IP-aware collation), not in the dedup key, and NULL on rows written before the column and on non-REST writes; an existing `usage` table gains the column on its next reload pass — a fresh start or `heal-model` — logged as one `added column` line (Known gap 17). A top-level `:usage (:state :off)` stops `record-usage` before any query — no insert, no dedup read — while everything else stays: the table is never dropped, the tab remains, history freezes rather than vanishes, and admin-only visibility is unchanged; turning logging back on is a model edit + reload. Absent key or `(:state :on)` means on; unknown `:state` values and unknown keys in the plist are compile errors. The machine account `"driver"` — the backlog planning driver's polling identity — is excluded the same way: a trimmed username equal to `"driver"`, case-sensitive, stops `record-usage` before any work; hard-coded in the engine for MVP, with per-app configurability a post-MVP item. No add or update forms; `be-update` / `be-delete` reject the type. Retention runs from the write path via the `:usage` top-level key's `:retention-days` (default `7`) and `:retention-entries` (default `20000`) sub-keys — each optional, positive integers only (`0` and `nil` are compile errors): a row expires when its `created_at` is older than `:retention-days` days or falls beyond the newest `:retention-entries` rows (`created_at desc, id desc`), and after a successful write `record-usage` triggers a bounded `DELETE` on `resources` (cascading to `usage` and `resource_roles` with no orphan resources), throttled to at most once every 60 seconds per image (`*usage-sweep-interval-seconds*`) and at most 1000 rows per cut (`*usage-sweep-batch*`), swallowing any error. `:state :off` freezes the log whole by stopping the sweeper along with writes; because retention defaults apply when the `:usage` key is omitted, an existing deployment's log shrinks gradually to the defaults at the next deploy. A REPL `be-insert` writes no usage row — the log is about people using the app. The e-demo nightly reset destroys the table with everything else; the journal remains the record that survives the night.

RBAC types are treated like user-defined types at the API level (e.g. assign roles the same way you assign tags). `:users`, `:roles`, `:permissions`, `:settings`, and `:secrets` carry `:view-form (:fields t)` beside their `:update-form` (the built-in reading surfaces); `:resources` declares no forms at all.

`:saved-views` is the saved-list-view store behind the filter bar's saved views (one row per named list query: list type, name — unique per user per list type — and the canonical hash query without `#/app?`, the page, and the open record); it is hidden from every selector including admin's, row-isolated like `:secrets`, and never rendered by the frontend as a list — a view is applied by navigating to its hash. Its `stamp-saved-view-owner` hook stamps the owner on every write (the acting user on create, the row's existing owner on update), and the type key is reserved: an author model's own `:saved-views` fails compilation, while a `:type-roles`-only redeclaration is how an author restricts who may save views.

`:styling` holds the site's chrome as data: one row per named appearance slot the system reads, not the user. The slot vocabulary is frozen — `*styling-slots*` = `banner` / `footer` / `heading` / `stylesheet` in v1 — and write-enforced (`v-options`, auto-attached from the field's static `:ui (:widget :select :options …)`, rejects an unknown `:name` — the dropdown is the admin's discovery surface); adding a slot is a code change (one vocabulary entry, one reader call site, one doc line), never a model change. The `heading` slot is a single styled span whose `style` rides every `:widget :heading` headline — the app's page body and record View form, the public page document's `<h1>`, and every public record page's `<h1>` (see [Page types](#page-types) and [Public pages](#public-pages)); absent or blank, the headline keeps its built-in style. The tab and row creation sit behind the `styling` role (`:type-roles ("styling")`; `admin` is force-attached to every type at compile time, so admin keeps full access). The type is deliberately **not** role-suppressed: the Add form's Roles palette preselects `styling`, so a row created through the UI carries the role and every holder can see and edit it — grant `styling` to a trusted non-admin and they manage the chrome without admin powers (rows created before the grant are the empty-list trap; the full anatomy, including pre-existing rows, is [docs/roles.md](roles.md)'s worked example — now the shipped default). The fourth slot, `stylesheet`, is different in kind: it holds restricted CSS for the whole signed-in app, not HTML, and is validated whole on save (line, column and reason on a refusal) through `valid-stylesheet` in `lisp/stylesheet.lisp` and revalidated on read through `stylesheet-text`; `/api/info` carries it as the optional `stylesheet` string, and it reaches the login screen and `/p/` never. Writing it — a new row, a changed value, a rename into or out of the slot — also needs *create* on the Styling type, so a broad row grant alone cannot publish CSS ([docs/roles.md](roles.md)). The grammar, the recovery switch (`/?nostyle=1`) and the selector contract a stylesheet may target are [docs/styling.md](styling.md). The design is rows, not columns, because the slot vocabulary is frozen and write-enforced as above: a slot is data the engine reads by name, so adding a slot adds a row (and its code), never a column — a column per slot would make the type's shape follow `*styling-slots*`, a code constant the model cannot describe. `:name` is `:identity t :unique t` (belt: the unique index rejects a duplicate slot whatever path wrote it, including raw SQL or a restored snapshot). The value is restricted HTML sanitized on the write path (a `:pre-create` / `:pre-update` hook rewrites `:value` through `sanitize-styling-html`) and again on read (`styling-slot`, the belt for rows written around the hook): tags `a` / `img` / `span` / `strong` / `em` / `br` / `center` / `p` / `div` / `hr` / `ul` / `ol` / `li` / `code` / `small` / `sup` / `sub` (unknown tags unwrap, raw-text and form elements drop with their content), attributes per tag with `class` and a closed `style` property list (`background` excluded, `background-color` and `text-align` in; values carrying `url(` / `image-set(` / `expression` / `javascript:` / `import` / `@` drop the whole attribute), `href` only `/p/…`, clean `mailto:` (one `@`, queries allowed — the markdown rule), clean `tel:` (the markdown rule again: `tel:` in lowercase, an optional `+`, digits with `-` `.` `(` `)` as separators — `<a href="tel:+19194299377">+1 (919) 429-9377</a>`; whitespace inside the number is removed), or userinfo-free `https://`, `src` only `/p/files/<type>/…` (no off-site images — one rule for the SPA and the public pages), a 4096-character cap, and drop-not-reject semantics (an admin pasting `<script>` gets a banner missing the script, not a 400). Beside `:value` every row carries a nullable Markdown field `:note` (`Notes` — `:widget :markdown` on `:type :text`, column `styling_note`): a note for the person editing the slot, stored as typed. The hook and `styling-slot` read `:value` alone, so a note is never sanitized, capped or read, and never reaches the site chrome. It rides the Add, Edit and View forms (`:fields t`) and not the list (`:list-form` stays `:name` / `:value`), and it is declared after `:value`, so the Edit form's caret stays in Value; the reload path adds the column to a standing `styling` table ([docs/migration.md](migration.md)). The type carries a `:page-description` (collapsed on the styling page) that, under an `## Overview` heading, names the slots' purpose, the `Notes` field and this grammar for the admin editing a value, then holds an `## Examples` section with a fenced HTML example for `banner` and one for `footer` — `*styling-page-description*` in `lisp/model.lisp`, manually synced with the policy (one grammar test probes every policy tag into the string, and one holds every example unchanged through `sanitize-styling-html`). The engine reads the slots with its own authority (one direct SQL query per slot — no viewer identity, no permission machinery), so every viewer of the same deployment sees the same chrome. `banner` replaces the logged-in SPA header's `<h1>` and the public pages' `<h1 class="site">` — the header stops being a home link when the banner renders (the Home button is the guaranteed way home; a banner may carry its own anchors); `footer` renders at the SPA shell level and before the "Open in app" link on public pages. A slot's images load by the model's guest setting: with `:guest-allowed t` the browser fetches the `/p/files/` source itself, as the public pages do; with guest login off, where `/p/files/` answers nothing, the logged-in SPA rewrites each `<img>` source to `GET /api/file` carrying the signed-in reader's token (the route of the image widgets and the Markdown image blocks), so a banner or footer image works on a private site with no guest-capable folder — and each reader sees only the images whose file rows they may read, so a banner for every signed-in user carries `public` on the row. The favicon is not covered: it shows on the login screen, before anyone holds a token. Absent, blank, or unreadable slot means today's default chrome — a styling problem must never take a page down. The browser tab (`document.title`) and the login screen keep reading the model's `:title`; no per-user or per-role chrome exists (the "User styles" item owns that future).

---

## Compilation pipeline

```
set-model
  → top-level-settings          ; validate A keys → *top-level-settings*
  → compile-model (:types)
       validate-model:
         stage-1:
           append *base-model*
           preliminary-model-check
           per type:
             ensure-action-on-buttons
             synthesize-status-fields
             compile-fields (+ validations, write-to, action)
             mark-path-field
             validate-tree
             compile-lifecycle-hooks
             compute-category / suppress-roles
             augment-update-form
         valid-children (post-stage-1 cross-type :children
           pass over the compiled model; returns it)
       stage-2:
         enrich-views (SQL / aliases)
         insert / update / delete / search SQL
         create-table-sql
       stage-3:
         compile-fields-stage-2 (alias-key, scope-alias on sources)
  → create-tables
  → ensure-model-roles / add-type-roles (attach, then reconcile to the declaration)
  → add-system-user-settings
  → add-root-fs-resources
  → start-web-server
```

Pure validation without side effects: `validate-model` (used by `:deploy-model` before spawning a deploy).

---

## Non-author / compiler-only keys

Do **not** set these in model files. They appear on `*compiled-model*` after compile:

**Type-level:** `:table-name`, `:create-table-sql`, `:insert-sql`, `:update-sql`, `:delete-sql`, `:search-sql`, compiled lifecycle function lists, resolved `:category` / `:internal`, `:searchable-fields` (stage 3), `:phase-a-shape` (`:base`, `:measure`, or `:page`), and the page's computed query parts (`:page-table`, `:page-columns`, `:page-where`, `:page-params`).

**View-level:** `:sql`, `:aliases`, `:columns`, normalized `:scope`, `:phase-a-base-sql`, `:phase-a-join-sql`; on rollups also `:measure-phase-a-select` / `-group-by` / `-count-select` / `-grain-where`.

**Field-level:** `:name-sql`, `:type-sql`, `:create-sql`, compiled `:validations` (function list), `:base-field`, `:compiled-hook`, `:status-field`, source enrichments (`:alias-key`, `:column-name`, `:scope-alias`, `:scope-kind`).

---

## Worked examples

### 1. Simple CRUD + M2M (todos)

Abbreviated from `models/todos.lisp` (which additionally sets `:domain-stg`, `:guest-allowed t`, `:guest-auto nil`, `:api-roles`, `:default-sort`, `:sortable` / `:searchable` on fields, `"public"` in `:type-roles`, and D1 `:type-roles` overlays on the built-in `:users` / `:roles` / `:permissions`):

```lisp
'(:title "To Do List"
  :name "todos"
  :version "0.1"
  :domain "todo.demo.data-ui.com"
  :repl t
  :landing-page :todos
  :types
  (:todos
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :type-roles ("todo-users")
      :views (:main (:tables (:todos :todo-tags :tags))
               :tags (:tables (:tags)))
      :fields
      (:name
        (:type :text :identity t
          :ui (:label "To Do" :widget :textbox)
          :validations (:required (:max-length :max 80))
          :source (:view :main :column :name :agg :first)
          :column t :not-null t :unique t)
        :done
        (:type :boolean :default :false
          :ui (:label "Done" :widget :checkbox)
          :source (:view :main :column :done :agg :first)
          :column t :not-null t)
        :tags
        (:type :list
          :ui (:label "Tags" :widget :checkbox-list)
          :validations (:join-items-exist)
          :source (:view :main :table :tags :column :name :agg :distinct)
          :source-all (:view :tags :table :tags :column :name :agg :list)
          :join-table :todo-tags))
      :list-form (:fields t)
      :update-form (:fields t)
      :add-form (:fields t))

    :tags
    (:table t
      :create :auto :update :auto :delete :auto :display t
      :type-roles ("todo-users")
      :fields
      (:name
        (:type :text :identity t
          :ui (:label "Tag" :widget :textbox)
          :validations (:required)
          :source (:view :main :table :tags :column :name :agg :first)
          :column t :not-null t :unique t))
      :list-form (:fields t)
      :update-form (:fields t)
      :add-form (:fields t))

    :todo-tags
    (:table t :is-joiner t :internal t
      :fields
      (:reference (:target :todos)
        :reference (:target :tags)))))
```

### 2. Write-through + field scope + stars (modelbank)

```lisp
:rating
(:type :integer
  :ui (:label "My Rating" :widget :stars)
  :validations ((:in-range :min 1 :max 5))
  :source (:view :main :table :ratings :column :rating
           :scope :user :agg :first)
  :write-to (:table :ratings
              :model :this
              :user :user
              :rating :value))
:average-rating
(:type :real
  :ui (:label "Rating" :widget :stars :read-only t :precision 1)
  :source (:view :main :table :ratings :column :rating :agg :avg))
```

### 3. Button + action (Model Bank)

```lisp
:deploy
(:type :button
  :ui (:label "Deploy Model" :widget :button)
  :action (:deploy-model :field :model))
```

### 3b. Spawn button (recurring instances)

```lisp
:complete
(:type :button
  :ui (:label "Complete" :widget :button
       :enabled-when ((:complete-status :ne "complete")))
  :action (:spawn
            :close (:completed :true
                    :completed-at :now
                    :completed-by :user)
            :clear (:notes :instance-id)))
```

One click closes the record (close fields written to the old row, which becomes history) and inserts a fresh successor with definition fields copied and cleared fields reset to their defaults. A spawnable type's `:identity t` field should carry `:default :generate-uuid` so cleared successors never collide on the identity index. See `docs/hook-registry.md` → `:spawn`.

### 4. Tree / fs-backed leaf with file upload (file-server)

```lisp
:files
(:table t
  :create :auto :update :auto :delete :auto :display t
  :tree t :is-leaf t :parent-type :directories :fs-backed t
  :type-roles ("file-users")
  :views (:main (:tables (:files)))
  :fields
  (:name
    (:type :text :identity t :path t
      :ui (:label "File" :widget :file-path
           :directory-type :directories)
      :validations (:required)
      :source (:view :main :column :name :agg :first)
      :column t :not-null t :unique t)
    :file
    (:type :file
      :ui (:label "Select File" :widget :file)
      :validations (:required)))
  :list-form (:fields t)
  :update-form (:fields t)
  :add-form (:fields t))
```

The directory type this leaf hangs from should carry `"public"` in `:type-roles` in the general case, so root `/` is born public, and the folders the Add form creates are private until `public` is ticked. Omit `"public"` only when that type's root itself must stay private. See [Tree and filesystem-backed types](#tree-and-filesystem-backed-types).

### 4b. Directories + an fs-backed file type — the standard logo and attachments shape (backlog)

Most models that want a site logo or record attachments share one three-type shape: a `:directories` tree (put `:category :system` on it to keep folders behind Admin), an fs-backed leaf (`:files`, on the Home strip for user attachments or `:category :system` when used solely for a logo), and either a joiner (`:item-files`, many-to-many so one upload can sit on any number of parent records with one caption and description) or a direct `:target` FK on the leaf (one-to-many, as in `models/books.lisp`). Putting `:widget :image :directory-type :directories` (with optional `:caption :caption`) directly on the leaf's `:path t` `:name` field handles both images and non-images (PDFs, logs, code files render as file tiles) with no `:column nil` mirror field — see [Types that take uploads](#tree-and-filesystem-backed-types).

```lisp
:directories
(:table t :create :auto :update :auto :delete :auto :display t
  :category :system
  :tree t :is-leaf nil :parent-type :directories :fs-backed t
  :type-roles ("backlog-agents" "contributors")
  :default-sort (:name :asc)
  :views (:main (:tables (:directories)))
  :fields
  (:name
    (:type :text :identity t :path t :searchable t :sortable t
      :ui (:label "Directory" :widget :textbox)
      :validations (:required)
      :source (:view :main :column :name :agg :first)
      :column t :not-null t :unique t))
  :list-form (:fields t) :update-form (:fields t)
  :view-form (:fields t) :add-form (:fields t))

:files
(:table t :create :auto :update :auto :delete :auto :display t
  :tree t :is-leaf t :parent-type :directories :fs-backed t
  :type-roles ("backlog-agents" "contributors")
  :default-sort (:name :asc)
  :views (:main (:tables (:files :item-files :items)))
  :fields
  (:file
    (:type :file
      :ui (:label "Select File" :widget :file)
      :validations (:required))
   :name
    (:type :text :identity t :path t :sortable t :searchable t
      :ui (:label "File" :widget :image
           :directory-type :directories
           :caption :caption)
      :validations (:required)
      :source (:view :main :column :name :agg :first)
      :column t :not-null t :unique t)
   :caption
    (:type :text :sortable t :searchable t
      :ui (:label "Caption" :widget :textbox)
      :source (:view :main :column :caption :agg :first)
      :column t)
   :description
    (:type :text
      :ui (:label "Description" :widget :markdown)
      :source (:view :main :column :description :agg :first)
      :column t)
   :items
    (:type :list :validations (:join-items-exist)
      :ui (:label "Items" :widget :checkbox-list)
      :source (:view :main :table :items :column :title :agg :distinct)
      :source-all (:table :items :column :title :agg :list)
      :join-table :item-files))
  :list-form (:fields (:name :caption :items :created-at :updated-at))
  :update-form (:fields (:file :name :caption :description :items))
  :view-form (:fields t)
  :add-form (:fields (:file :name :caption :description :items)))

:item-files
(:table t :is-joiner t :internal t
  :fields
  (:reference (:target :items)
    :reference (:target :files)))
```

On the parent type (`:items`), add `:item-files :files` to `:views :main :tables` and declare a read-only `:image-list` field through the same joiner (`:source (:view :main :table :files :column :name :agg :distinct)`, `:ui (:label "Files" :widget :image-list :caption :caption)`, `:join-table :item-files`). Keeping `:items :list-form` explicit omits thumbnails from the table view while `:view-form (:fields t)` and `:update-form (:fields t)` display the gallery with captions.

- **Upload role checks (`valid-file-meta`).** `POST /api/upload` collects every `roles` multipart string part (`upload-requested-roles`, `docs/rest.md` → `POST /api/upload`) and passes that list to `valid-file-meta`, which runs two checks: every requested role must already be on the parent folder (`Can't specify roles that parent doesn't have.`), and every requested role must be held by the uploader (`admin` and `admin:exclusive` excepted). An omitted `roles` part arrives as `(nil)`, which `valid-file-meta` reads as no roles requested — neither check runs, nothing is inherited from the folder, and the insert that follows is expected to name no roles, which makes a private file. The subsequent `POST /api/insert` does not re-check the parent folder — it attaches whatever `roles` list its own JSON body carries.
- **Folders never grant roles.** Putting a file in a public folder does not make the file guest-readable: the Add form pre-ticks the file type's `:type-roles` but never `public`, and a file row inserted with no `roles` is private to its creator and `admin`. Every file meant for public pages or a site logo must carry `"public"` on the file row itself.
- **Creating a guest-capable folder.** A directory insert cannot name a role its parent lacks (`valid-new-directory`, `admin` included), and root `/` is born carrying the directory type's `:type-roles` plus `admin` and `admin:exclusive`. Put `"public"` in `:directories :type-roles` for the general case (root `/` is born public; the folders the Add form creates are private until `public` is ticked). A directory insert that names no roles asks for a private folder: nothing is inherited from the parent and no role is capped (create on the parent is still required), and the folder carries `admin` and the creator's exclusive role alone. Omit `"public"` only when root itself must stay private (as in `models/backlog.lisp` above): then seed a guest-capable folder such as `/public/` in two steps — insert it plainly with the type's roles, then edit it to add `"public"` (updates apply no parent cap and exempt `public` from the holder check).
- **What a folder does not protect.** A folder caps byte access, not record metadata. Hydration (`rec`) and the public renderer never filter joined rows by guest read, so an attachment linked to a guest-readable parent record exposes its stored path, file name, and caption on the public page and in guest `/api/item` reads even when the file row lacks `public` — only the byte fetch at `/p/files/<type>/<path>` returns 404. See [Public pages](#public-pages).
- **Site logo via `:styling`.** The built-in `:styling` `banner` slot's HTML sanitizer accepts only site-absolute `/p/files/<type>/<path>` `<img>` sources, which is why any model wanting a logo needs `:directories` plus an fs-backed leaf type. Upload the logo (png, jpg, jpeg, gif, or webp — SVG is refused by the `/p/files/` route's whitelist) into a guest-capable folder with `"public"` on the file row, then set the `:styling` `banner` row's value to `<img src="/p/files/files/public/logo.png">` (using the type name and stored path). On a model with guest login off the same `/p/files/<type>/<path>` spelling is what the SPA translates to `/api/file`, which applies no extension whitelist, an SVG logo included; there the folder need not be guest-capable, and the grade is the admin's choice — the image shows to the readers who may read its row.
- **Logo size.** The file's pixels set sharpness, not layout: the logo is drawn at the inline style's `em` height — resolved against the header's `h1` font size, the browser's default 2em in the app and 1.15rem on the public pages — with the width following the file's aspect ratio. So the Data UI site's `max-height: 1.8em; height: 1.8em; width: auto` draws its logo about 58px tall in the app and 33px on the public pages (at the default 16px root). Supply the file at two to three times the tallest of those heights so it stays crisp on high-density screens, and crop it tight to the mark — the `em` height covers the whole file, transparent margins included, so padding shrinks what is seen. The Data UI site's own logo is a tightly cropped transparent 344 × 96 px PNG of 12 KB: 2.9× its height on the public pages, 1.7× in the app — a little soft there on a 2× screen, where three times the height (about 620 × 173) would stay crisp on a 3× screen as well.
- **Logo as a link.** A banner may carry its own anchors, so the logo turns into a link by wrapping the `<img>` in an `<a>`: `<a href="https://example.com"><img src="/p/files/files/public/logo.png" style="max-height: 1.8em; height: 1.8em; width: auto"></a>` — the image's own `style` rides along. The `href` has to be one the sanitizer keeps — a `/p/…` path, a clean `mailto:`, a clean `tel:` number (`tel:+19194299377`), or an absolute `https://` URL with no userinfo (the grammar in [Built-In Types](#built-in-types-base-model)). Any other value loses its `href` without a word: `http://example.com` and a bare `example.com` both come back as `<a><img …></a>`, an anchor that is not a link. `target` and `rel` are stripped — the link opens in the same tab — and `alt` on the image gives it a name for screen readers. It matters because a set banner replaces the header's title link, in the app and on the public pages alike (see [Public pages](#public-pages)): this is how the header gets its link back.
- **The `/p/files/` route.** `public-file-route` authorizes the file row as guest at fetch time (a private file and a missing file both answer 404) and serves only whitelisted extensions — png, jpg, jpeg, and webp (as images), mp4 (as video, `video/mp4`), plus pdf; svg and html are refused. See [Public pages](#public-pages).

---

## Known gaps and gotchas

1. **Obsolete patterns**: older notes mentioning `:checks-fn`, `:options-fn`, root-level `:widget`, or `:lookup-field` are dead. Use `:validations`, `:source-all`, and `:ui` instead.

2. **`:required` dual path**: field key `:required t` and/or `:validations (:required)`. Prefer the validations form (what all current models use).

3. **Field `:update nil`**: documented for status fields in AGENT.md but **not** retained by `compile-field`. Status protection is practical (read-only UI + `be-set-field-value`), not a compiler-enforced update block.

4. **View scope plist form**: validated, not implemented. Use `:scope :user`.

5. **Type→widget inference**: not implemented; all fields default to `:textbox` regardless of `:type`. Smarter inference (e.g. `:type :text` → `:textarea`) is an MVP Backlog item.

6. **`:type :file` validation**: models comment that `:valid-file` should exist; it is not implemented yet.

7. **Diamond join graphs**: unsupported.

8. **Write-through clear-to-NULL** and **transactions**: transactions post-MVP / open. Clear-to-NULL is now implemented for nullable scalar columns on the main write path: explicit nil on a nullable `:text` / `:integer` / `:real` / `:uuid` / `:timestamp` column writes real NULL through `db-value` (insert and update alike; the driver binds bare Lisp nil as SQL FALSE, which 22007'd timestamps and silently stored `"false"` in text). Write-through inherits it for its `:value` column only — the one value `execute-write-to` routes through `db-value` — and only when that column is one of those five types. `:boolean` nil stays false (a legitimate encoding); join-table writes have their own paths and never see the map.

9. **`:source-sel`**: handled in stage-2 plumbing but unused by any model; treat as unfinished.

10. **Joiner `:internal t`**: redundant with `:is-joiner` default; still conventional in examples.

11. ~~**Bidirectional M2M list fields**~~: **Resolved.** Both ends of a joiner may now have `:type :list` fields. The backend breaks the `allowed-values` ↔ `be-list` recursion via a `:skip-allowed-values` flag on the inner column fetch. See [Bidirectional M2M](#bidirectional-m2m-list-fields-on-both-ends).

12. **Reference identity is scalar**: types used as `:target` or M2M list targets need exactly one `:identity t` field. Composite identity is for write-through / uniqueness, not checkbox-list lookup (see [Identity fields](#identity-fields)).

13. ~~**No computed/composed fields**~~: **Resolved.** The `:compose` field attribute and `:compose-string` lifecycle hook now support server-side composition of stored field values (e.g. full name from first/middle/last). See [`:compose`](#compose) and [Identity fields](#identity-fields).

14. **Sorting a CRUD list by an aggregated field is not supported.** A regular (non-rollup) type's `:agg` fields — e.g. Model Bank `:models` `:average-rating` — are computed in Phase B and cannot be sorted honestly under `LIMIT`. `:sortable t` on such a field is a compile error on base types (the `:column t` rule). Ranked-by- aggregate UX uses a [rollup](#rollup-types-read-only-analytical) type instead (see MVP Backlog "Regular-type computed-field sort").

15. **`:new-roles` is additive-only.** Removing a role from `:new-roles` does not delete it from the database, and changing the permission list of a role that already exists has no effect until the role is deleted (the role keeps whatever permissions it had).

16. ~~**:type-roles override on built-in types does not revoke live grants**~~: **Resolved.** `add-type-roles` reconciles each type resource to its declaration at every start, where it used only to insert missing resources, so tightening `:users` to `("admin")` on an already-initialized database detaches `"logged-in"` from `type-users` at the next start — one warning per role in the log, and the entry under `:removed` in the report. The risk moved rather than went away: a role dropped or misspelled in `:type-roles` is a lockout at that start, where it used to be harmless (the misspelled role is created and attached, the real one detached), and the `[WARN]` line under `in=add-type-roles`, state `removed type role`, is what shows it — read the log after a deploy ([`docs/migration.md`](migration.md) → What the reload adds, and what it reports). A denied palette no longer fails the parent list: `allowed-values` catches the permission error per field and returns an empty palette (key present, value `null`), logging `palette suppressed` — see [Overriding defaults on built-in types](#overriding-defaults-on-built-in-types).

17. **Most DDL changes never reach an existing table; only a new nullable column, an index addition and the row-resource delete trigger do.** The first `set-model` after image start skips `reset-tables` (guarded by `*compiled-model*` being nil), so a type whose table already exists in a persistent DB keeps that table and `create-tables` reconciles it with the model. **Added:** a new nullable field's column, with its `:default` and, for `:target`, its foreign key — rows intact; and an index the model declares and the table lacks. The third add is that trigger: `dui_delete_row_resource` is created on every table whose rows own a resources row and that lacks it, once per table per pass, its function created or replaced before the loop (`row-resource-owner-p`, `ensure-delete-row-resource-trigger`), so a database that predates it — a restored older dump included — regains it at the next pass; a trigger that stands is never rewritten, a disabled one included, and the statement in `docs/migration.md` → Row-resource delete triggers is how that is found. Row triggers fire on DELETE alone: `DROP` and `TRUNCATE` do not reach them, and `SET NULL` deletes no row. Index DDL is the exception because it is idempotent: the identity index and the sort indexes are `CREATE [UNIQUE] INDEX IF NOT EXISTS`, and `create-tables` runs them on every pass (`ensure-indexes`, after the column adds, once the existence probe confirms the table stands), so an index the model gained — the sort index of a field that just got `:sortable t`, for example — appears on an existing table at the next pass: the next process start, or `heal-model`. Healing is add-only and name-keyed: an index that exists under that name is never rewritten (the old single-column identity index outlives a widened identity key), and a statement naming a column the table still lacks — a `:not-null t` field the pass left for hand SQL, for instance — is logged at debug level (`ensure-indexes`, state `index skipped`, with the DDL and the error) and skipped, never a boot failure. **Reported, never applied** (and no longer silent): `create-tables` returns `(:added … :drift …)` — `set-model`'s second value, `heal-model`'s return value — and logs each drift entry as a warning. One built-in column is the named exception to the never-change-a-type rule: `usage.usage_when`, text before the caller time zone work and a timestamp after it, is converted in place (`ensure-usage-when-timestamp`, `docs/migration.md`), and the database clock is not healed here at all — `init-database` pins it to UTC before any table work. What is reported: a `:not-null t` field, even with a default; an author column whose type or nullability the model changed; a dropped field's leftover column; `:unique t` on a column without its single-column unique index — a `:unique t` field just added gets its column but not its index, which stays hand SQL, since index healing covers the identity and sort indexes and not a `:unique t` constraint; a foreign key that is missing or shaped differently; and an identity index that stands mis-shaped — a widened identity key, for instance: reported, never rebuilt — while one that is merely absent is created in the same pass, provided its columns stand. Existing-column default expressions are not diffed (Postgres rewrites what it stores, so a textual compare would warn forever): a changed `:default` on an old column is hand SQL, and unreported. The seven RBAC-owned base tables are neither reconciled nor reported; only their indexes are healed. `hard-reset` doesn't help with what is reported: base tables are truncated, not dropped, and the `:force` reload nils `*compiled-model*` again. Recover with the hand SQL each entry's `:hint` names, or by dropping the table and re-running `create-tables` when its rows are disposable — that advice is for columns and constraints only; a missing index needs neither, so restart the process or call `heal-model`, and never drop a table to gain one. Every kind is listed in `docs/migration.md` → What the reload adds, and what it reports. Related post-MVP item: idempotent database initialization. Ordering within the walk is dependency-aware: `create-tables` creates tables in FK-dependency order (`type-ddl-order`), not declaration order, so a type may target a later-declared type; a dependency cycle among types whose tables are absent is a DDL-time `report-e` naming the cycle.

18. **Empty values on the wire.** Internally a missing value is Lisp nil, which `plist-to-json` renders as `[]` by default. Record values on `/api/list`, `/api/item`, and `/api/value` are converted at the REST edge: a scalar field's nil goes out as `null`, a list-valued field's nil (`:type :list`, `:join-table`, `:agg :list` / `:distinct`) stays `[]` (`docs/rest.md` → Data retrieval). Other payloads with an unregistered nil key still emit `[]` (e.g. the unread top-level settings in `/api/info`, the action result's `message`), so a client must not treat `[]` as a present value.

19. **Credentials and the log.** A `:password` field's value and the built-in Secrets value (`:secrets :value`) are redacted from every log line of severity `info` and above: as record values (`:data`), as lookup values (`/api/value-id`), and in `filters` — a filters parameter naming a credential field is logged whole as `<redacted>`, on the access line's URI and on an error line's details. Validation messages (`validation-error-string`, `valid-value-type`, `valid-filter`) do not echo such a value either. The rule reads the model, not patterns: a credential stored in an arbitrary custom `:text` field is not automatically recognized and is logged as ordinary data, and `DEBUG` (development, tests) logs every value. See [docs/cli.md](cli.md#log-severity).

---

## Quick key index

**Top-level:** `:title` `:publisher` `:name` `:version` `:domain` `:domain-stg` `:repl` `:guest-allowed` `:guest-auto` `:api-roles` `:landing-page` `:new-roles` `:usage` `:types`

**Type:** `:table` `:create` `:update` `:delete` `:display` `:type-roles` `:visible-only-to` `:default-sort` `:title-field` `:author-field` `:keywords-field` `:featured-link-field` `:views` `:fields` `:list-form` `:add-form` `:update-form` `:view-form` `:tree` `:is-leaf` `:parent-type` `:fs-backed` `:user-setting` `:suppress-roles` `:category` `:base` `:built-in` `:internal` `:is-joiner` `:rollup` `:grain` `:filter` `:page` `:of` `:hide-tab` `:page-description` `:page-description-open` lifecycle slots

**Form:** `:fields` `:hide-list` `:children` (`:view-form` only)

**View:** `:tables` `:scope`

**Field:** `:type` `:ui` `:column` `:default` `:not-null` `:unique` `:identity` `:compose` `:required` `:validations` `:source` `:source-all` `:join-table` `:target` `:write-to` `:autofill` `:force-sql-name` `:path` `:action` `:sortable` `:searchable` `:default-from` `:css-value` `:primary-key` / joiner `:reference`

**UI:** `:label` `:widget` `:open-label` `:read-only` `:hide-label` `:help` `:precision` `:options` `:table` `:filter-with` `:enabled-when` `:directory-type` `:caption` `:hidden-by-default`

**Source:** `:view` `:table` `:column` `:agg` `:scope`

**Write-to tags:** `:table` + target fields mapped to `:this` \| `:user` \| `:value`

**Field types:** `:text` `:password` `:real` `:integer` `:boolean` `:uuid` `:timestamp` `:list` `:file` `:button`

**Aggs:** `:first` `:list` `:distinct` `:count` `:avg` `:sum`
