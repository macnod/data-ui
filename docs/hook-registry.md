# Hook Registry

All custom logic in Data UI (validation, lifecycle, and actions) attaches via hooks that reduce to one of three calling contracts. The registry is the curated, parameterized vocabulary that makes hooks expressible as pure data (no raw code required), enabling the AI / no-code / hosted tier.

Source: `lisp/model.lisp`, section "Hook Registry".


## Three Contracts, One Registry

The registry holds entries of three kinds. The kind discriminant determines which contract the factory's returned function must conform to.

### Validation contract

```
(lambda (type-key field-key value user) → nil | error-string)
```

- **Returns** `nil` when the value is valid, or a human-readable error string when it is not.
- **Invoked** per-field by `validate-field-internal` (backend.lisp), which loops over the compiled `:validations` list for the field and collects all non-nil results.
- **Never signals.** Returning a string is the failure path; the caller aggregates.
- The same functionp pass-through exists here: a bare `#'fn` in a `:validations` list is resolved verbatim (`v-email`-shaped helpers are the precedent). The registry is the author surface; base-model types use it without registering. (The one former instance, `v-styling-slot` on `:styling`, was replaced by a static `:ui (:widget :select :options …)` — `compile-validations` auto-attaches `v-options` from `:ui :options`, so the vocabulary check became data, not code.)

### Lifecycle contract

```
(lambda (type-key data user &key id roles record) → nil | plist)
```

- **Returns** drive the **data-effect contract**:
  - `nil` → no change; `data` is passed through unchanged.
  - plist → keys are **merged** into `data` (hook-supplied keys overwrite existing ones). Only pre-create and pre-update hooks may affect the write; post-hook merges are accepted but have no downstream write target.
  - any other non-nil value → `report-e` (system error).
- **`run-lifecycle-hooks`** returns the (possibly updated) data plist so the caller can use the post-hook data for validation and SQL value extraction.
- **`be-insert`**, **`be-insert-internal`**, and **`be-update`** first validate the caller's data as received (`valid-data` on the raw plist: a key that is not a field of the type is rejected before any hook runs), then run pre-create / pre-update hooks **before** the rest of validation and use the post-hook data for both validation and the SQL write.
- **`full-data`** distinguishes "key absent from data" from "key is nil in data" (sentinel pattern), so explicit nil values returned by hooks are respected rather than overwritten by record fallbacks.
- **Invoked** per-record, not per-field. Receives the full write-data plist, not a single value.
- **Keyword args** carry call-site context:

| Site        | `:id`  | `:roles` | `:record` |
|-------------|--------|----------|-----------|
| pre-create  |        | roles    |           |
| post-create | new-id | roles    |           |
| pre-update  | uuid   | roles    | record    |
| post-update | uuid   | roles    |           |
| pre-delete  | uuid   |          | record    |
| post-delete | uuid   |          | record    |

All six lifecycle slots are compiled at model-compile time into function lists on `*compiled-model*`. The runtime calls them via `run-lifecycle-hooks` (backend.lisp); no registry lookup occurs at runtime. Built-in types may attach base-model function hooks directly — a bare `#'fn` in the `*base-model*` backquote passes through `resolve-hook-form`'s functionp arm (`add-user-setting-rows` on `:users`; `sanitize-styling-value` on `:styling` is the pre-write sanitization precedent, one hook on both `:pre-create` and `:pre-update`; `stamp-saved-view-owner` on `:saved-views` is the same one-hook-two-slots shape, forcing `:user` — the acting user on create, the record's existing owner on update).


### Action contract

```
(lambda (type-key field-key record user
         &key roles status-field set-status data)
  → nil | plist)
```

- **Returns** `nil` for sync completion, or a plist like `(:async t :message "Deploy started")` for async operations.
- **`:keep-open t`** (optional, sync results only): a synchronous hook that changed nothing the edit form must reload adds the key to its result — `(:status "complete" :keep-open t)`, or `(:status "failed" :message "…" :keep-open t)`. The frontend then keeps the edit form open with its unsaved edits and shows the verdict in the button's status companion, instead of closing the form (a `complete` result) or re-opening it from the saved row (a `failed` result, which overwrites the typed values). `be-action` forwards the key on a sync result and only when the hook supplied it: a success comes back as `(:status "complete" :keep-open t)`, a failure exactly as the hook built it, and a hook that omits the key keeps its plist unchanged (`nil` is still `(:status "complete")`). On the wire the key is a JSON boolean (`true` / `false`, never `[]` — `:keep-open` is a registered boolean key in `lisp/plist-json.lisp`). The key speaks only for the form: the companion status column still takes its `running` → `complete` / `failed: <message>` values as for any sync hook. An async result is returned untouched, as before, and the frontend ignores `keep-open` on an async answer. `:check-model` is the shipped hook that uses it.
- **Invoked** by `be-action` (backend.lisp) when a user clicks a `:button` field on the update form.
- **Keyword args** carry call-site context:

| Arg | Meaning |
|-----|---------|
| `roles` | List of the acting user's role names, passed by `be-action`. Load-bearing for the shipped admin-only hooks (`:deploy-model` requires `"deployer"`, `:generate-model` requires `"ai-user"`). |
| `status-field` | Keyword of the companion status column (e.g. `:deploy-status`) |
| `set-status` | `(lambda (message) ...)`; sole way for hooks to write status |
| `data` | Plist of the string-valued form fields the user typed on the edit form (`/api/actions` `data` object). Hooks that need typed input read it (e.g. `:change-password`); others ignore it. Absent payload → nil. A value of a `:timestamp` field is UTC when it reaches the hook: `/api/actions` read the caller's typed wall clock in the caller's zone and handed `be-action` the UTC wire string (`YYYY-MM-DDTHH:MM:SS`), so a hook never sees a caller-local timestamp and must not convert one. |

- Hooks written before `:data` existed still work: author hooks should include `&allow-other-keys` in their lambda lists (the shipped hooks do), and `be-action` only forwards `:data` when the caller supplied it.
- **Status protocol:** the framework sets `"running"` before calling the hook. For sync hooks (no `:async t`), the framework auto-sets `"complete"` on success or `"failed: <message>"` on error. For async hooks, the worker must call `set-status` with a terminal value.
- **Never call** `be-update` or direct SQL from inside an action hook to write status; use `set-status` only. (Writing *other* records — e.g. `:change-password`'s elevated `be-update` on the user row — is fine.)

**Timestamps are UTC on both sides of a hook.** Only the REST edge knows a caller's time zone ([docs/rest.md](rest.md#timestamps-and-the-callers-time-zone)); nothing behind it does, hooks included. What reaches a hook is already the engine's own value: an action's `:data` carries each `:timestamp` field as the UTC wire string, and a record read through `be-rec` / `be-val` holds UTC wire strings for every `:timestamp` field. What a hook writes is taken as it stands, so a timestamp a hook supplies is UTC by meaning — a model's literal (a `:spawn` `:close` value, a `:default`) is the UTC wall clock of the instant meant, never a wall clock in the acting user's zone, and `:now` (`dt:timestamp-string`) is the server's clock in UTC. Rendering an instant in a user's zone belongs to the REST edge alone.

Action hooks are compiled at model-compile time and stored on the compiled field definition as `:compiled-hook`. The runtime calls them via `be-action`; no registry lookup occurs at runtime.


## Registry API

Defined in `lisp/model.lisp`:

| Function            | Purpose                                                |
|---------------------|--------------------------------------------------------|
| `register-hook`     | Register a named hook with kind (`:validation`, `:lifecycle`, `:action`), param schema, factory |
| `get-hook`          | Look up a hook entry by keyword name                   |
| `list-hook-names`   | List registered names, optionally filtered by kind     |
| `valid-hook-params` | Validate a plist against an entry's param schema       |
| `resolve-hook-form` | Resolve a single hook form into a function             |
| `resolve-hook-list` | Resolve a list of forms into a list of functions       |

Registry lookup is **compile-time only.** At runtime, the compiled model holds resolved function lists; no registry access occurs.


## Hook Forms

Model authors can express hooks in two surface forms. All reduce to the same contract before anything runs.

### 1. Keyword (zero-arg registry entry)

```lisp
:validations (:required :email)
```

The keyword names a registry entry with no parameters. The factory is called with no arguments.

### 2. Plist list (parameterized registry entry)

```lisp
:validations ((:max-length :max 20)
              (:in-range :min 1 :max 5))
```

The first element names the registry entry; the remaining plist provides parameters. `valid-hook-params` validates the plist against the entry's parameter schema before the factory runs.

The registry is the sole hook surface form. Raw lambda forms and shell hooks are not accepted. For expert/self-host needs, register a custom hook via `register-hook`.

## Registered Validation Hooks

| Name | Parameters | Behavior |
|------|------------|----------|
| `:required` | none | Rejects empty/nil values |
| `:user-name` | none | Username format: lowercase letters, digits, dashes; starts with a letter, ends with a letter or digit (stricter than the rbac policy that gates login) |
| `:password` | none | Validates password policy |
| `:email` | none | Validates email format |
| `:join-items-exist` | none | Validates join-table references exist |
| `:exists` | none | Validates a referenced record exists |
| `:max-length` | `:max` (integer) | Inclusive string length ≤ max |
| `:in-range` | `:min` (integer), `:max` (integer) | Inclusive numeric range |

Range and length validators are no-ops on empty/nil values. Use `:required` separately to enforce presence.


## Parameter Schema

Each registry entry has a parameter schema: a plist of keyword → type tag. `valid-hook-params` special-cases:

- `:integer`: parsed from integer or numeric string
- `:number`: parsed via `parse-number`
- `:string`: accepted if the value is a string; otherwise `report-ve`

Any other type tag (including `:keyword`, used by `:deploy-model`) is **pass-through**: the raw value is accepted unchanged, with no type check. Missing parameters still signal a validation error (`report-ve`) at compile time.


## Compilation Pipeline

```
model source
  ↓  compile-validations → resolve-hook-list (:kind :validation)
  ↓  compile-lifecycle-hooks → resolve-hook-list (:kind :lifecycle)
  ↓  compile-field (per :button) → resolve-hook-form (:kind :action)
  ↓  resolve-hook-form per hook:
       keyword/plist → registry lookup
       raw function → pass through as-is (internal base-model use)
  ↓
*compiled-model* (holds function lists for validations, lifecycle, and actions)
  ↓
runtime: validate-field-internal / run-lifecycle-hooks / be-action
```

`compile-validations` and `compile-lifecycle-hooks` resolve hook forms at compile time into function lists on `*compiled-model*`. Action hooks are resolved inline in `compile-field` (when `:type :button` and `:action` are present) and stored on the field as `:compiled-hook`. The runtime never touches the registry.


## Lifecycle Hooks

Lifecycle slots are compiled at model-compile time via `compile-lifecycle-hooks` (model.lisp). All six slots are resolved into function lists and stored on the compiled type definition, overriding the raw model values.

| Slot | Base model value | Purpose |
|------|-----------------|---------|
| `:post-create` | `#'add-user-setting-rows` | Creates a per-user settings row on user creation |
| `:pre-delete` | `#'remove-user-setting-rows` | Cleans up settings row on user deletion |
| `:pre-create` |   |   |
| `:post-delete` |   |   |
| `:pre-update` |   |   |
| `:post-update` |   |   |

### Runtime invocation

All call sites use `run-lifecycle-hooks` (backend.lisp), which iterates the compiled function list, calls each hook with the unified contract, merges any plist return values into `data`, and returns the updated data plist:

```
(run-lifecycle-hooks hooks type-key data user
  &key id roles record) → updated-data
```

Call sites:

| Function | Slots invoked |
|----------|--------------|
| `be-insert` | `:pre-create` (after the caller's data is validated as received; before the rest of validation and the write), `:post-create` (after write, with `:id new-id`) |
| `be-insert-internal` | `:pre-create` (after the caller's data is validated as received; before the rest of validation and the write), `:post-create` (after write, with `:id new-id`) |
| `be-update` | `:pre-update` (after the caller's data is validated as received; before the rest of validation and the write), `:post-update` (after write-through) |
| `be-delete` | `:pre-delete` (before write), `:post-delete` (after write) |

### Surface forms on lifecycle slots

Same as validation: both forms are accepted:

```lisp
;; Keyword (zero-arg registry entry, :lifecycle kind)
:post-create :my-hook

;; Plist list (parameterized registry entry)
:post-update (:my-hook :param value)

;; List of hooks (both forms may be mixed)
:post-create (:hook-a (:hook-b :param 1))
```

Internal base-model lifecycle hooks use compiled function references (`#'foo`) which pass through `resolve-hook-form` as-is. This is an internal mechanism, not a model-author surface form.

### Registered Lifecycle Hooks

| Name | Parameters | Behavior |
|------|------------|----------|
| `:compose-string` | `:format` (`:string`), `:into` (`:keyword`) | Builds a string from a template and merges it into `data` under `:into`. See below. |

#### `:compose-string`

Composes a string from field values and stores it into a destination field — the foundation for derived/computed identity fields.

```lisp
:pre-create (:compose-string
              :format ":first-name :middle-name :last-name"
              :into :full-name)
```

**Parameters:**

| Param | Type | Meaning |
|-------|------|---------|
| `:format` | `:string` | Template string with `:field-key` placeholders |
| `:into` | `:keyword` | Destination field keyword (must be an existing field) |

**Format language:**

- Placeholders are bare keyword tokens in the string: `:first-name`, `:last-name`, etc. They are **not** CL `format` directives.
- Each placeholder is replaced by the string value of the corresponding key in `data`.
- Missing, `nil`, or `:null` placeholders become empty string.
- Whitespace is collapsed (runs of spaces → single space) and trimmed.

**Compile-time validation:**

- Every placeholder in `:format` must name an existing field on the type.
- `:into` must name an existing field on the type.

**Runtime:** the hook returns a plist `(:<into> "composed string")`, which `run-lifecycle-hooks` merges into `data`. Because pre-create and pre-update hooks run **before** the rest of validation and SQL extraction, the composed value is validated and written like any author-supplied value.

**Field-level `:compose` sugar:** the `:compose` field attribute is syntactic sugar that expands into `:compose-string` forms on both `:pre-create` and `:pre-update`. See `docs/model-reference.md` → Identity fields.


## Action Hooks

Action hooks attach to `:button` fields and execute when a user clicks the button on the update form. They are resolved at model-compile time inside `compile-field` (model.lisp) via `resolve-hook-form`. The resolved hook function is stored on the compiled field definition as `:compiled-hook`.

### Field authoring

```lisp
:deploy
(:type :button
  :ui (:label "Deploy Model" :widget :button)
  :action (:deploy-model :field :model))
```

- `:type :button`: no storage column.
- `:action`: a single registry form `(:keyword args...)`.
- `:action` is valid **only** on `:type :button` (compile-time error otherwise).
- `:ui` should include `:widget :button` so the frontend renders a control (the compiler does not enforce it; a missing widget defaults to `:textbox`).

### Status field (auto-synthesized)

Each `:button` field gets a companion `:<field>-status` column:

| Property | Value |
|----------|-------|
| Type | `:text` |
| Column | `t` |
| Default | `"idle"` |
| Not-null | `t` |
| UI | `(:label "<Button> Status" :widget :textbox :read-only t)` |
| Source | `(:view :main :column <status-key> :agg :first)` |

Status writes go through `be-set-field-value` only (the action path). The field is read-only in the UI.

Status vocabulary: `idle` → `running` → `complete` | `failed: <reason>`.

The compiler auto-includes the status field on `:update-form` when the button is listed there. If the status key already exists as an author-declared field, compilation fails.

### Placement

Buttons appear on the **update form only**. `fe-fields` excludes `:button` fields from `:list-form`, `:add-form`, and `:view-form`.

### Runtime invocation

`be-action` (backend.lisp) is the sole runtime entry point:

1. Validates type, record, field is `:button` with a compiled hook.
2. Checks record-level `update` access (the row's own resource; base types degenerate to the type resource, except a base `:user-setting` row, which only its own user and admin-role holders may act on).
3. Reads current status; rejects if `"running"` (in-progress guard).
4. Sets status to `"running"` via `be-set-field-value`.
5. Calls the hook with the action contract, passing `:data` (the posted form values — a `:timestamp` value already converted to UTC by the REST edge) when the caller supplied it.
6. Sync success → sets `"complete"`. Sync error → sets `"failed: <msg>"`. (A result plist with `:status "failed"` is also treated as sync failure.) A sync result carrying `:keep-open t` has that key forwarded to the caller on both verdicts (see [Action contract](#action-contract)).
7. Async (`:async t` in result) → returns immediately; worker sets terminal status via `set-status`.

REST endpoint: `POST /api/actions` with `{"type", "id", "field"}` and an optional `data` object of form values.

### Registered Action Hooks

| Name | Parameters | Behavior |
|------|------------|----------|
| `:check-model` | `:field` (keyword) | Synchronous, roleless syntax check — the front half of `:deploy-model` with none of its consequences. Reads model text from `:data`'s `:field` when that key is there (the text the user typed on the edit form, saved or not), else from the saved record's `:field`. A present blank (`""` or JSON `null`) is the user's text and fails as `model text is empty`; only an absent key falls back to the saved copy. Runs the text through `validate-deploy-model-text` — the validator `:deploy-model` and `:generate-model` call: a closed-vocabulary read, then `validate-model` — in-process, with no thread, no role check, no write to the model field and no deploy. Returns `(:status "complete" :keep-open t)` or `(:status "failed" :message <the validator's message> :keep-open t)`; `be-action` owns the companion status as for every sync hook. **Compile-time validation** (`valid-check-model-params`, called from `compile-field`'s button branch beside `valid-spawn-params`): `:field` must name an existing field of the declaring type whose `:type` is `:text` — a text column, or a text field with no column; the registry factory checks only that `:field` is a keyword, since no type reaches it. A model that passes Check can still fail a full deploy: Check runs the validator Deploy runs before its handoff, not the top-level settings or the later compile stages. Headless use (a script or a CI job) goes through the same hook: `docs/examples/check-model.py`. |
| `:deploy-model` | `:field` (keyword) | Requires the `"deployer"` role (else `(:status "failed" :message "deployer role required")` before anything else). Reads model text from the record's `:field`, validates in-process via `validate-model`. On validation failure returns `(:status "failed" :message …)` immediately (no worker). On success spawns an async worker that writes the model to a UNIQUE `models/local/deploy-incoming/<token>.lisp` in its loaded checkout (exclusive create; a `<token>.registry` record sits beside it — see [Model Bank's deploy handoff](#model-banks-deploy-handoff)), shells out to `scripts/data-ui deploy` with `MODEL_FILE` pointing at that file, and records the admin password in `:secrets`. Returns `(:async t :message "Deploy started")`. The hook deploys to the host Model Bank runs on (evo-x2) — never to prod-2; Model Bank, staging, and demos stay on evo-x2 by design. |
| `:generate-model` | `:description-field` (keyword), `:model-field` (keyword) | Requires the `"ai-user"` role and a non-empty description. The system prompt is `docs/model-reference.md` **plus a `# Examples` section carrying every top-level example model from `models/` verbatim** (house idiom; `models/test/` and `models/local/` are excluded by construction; one system string on the wire, part 2 opening under the `# Examples` markdown heading — NUL-free since the 2026-09-27 `u:slurp` fix in dc-eclectic). The user message carries a non-empty `:model-field` value as advisory prior art (blank/absent → omitted; erase = fresh start). Before spawning the worker, the hook persists the description/model fields from the action `:data` payload (browser form state, saved or not) via `be-update` as the acting user — exactly those two fields, nothing else; a nil `:data` (programmatic `be-action`) skips the update and reads both fields from the record. Reads LLM config (base URL, model, API key) from the admin `llm-config` secret; spawns an async worker that calls the LLM (OpenAI- and Anthropic/GLM-style responses supported), cleans the response, validates it via `validate-model`, and writes it into the record's `:model-field`. Each real LLM call also writes its full prompt (system + user message, model, temperature, record name, timestamp) as one org-mode file to `/data/k8s/data-ui/generate-log/<app>-<record>-<ts>.org` — level-1 org headings for the former JSON keys; under `* system-prompt`, two level-2 children mirroring the parts: `** Model Syntax Reference` (markdown src block) and `** Examples` (framing prose + one lisp src block of all demos), both org-comma-escaped (best-effort — a logging failure never fails Generate; test runs with the LLM override stay silent). **Validation-failure capture:** when the field is empty or its first line is a `;; failed: ` marker, the failed model is written into the field with a one-line `;; failed: <error>` first line (error next to the artifact); a working model is never clobbered — erase the field to opt into failure capture. Returns `(:async t :message "Generation started")`. |
| `:spawn` | `:close` (plist), `:clear` (list) | Closes the record the button sits on and inserts a fresh successor (template→instance completion). Sync. See below. |
| `:change-password` | none | Self-service password change, hosted on the built-in `:settings` type (every user holds the `settings` role; guest deliberately does not). The form fields it reads: `:current-password` renders `:widget :password-read` (type an existing secret) and `:new-password` renders `:widget :password-new` (set a stored secret, with confirmation box). Reads `:current-password` / `:new-password` from `:data` (the posted form values); blank, nil, or absent → `(:status "failed" :message "Current and new password are required")`. Gates: the row gate first — `be-action` refuses another user's press on a `:settings` row before the hook runs, through the ownership arm of `user-allowed-resource` for base `:user-setting` rows — then old-password verification via `a:login`, new-password validation via `a:valid-password-p`. The hook's own-row check (`record.user` display name = acting user) stays behind the row gate as a belt, pinned by calling the compiled hook directly. Writes via `be-update` on `:users` as `"admin"` (the `:tokens` carve-out precedent), reusing the canonical hash/salt/blank-keep path — the hook never hashes itself, so an admin-reset variant later cannot silently salt with the wrong user. Sync. The `:current-password` / `:new-password` fields on `:settings` are no-column form fields: a plain Save can never persist them; only the button changes a password. Known limitation (MVP): no token/session invalidation on password change. |

#### `:spawn`

The recurring-instance pattern: completing a chore, ticket, or inspection round leaves durable history and produces a fresh open instance in one click. The instance is its own template — the hook copies the record it sits on (self-template; a separate template type is post-MVP).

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

**Parameters:**

| Param | Type | Meaning |
|-------|------|---------|
| `:close` | non-empty plist, field → value | Written to the /old/ row (history). Reserved values: `:now` (hook-run timestamp, `:timestamp` fields only) and `:user` (acting user's name; wrapped in a list on M2M list fields — the write /replaces/ the join list). Any other value is a literal checked against the field's type at compile time. `:now` is the server's clock in UTC (`dt:timestamp-string`), and a `:timestamp` literal is an internal value the backend writes as it stands: the UTC wall clock of the instant meant, never a wall clock in the acting user's zone — the backend converts nothing ([docs/rest.md](rest.md#timestamps-and-the-callers-time-zone)). |
| `:clear` | non-empty list of field keys | Omitted from the new row's insert so their declared `:default` applies (instance scratch state). |

**Copy semantics:** everything else — every non-base, non-button, non-status column and M2M field — is copied to the new row. The walk is over the compiled field list, never the raw record plist (`:id`, `:roles`, timestamps cannot leak).

**Compile-time validation** (`valid-spawn-params`, called from `compile-field`'s button branch): fields in `:close`/`:clear` must exist, be column or M2M fields, and not be buttons, status companions, or base fields; literal close values must pass the field's type predicate; `:now` only on `:timestamp`; no field in both lists; and every `:unique t` / `:identity t` field must be in `:clear` (a copied unique value can only collide). A spawnable type's identity field should carry a dynamic default — `:type :uuid :identity t :default :generate-uuid` — so cleared successors never collide.

**Runtime:** close via one `be-update` (lifecycle hooks, validation, write-through all fire), then insert via one `be-insert` as the acting user (create permission required; RBAC role assignment identical to a manual Add). The new row inherits the old row's resource roles, so the successor is exactly as visible as the record it replaces. Sync: the hook returns nil and `be-action` sets the status column to `complete`.

**Failure mode** (no transactions — standing MVP caveat): close first, insert second. Insert failure → the old row stays closed with no successor; the button is re-runnable (re-close restamps the close fields and the insert retries). Note `be-action` checks *update* permission only; `be-insert` still requires *create* — a user with update but not create lands in the closed-no-successor bucket. The status column records the attempt either way.

**Status vs domain truth:** the synthesized `<button>-status` column is operational (complete = closed & respawned); history views filter on the real `:completed` field, not on status.

**Double-run guard (`:ui :enabled-when`):** the example gate above is load-bearing — without it, a second click on an already-completed row re-closes the old row (overwriting `completed-at` / `completed-by` history) and inserts a duplicate successor, double-counting any rollup over the closed rows. The gate targets the *status companion*, not the `:completed` boolean: `(:complete-status :ne "complete")` disables only after a successful run, while a `"failed: …"` status keeps the button live (the re-run recovery path below depends on that). Gate semantics, operator set, and the fail-closed rule: `docs/model-reference.md` → `:ui` subkeys → `:enabled-when`. The backend enforces the same condition in `be-action` (before `"running"` is stamped), so the API path is covered even where the disabled UI is not.


## Model Bank's deploy handoff

The `:deploy-model` worker never writes the stable `models/local/<name>.lisp`; that copy belongs to the production deploy's promotion step. Instead, each worker:

- writes its validated text verbatim (byte for byte as `read-model-text` validated it) to `models/local/deploy-incoming/<token>.lisp` — the token is random, the create is exclusive (a same-directory temp file opens with `:if-exists nil`, then renames), and no worker ever mutates another's input;
- creates a `<token>.registry` record beside it: `key=value` lines, no quoting, comments, or blank lines, every key present, in this order — `state` (`pending` / `ready` / `done`), `token`, `worker-pid`, `child-pid` (the script's PID; `-` only when `pending`), `path`. Every write (create, child-PID update, done ack) is a same-directory temp file plus rename. The record is never in a Docker context — production build contexts are fresh `git archive` trees;
- spawns the script **without pipe deadlock**: `deploy-model-run-script` uses `uiop:launch-program` (no wait), records the child PID (state → `ready`), then waits. stdout/stderr go to two private temp files under `(uiop:temporary-directory)`, then are slurped and deleted — never `:output :stream` pipes read after exit, which block forever past the 64 KiB pipe buffer while the status stays `running` and the production lock is held. The environment contract is verbatim: `:environment` replaces the whole environment with `(cons "MODEL_FILE=..." (sb-unix::posix-environ))`, carrying the host application's Docker credentials;
- on exit writes `done`, removes its own incoming file, then its record, in that order.

On the production side, the outer deploy snapshots and SHA-256-verifies the handoff, installs its own candidate in the production checkout's `models/local/deploy-incoming/` under the production lock (moving any leftover to `orphaned-candidates/` first — never deleting it), and promotes it onto the stable `models/local/<name>.lisp` only after rollout plus both health gates; failures after rollout began leave a recovery record with the exact delete command. See [deployment.md](deployment.md) → VIP Deploys.

**Startup reaping.** `reap-deploy-incoming-orphans` runs in `main` between `(init)` and `(set-model)`, and in the named REPL after `(init)` — before the application HTTP server accepts requests and before the REPL prompt (Swank is already listening by then, which is intended: it is an operator channel). The registry is per checkout and every staging profile reaps it, which is intended. The reap is a silent no-op when `deploy-incoming/` is absent, tolerates `ENOENT` from concurrent reapers or the owning worker (two profiles booting together both succeed), and applies the liveness rule: `/proc/<pid>` existence in any state (zombie included) means live, and every ambiguity — including PID reuse — errs toward "live", which retains and reports. Reap rule: `done`, `pending` with a dead worker, or `ready` with a dead child authorizes removing the incoming file, then the record, in that order. Unrecognizable records and stray incoming files are retained and reported, never reaped; a stale temp file is removed only together with its token's reapable record. `staging modelbank-orphans` is the read-only report (one line per orphan: path, state, reason); operator-only remediation per entry.

**Why restarts are supervised.** Model Bank's workers are threads sharing one PID; under `dataui@.service`'s `KillMode=control-group`, a unit stop, restart, or crash kills the whole cgroup — including any in-flight deploy script. That is why `staging update` quiesces Model Bank (unexpose + drain, never restarting it) and activation is its own supervised verb (`staging activate-modelbank`). The drain polls `rt_models.model_deploy_status` / `rt_models.model_generate_status` for `'running'` rows (`be-action` sets the status before spawning the worker, and admission is HTTP through the HAProxy route, so once the reload cuts the route the set only shrinks); a failed query is a failed drain, never empty, and a stranded row is never reset — it needs an operator. Automatic reaping covers only provable completion; recognized completion does not bound ambiguous retention. `model_check_status` is deliberately not in that query: `:check-model` runs synchronously inside the request, so no thread or subprocess outlives it.

## MVP Caveat: No Transactional Guarantees

Lifecycle hooks and action hooks are **not** transaction-wrapped with the primary write. A failing hook fails the operation **without rollback** of the primary write or earlier hooks. Transactions and rollback are deliberately deferred to post-MVP. Design hooks with that future boundary in mind; never assume atomicity today.

Action hooks have an additional caveat: if the process restarts while an async action is `running`, the status remains `running` forever. There is no job queue or reconciler in MVP. An operator must reset the status manually.
