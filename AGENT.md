# Data UI – Agent Overview

Data UI compiles a small nested-plist model into a complete RBAC-backed application (PostgreSQL + generic backend + REST API + React frontend). The model is the DNA of the app; the compiler guarantees the expansion is consistent. Tagline: "Your whole app, in an email."

Consequence for agents: the model format is an **API for a non-human consumer**. An AI does not write arbitrary code into a Data UI app — it selects from a defined vocabulary (the hook registry) and fills parameters.

## Where to Look (read before acting)

Detail lives in the docs, not here. Consult the right one before touching the corresponding area:

- **Framing, thesis, two tiers, goals, marketplace, current status, the MVP milestone** → `README.md`
- **Model vocabulary** — every top-level key, type key, field key, `:ui` subkey, forms, views, write-through, rollups, trees, join tables, known gaps → `docs/model-reference.md` (read before editing any model or fixture). M2M list fields: join-table row-display `:source :agg` is `:distinct` (`:list` there is a compile error; omitted `:agg` defaults to `:distinct`).
- **Hooks and the registry** — all three contracts, registry API, action hooks, the no-transactions caveat → `docs/hook-registry.md` (read before authoring any hook or touching hook code)
- **REST endpoints** — all routes with parameters → `docs/rest.md`
- **Deployment** — every step, traps, admin password location, TLS, off-site S3 backups (six per-app backup scripts, three on each production site), the two production sites (evo-x2 + prod-2: site identity, the registry cache, `cutover`, the move runbook, the failure ladder and `rebirth`, the golden AMI, snapshots, the budget), troubleshooting, clean-slate recovery → `docs/deployment.md`; session-by-session history in `~/.debug/deployment-work.md`. Environments (development / staging / production, `:domain` vs `:domain-stg`) are defined in its "Environments" section — read it before any deploy / expose work.
- **CLI verbs** — `scripts/data-ui` (repl, db, psql, profile, tests, deploy, deploy-from-modelbank, delete, deploy-bootstrap, traffic, snapshot, `e-demo` / `demo`, `staging update` / `activate-modelbank` / `modelbank-orphans`, host profiles, environment variables; routine staging verbs route to the staging checkout) and `scripts/publish-data-ui` → `docs/cli.md`. `scripts/README.md` is a stub pointing there.
- **Snapshots** — grammar, save/restore semantics, prerestore slots, password re-stamping → `docs/snapshots.md`. **Migrations** (changing a model whose data must survive: snapshot → fresh REPL → restore → `set-model` → hand SQL; `heal-model` vs restart; the backlog plans-M2M worked example) → `docs/migration.md`. Read migration.md before editing any model against live data or reasoning about restore-then-reload ordering.
- **Restoring a snapshot into a backlog item's own app** (a clone under `/data/driver/`) — one command by hand, `restore-item-snapshot <agent-config> <item-slug> <snapshot>`; the bare `item start --from` cannot read the pool as the loop user → `docs/cli.md` → *Item environments*
- **Lisp style and error reporting** — `u:` preference, small functions, `report-e` / `report-ve`, `valid-*` naming → `docs/lisp-style.md` (read before writing any Lisp: tests, helpers, or engine code with permission). When dealing with `report-ve` (or `report-e`), read the macro documentation in `lisp/aux.lisp` first — the tilde-prefixed var-spec convention is easy to misread as a typo and both macros signal (they do not return).
- **Dead-code decisions** — `docs/model-accessors.md` (check before removing anything that looks unused)
- **Styling** — the runtime stylesheet (`:styling` `stylesheet` slot), the sanitized `:html` widget and the SPA's selector contract (context attributes, `dui-` classes, `data-dui-control`) → `docs/styling.md` (read before touching `lisp/html-field.lisp`, `lisp/stylesheet.lisp`, the generated markup in `web/src/App.tsx`, or the shell's structure: the contract names are held together by `tests/css-interface-tests.lisp`)
- **Ops scripts** — host-side machinery lives in `ops/` (see `ops/README.md`): the demo-profile units and reset, the six per-app S3 backup scripts (`~/bin/<app>-backup` symlinks into the site's production clone), and the prod-2 set (`prod-2-aws.sh`, `prod-2-host.sh`, `prod-2-dns.sh`, `prod-2-haproxy.cfg`, `prod-2-prune.*`) — read `ops/README.md` before touching any of them.
- **Backlog** — the production Data UI Backlog app (`backlog.demo.data-ui.com`) — see *Feature and Issue Tracking* below
- **Model Bank** — the model catalogue (`modelbank.demo.data-ui.com`): read and change it through the global `modelbank-api` skill, which holds the two rules for a model's code — it is never updated without a note first carrying the old code, and Model Bank holds the latest code of every model: a deployment of a canonical model writes its row itself (`scripts/lib/modelbank.sh`, after the health gates), and a deploy made from a file is followed by an agent bringing its row to the deployed code
- **Demo video suggestions** → `~/workbench/video-plan.org` — running list of beats to capture (shots, pauses, points to land). Video work starts December 15; whenever a moment in the UI or flow would demo well, add it there.
- **Mel's app** → `~/workbench/mels-app/notes.org` — the film continuity tracker (first expressly requested app): schema with settled decisions, in-flight work, deployment story, seeding policy, checklist. Ops beside it in `~/workbench/mels-app/` (loading-runbook.org, runner, acceptance). Read before any "Mel's app" work.

## Key Architecture

- **List and record hydration** — [performance measurements and guest benchmark](docs/performance.md), including how to distinguish segmented reads from the legacy aggregate fallback.
- `lisp/model.lisp` – model compilation and the RBAC base model (`*base-model*`); `heal-model` — idempotent schema/RBAC re-sync for a live image (the tail of `set-model` without the table drops)
- `lisp/backend.lisp` – backend functions (`be-list`, `be-insert`, `be-update`, `be-delete`, `be-action`, `be-landing-page`, ...)
- `lisp/public-pages.lisp` – request-time public renderer and routes (`/p/`, `/p/files/`, `/sitemap.xml`, `/robots.txt`, the `:public-url` wire key); pure render functions plus one thin Hunchentoot adapter; the styling sanitizer (`sanitize-styling-html`, the `cl-sanitize-html` policy plus the authoritative pass) lives here too
- `lisp/rest.lisp` – REST API layer (Hunchentoot handlers)
- **`:type-roles` vs row roles — two different resources.** `:type-roles` exist because a row that does not exist yet has no resource to check, and they answer who may create one. They do not decide access to an existing row, and they are not copied onto new rows. Read [`docs/roles.md`](docs/roles.md) before reasoning about either.
- `lisp/predicates.lisp` – type/field predicates; `:button` field type
- `lisp/database.lisp` – database initialization and table creation
- `lisp/aux.lisp` – helpers (`report-e`, `report-ve`, path utilities)
- `lisp/plist-json.lisp`, `lisp/deployment.lisp`, `lisp/startup.lisp`, `lisp/data-ui.lisp`, `lisp/data-ui-package.lisp`, `lisp/eval-safely.lisp` – guarded eval helper (safe `eval` returning output/values/error strings; never enters the debugger)
- `models/` – example models, one per file (e.g. `todos.lisp`, `modelbank.lisp`, `widgets.lisp`), each a bare model plist. Load with `(set-model "todos")` — bare file name, no path, no `.lisp` extension. Test fixtures under `models/test/`; `set-model` checks `models/` first, then `models/local/` (VIP deploys, gitignored, shadows same-named fixtures), then falls back to `models/test/`. `list-models` returns top-level models only.
- `web/` – React frontend (Vite + TypeScript), intentionally minimal and schema-driven: consumes `list-form` / `add-form` / `update-form`, `records`, and `allowed-values` from the API
- `tests/` – FiveAM suites (30+ files: `predicate-`, `backend-`, `rest-`, `scoping-`, `action-`, `hook-registry-`, rollup, M2M, compose, sortable/searchable, guest/api-roles, generator, ...; see `data-ui.asd`) plus `helpers.lisp` and `model-template.lisp`

Non-frontend code is SBCL Common Lisp, written by a human.

- **New asd dependencies must also go in the `Dockerfile`.** The image installs libraries one `ros install <project>` per line; that list is not derived from `data-ui.asd`. The deploy compile gate runs on the host SBCL (where Quicklisp hides gaps), so a missing entry surfaces only ~4 minutes into a deploy, at the image-build smoke load (`Component X not found, required by data-ui`). Install *project* names, not system names: `3bmd` covers the `3bmd-ext-*` systems, but `colorize` (required by `3bmd-ext-code-blocks`) is a separate project — verify against the asd files in `~/.roswell/lisp/quicklisp/dists/quicklisp/software/`.
- **The Dockerfile pins the Quicklisp dist** (`ARG QUICKLISP_DISTINFO_URL`, an archived release's `distinfo.txt`, today 2026-01-01 — the dist the deploy hosts carry too), so an upstream Quicklisp release cannot break a build. The two "Quicklisp dist pin" `RUN` lines are mirrored in the AMI bake (`host_base` in `ops/prod-2-host.sh`) and in CI (`.github/workflows/ci.yaml`: part 1 is the step before the Roswell action, whose sbcl-bin install bootstraps Quicklisp, and part 2 the step after it), each parsing the ARG out of the Dockerfile; a shell test holds the three copies together. A new `ros install` line still pins nothing by itself — it resolves from whatever dist the pin names. Never point the ARG at the rolling `quicklisp.txt`; never drop `--disable-debugger` from the pin `RUN`; never run the pin by hand on a populated Quicklisp (`:replace t` deletes the installed releases); moving the pin is a deliberate, separate change (`docs/deployment.md` → step 7), never part of a dependency addition; and the pin closes the Quicklisp variable only — the base images, `apt upgrade`, and the `macnod/*` clones still float.

## Interaction Conventions

- The React frontend in `web/` was built with AI assistance; future frontend work will also involve AI.
- Do not refactor, clean up, or "improve" Lisp code unless explicitly instructed.
- Before any code is written, a thorough discussion of the goals must happen.
- Some functions with no in-codebase callers are intentionally retained; see `docs/model-accessors.md` before removing "dead" code.
- Prose in `.md` and `.org` files (docs, backlog items, plans) is never hard-wrapped: one paragraph per line, one list item per line — a newline ends a paragraph or a list item, never a sentence fragment; viewers wrap for display. See `~/r/elisp/ai/global.md` → Prose Line Length.
- **"Data UI sites" means the sites that Model Bank lists** — the deployed apps in its `models` type, each row carrying its `:app-url`. This is *not* the docs' "sites", which are the two production *machines* (evo-x2, prod-2 — `docs/deployment.md` → Two Production Sites); when Donnie says "sites" about apps, he means the Model Bank list.
- **"Public pages on public Data UI sites"** means the home, about, work-with-me, contact, and other pages of those sites, as well as the articles and posts on data-ui.com, Model Bank, and Second Take — included even when the content has not actually been published yet (unpublished drafts count).
- Emacs buffers visiting project files typically run `auto-revert-mode` + `auto-save-visited-mode`. Agent-side edits to a file whose visiting buffer is **unmodified** are safe — auto-revert syncs it within seconds. A **modified** buffer is the hazard: auto-save-visited writes it back over the disk edit. Before editing any file that has a live Emacs buffer (e.g. `docs/model-reference.md`), check with the helper (in `~/r/elisp/dc-ai.el`), and if it returns non-nil, flag it to the human instead of editing:

      (eval "(ai-buffer-edit-hazard-p \"PATH\")") ; nil = safe, t = flag it

  The helper exists because the obvious inline forms are traps: `(buffer-modified-p (find-buffer-visiting PATH))` with no visiting buffer checks the *current* buffer (the gptel chat buffer, always modified) — a false hazard; and hand-inlining the correct `if-let` shape is easy to mangle into another false hazard (a binding, not a call). One named function, no paren shape to get wrong.

## Working in an item's clone

A backlog item the planning driver works on has a clone of its own at `/data/driver/{agent-config}/{item-slug}/repo`, with an app of its own on ports of its own ([docs/cli.md](docs/cli.md) → Item environments). A session started in one works on that item alone: it edits that clone and evaluates in that item's image — never in the development checkout (`~/common-lisp/data-ui`), the development image (Swank 4010) or the development database (5444). This file is the clone's own copy, so in a clone the bullets below are the rules and *Live Introspection* and *Running Tests* apply only where they point here; outside a clone nothing below applies.

**Whose commands these are.** The bullets below give each command as the loop user runs it — the user the driver runs as, which owns the clone — and a session the driver launches in the clone is that user's own, so there each works as written. A session started any other way — Donnie's by hand, or an agent's started from his account — is a member of the loop user's group, not the owner. There the verbs that run the item's app, its databases and its suite refuse it (root too) with exit 1, before anything is read or started: `item create`, `start`, `stop`, `restart`, `model` and `serve`, and in the clone `tests`, `debug` and `stop`. Each refusal names the command to run instead, the same words behind `sudo loop`: `sudo loop scripts/data-ui item start <item>`, `sudo loop scripts/data-ui item restart`, `sudo loop scripts/data-ui item model <model>`, `sudo loop scripts/data-ui item stop`, `sudo loop scripts/data-ui tests`, `sudo loop scripts/data-ui debug`. And `item status`, `item which`, `psql` and `data-ui-eval` answer that session as they stand.

- **The session's item is its working directory's.** No argument and no environment variable name it. `scripts/data-ui item which`, run in the clone, exits 0 and prints the item — `ITEM_NAME`, `ITEM_DIR`, `CHECKOUT`, and its `TITLE` and `ITEM_ID` from the folder's marker — and exits 1 everywhere else. An agent asked to work on another item stops: the session starts in that item's clone. `~/r/backlog-driver/driver status` lists the folders; `driver env ensure "<title>"` makes one for an item with an `agent-config` and starts its app — for the loop user. From any other account it makes nothing and starts nothing: for a folder that stands it prints the `eval` lines and, on standard error, the one command that starts the app as the owner. An item with no clone is worked on in the development checkout, as before.
- **A form in the item's image: `~/r/backlog-driver/data-ui-eval '<form>'`, run from the clone.** It prints one JSON object — `output`, `values`, `error`, the three strings `eval-in-data-ui` returns (`jq -r .values` unwraps one) — and exits 0 when `error` is null. `data-ui-eval - <<'EOF' … EOF` reads the form from standard input and spares the shell its quoting. One form a call; several go in one `(progn …)`. The client asks the image which checkout it loaded and refuses any image but this clone's, and refuses ports 4010 and 4011: from a clone it reaches this item's image and no other, and run from elsewhere it is refused. A harness with only an `Eval` tool runs it with `shell-command-to-string`, from a buffer whose directory is in the clone. `eval-in-data-ui` is not the route here — it evaluates in whatever image the Slime connection of the buffer it is called from is on: that buffer's own where Slime tied it to one, and otherwise its Emacs's default connection, usually the development one. (Exit codes, `--timeout` and the thread-and-file pattern for long forms: `~/r/backlog-driver/README.md` → *Evaluating in the item's image*.)
- **Slime as a passenger.** The item's Swank port is the `SWANK_PORT` of `scripts/data-ui item status`; `M-x slime-connect 127.0.0.1 <port>` attaches an Emacs to the item's image, and `eval-in-data-ui`, called in that Emacs from a buffer Slime tied to no connection, evaluates there — with several connections in one Emacs, the default is the one attached last. A buffer Slime tied to a connection, its REPL for one, sends the call to that connection instead. So the first form through such an Emacs is `(namestring (truename data-ui::*package-root*))`, evaluated where the session's calls are made, and its value must name this clone. `scripts/data-ui item restart` ends the connection; attach again.
- **Reload before testing.** After editing a Lisp file, reload it into the item's image before testing anything, or you test stale code. The heredoc is unquoted so that the path is built from the clone; a path under `~/common-lisp` would load another checkout's file into this image, and nothing refuses it:

      ```sh
      ~/r/backlog-driver/data-ui-eval - <<EOF
      (let ((*error-output* *standard-output*))
        (load "$(git rev-parse --show-toplevel)/lisp/model.lisp"))
      EOF
      ```

  A plain reload returns no compiler warnings; to see them, bind `*error-output*` to `*standard-output*` inside the form, as here. For a broad change, `scripts/data-ui item restart` gives a fresh image of the clone's code as it stands on disk, and the rows survive; then wait for `item status` to exit 0.
- **Never `(hard-reset)`, and never a test suite through the client.** The item's app database keeps the item's rows until the folder goes. `(hard-reset)` ends in `reset-database`, and every `run-*` test helper — loaded in this image too — resets the database it sees: there, the item's. `set-model` drops the loaded model's tables; `scripts/data-ui item model <model>` switches the model and keeps it across restarts.
- **Tests: `scripts/data-ui tests`** — the whole suite, on the item's own test database, about two minutes; by hand, `sudo loop scripts/data-ui tests`. `scripts/data-ui debug` is the same suite with its output visible. There is no focused run in a clone.
- **SQL: `scripts/data-ui psql -c '<statement>'`** reaches the item's app database, and `psql --test` the test database a run left up. `run/profile.env` holds the item's database password and JWT secret: the script reads it — ask `item status` for ports instead.
- **Frontend: `npm run build` in `web/`**, with `npm ci` first only when `web/node_modules` is missing or the lock file changed. Never `npm install` in a clone: it may rewrite the tracked `package-lock.json`. The app at the `URL` of `item status` (login `admin` / `admin-password-1`) serves `web/dist` as it stands, with no restart.
- **The image is the app's unit's.** `scripts/data-ui repl` and `db` refuse in a clone. Start, restart and switch model with `item start`, `item restart` and `item model`, by hand each behind `sudo loop`; `item stop` is Donnie's — by hand, `sudo loop scripts/data-ui item stop`. The app is up when `scripts/data-ui item status` exits 0.
- **The item's app logs at `INFO`** — the `LOG_SEVERITY` of `run/profile.env`, which `init` applies to the process's one log sink at start (`install-log-sink`, `lisp/startup.lisp`). The suite's own image is pinned to `DEBUG` whatever that file says, so `scripts/data-ui tests` keeps its debug log in `run/test.log`. For a debug-level look at the app itself, change that line to `LOG_SEVERITY=DEBUG`, restart (`sudo loop scripts/data-ui item restart`, then wait for `item status` to exit 0), and restore `INFO` the same way: the variable has no live setter. DEBUG logs credential-bearing values — every query's bound parameters, password hashes — so it is for a deliberate investigation, never left standing. ([docs/cli.md](docs/cli.md) → *Log severity*.)
- **A snapshot into the item's database** is `restore-item-snapshot <agent-config> <item-slug> <snapshot>`, by hand (`--dry-run` prints the plan; `sudo` is asked for once): it stops the item, switches its model to the snapshot's, restores from a copy of the snapshot the loop user can read, starts the item again, and keeps what the item held as `itm-<agent-config>_<item-slug>-prerestore`. Not the bare `item start --from`, which cannot read the pool as the loop user (`docs/cli.md` → *Item environments*).
- **Parentheses and the edit hazard** are as they are outside a clone: `ai-check-parens`, `ai-parens-issues` and `emacs-instances --file PATH` read files and buffers of any path. They need an Emacs, not an Emacs of the item's own, and no image.

## Live Introspection: `eval-in-data-ui`

In an item's clone none of this applies as written: see *Working in an item's clone* above — the route there is `~/r/backlog-driver/data-ui-eval`. The Elisp helper `eval-in-data-ui` (in `~/r/elisp/dc-ai.el`) evaluates a Common Lisp form against a **running** Data UI instance (over Slime, in the `:data-ui` package) and returns the result. Invoke it via the `Eval` tool:

    (eval-in-data-ui "(a:list-role-names *rbac*)")

Package-local nicknames like `a:` (the rbac library) are available. Read-most: prefer it for verification and introspection over guessing from source; treat state-mutating forms with REPL-level care.

**Reload before testing.** After editing a Lisp file, reload it into the live image before running tests or introspecting, or you test stale code:

    (eval-in-data-ui "(load \"~/common-lisp/data-ui/lisp/model.lisp\")")

**Full reload:** `(hard-reset)` (from `lisp/startup.lisp`) runs `asdf:load-system :force t` + `init-database` + `reset-database` in one call. Use it (e.g. when `asdf:load-system` resets `*rbac*` to nil) instead of the three steps manually.

**Gotcha — `ADDRESS-IN-USE-ERROR` when the port outlives `*http-server*`.** Reloading `rest.lisp` is not the cause: `*http-server*` is `defvar` (lisp/rest.lisp:15), a plain `load` never re-evaluates a bound `defvar`, and the only writers are `start-web-server` and `stop-web-server` — after a reload the variable stays non-nil and the redefined methods simply apply to the live acceptor. If the next `set-model` → `start-web-server` fails with `ADDRESS-IN-USE-ERROR`, the port is held by something `*http-server*` does not describe (an acceptor it no longer references — the mechanism was never isolated — or another process). Never call `(stop-web-server)` while `*http-server*` is nil: it errors on `(h:stop nil)`; find the actual holder (`ss -ltnp "sport = :5444"`) or restart the image. One verified trap: `start-web-server` assigns `*http-server*` before calling `h:start` (lisp/rest.lisp:1648/1668), so a failed start leaves it non-nil over an acceptor that never bound the port, and later `set-model`s silently skip starting — clear it with `(setf *http-server* nil)` once the port's real holder is gone.

**Gotcha — cross-version snapshot restore on a live image.** A restore replaces the entire `public` schema, so tables and RBAC rows introduced by newer code than the dump (e.g. `usage` after the action-log work) silently vanish — and, for a dump older than the row-resource delete triggers, the `dui_delete_row_resource` function and its triggers too, so cascade deletes leave orphan resources again until `heal-model` or a restart reinstalls them (`docs/migration.md` → Row-resource delete triggers). Heal with `(heal-model)` — never `set-model`, whose `reset-tables` drops the loaded model's user tables and destroys the just-restored data. Fresh processes self-heal at startup (`*compiled-model*` nil → the drop is skipped), so restarting the app also works.

**Gotcha — `set-model` drops the loaded model's tables before it compiles.** `set-model`'s list method runs `reset-tables` on `*compiled-model*` and clears it in its `initially` clause, calls `compile-model` next, and restores `*compiled-model*` only in its `finally` (lisp/model.lisp, `set-model`) — so a model that fails to compile leaves the image with no model loaded and the previous model's tables already gone. Only the reader's own rejections come first (the string method reads the file before any table work); validation and compile errors do not. Load an edited model in two steps: compile it, then `set-model`. `compile-model` is `set-model`'s middle — the `reset-tables` before it and the `create-tables` / RBAC / web-server tail after it belong to `set-model` alone, and `model.lisp`'s compile path runs no SQL — so it signals on a bad model and leaves the image exactly as it was. It reads the file `set-model "<name>"` will load, through the same `resolve-model-path`:

    (eval-in-data-ui "(progn (compile-model (getf (cadr (read-model-text
      (u:slurp (resolve-model-path \"modelbank\")))) :types)) t)")
    ;; => ("" "T" nil) on a good model; a compile error otherwise, with the
    ;;    current model still loaded

In the dev REPL the database is throwaway either way — the point is that a typo in a model costs nothing. On a database that is not throwaway, `set-model` is the wrong tool regardless (see the restore gotcha above).

**Gotcha — 60s Eval timeout on long forms.** `eval-in-data-ui` times out on the Emacs side after 60s; the form keeps running in SBCL and its output is lost. `(run-tests)` runs all 30+ suite groups and takes several minutes. Never poll with sleep loops — after a timeout, probe with `(eval-in-data-ui "(* 2 3)")` before assuming the image is busy. Run long work in a thread that writes a file, then read the file:

    (eval-in-data-ui "(sb-thread:make-thread (lambda ()
      (with-open-file (s \"/tmp/data-ui-test-run.txt\"
                     :direction :output :if-exists :supersede)
        (let ((*standard-output* s))
          (run-tests)
          (format s \"~%RUN-TESTS-DONE~%\")))))")

then check the file (grep `RUN-TESTS-DONE`). Short suites (`run-m2m-tests`, `run-backend-tests`, ...) fit the timeout directly.

## Running Tests

Use the helpers in `tests/helpers.lisp` — never call `fiveam:run!` directly. They handle model loading, database reset, and suite selection.

**Full suite runs go through the Bash tool:** `scripts/data-ui tests`. After implementing any plan — or finishing any nontrivial change — run the full suite this way as the final gate before calling the work done. It uses a dedicated test database (port 5445, isolated from the REPL's 5444), runs against the code on disk rather than the live image, and fits the Bash tool's 600s timeout (~2–4 min cold load + suite). In-image `(run-tests)` below is the development checkout's fallback alone: in an item's clone it would reset the item's own database, and `scripts/data-ui tests` is the only run there (*Working in an item's clone*). From an item's clone (a backlog item's checkout under `/data/driver/`) the same command runs on that item's own test database instead — fresh each run, left up afterwards for `scripts/data-ui psql --test` — and never on 5445.

- `(run-tests)` — all suite groups (backend, predicates, scoping, hook registry, lifecycle, actions, secrets, widgets, M2M, rollups, compose, sortable/searchable, guest, API-roles, generator, and more). Each group runs `with-model` on its **own fixture** (`test-model`, `m2m-test`, `modelbank-test`, `spawn-test`, `measure-rollup-test`, ...) — see `run-tests` in `helpers.lisp` for the full list. Resets the database and loads the fixture per group. Takes several minutes — use the background-thread pattern above.
- `(run-action-tests)` — action hook suite (buttons, `be-action`, status transitions, in-progress guard, permissions, form exclusions)
- `(run-scoping-tests)` — scoping suite on the `modelbank-test` fixture under `models/test/` (not the top-level `modelbank` demo)

For a focused run, add a `run-*` helper to `tests/helpers.lisp` — agents are explicitly permitted to modify that file for this. Do not modify the test suites themselves without human permission.

### Writing a New Test Suite

1. Create `tests/<name>-tests.lisp` following the existing pattern: `in-package`, `def-suite`, `in-suite`, then `test` forms using FiveAM primitives (`is`, `is-true`, `is-false`, `signals`, `finishes`).
2. Register the file in `data-ui.asd` in the `tests` module, after the existing test files.
3. Add a `run-*` helper in `tests/helpers.lisp`, wrapped in `(with-model "test-model" nil ...)`.
4. Add the helper to `run-tests` in the same file.
5. `(load "...")` the file (and `helpers.lisp`, if changed) before running.

Rules:
- Tests run inside `with-model`, which resets the DB and recompiles. Base types (from `*base-model*`) are present in every model.
- **Test models come only from `models/test/`** (e.g. `test-model`, `m2m-test`, `static-select-test`). Never point `with-model` / `set-model` at top-level demo models (`todos`, `books`, `chores`, `modelbank`, ...) — they change with product work and break tests. If a needed shape only exists in a demo, copy a minimal stable fixture into `models/test/`. Manual REPL smoke against a demo is fine.
- Clean up any inserted rows so tests are order-independent.
- `be-types` returns plists, not alists — search with `(getf entry :name)` as the `:key`, not `#'car`.

## Feature and Issue Tracking

The production Data UI Backlog app (`backlog.demo.data-ui.com`, model `models/backlog.lisp` — the project dogfooding itself) is the canonical backlog: items with status, tags, contributors, plans, and a dated journal of notes. The old org files (`docs/todo.org`, `docs/done.org`) were deleted at the November 2026 cutover; git history keeps them.

**Existence checks: filter, never pull-and-scan.** When you need to know whether a row exists — a tag by name, an item by title, a note by identity — search for it rather than downloading all rows of the type and looking through them: `list` with `filters=`, or the `id` verb, which resolves a filter straight to a record uuid. Full pulls cap at 200 rows and truncate silently, so a scan is both wasteful and unreliable; a targeted query answers the question in one call.

**"Let's talk about X" means: look in the backlog first.** When Donnie opens with "Let's talk about X" (or "tell me about X"), X is almost always a backlog item title — look it up before searching the repo or workbench: `list type=items` with a title filter (backlog-api skill), then read the item's description and journal notes. The item's recorded state is the context of the discussion; an empty code search does not make the topic new.

Items move through six states — `10 Open` → `20 Planning` (a plan is being drafted) → `30 Ready` (plan approved; waiting to implement) → `40 Implementing` → `50 Code Complete` → `60 Done`. Approval to `30 Ready` is Donnie's; `60 Done` follows his review and commit of an implementation. The "next" item is the lowest queue-slot among non-`60 Done` items. Item titles stay short — a noun phrase naming the ask; spec details belong in the description, never the title.

**Test items carry the `bogus` tag.** An item filed in the production backlog only to try something — a proof item, a probe of a skill, a throwaway run — is tagged `bogus` when it is filed. Such an item can be deleted at any time; the tag is what tells it from real work, so the test items can be kept as long as they are useful and deleted together afterwards.

**The public showcase and the publishing review.** Part of the backlog is curated for public viewing — the "Public Backlog showcase" item names the set (items, with their plans and journals). Everything else is private by default: items, plans, and notes are inserted with roles `["backlog-agents", "contributors"]` and no `public`, and only the `public` row role makes a row guest-readable. Going public is a documented act, never a default: the candidate's full history (description, plans, journal) is reviewed for sensitive content — credentials, personal data, unpatched-vulnerability disclosures — anything found is redacted before publication or the item is left out, and the published item carries a journal note recording the selection. The process note lives on the showcase item's journal; the mechanics (type-roles vs row roles) are in `models/backlog.lisp`'s header comment.

**A row's `roles` read back only in `update-form`.** `item`'s `view-form` and every `list` carry no `roles` by design, so a `null` from either says nothing about how a row is shared. To confirm a row's roles after a write — a new private item, plan or note, or a rename that must leave them untouched — read it with `item` and no `form` (its default, `update-form`); use `view-form` for the rest (backlog-api skill → *Verb reference*).

Plans (kinds Independent, Simple, Synthesized) and journal notes (kinds Event, Note, Review, Update) live on the item rows. The plan ping-pong loop (review-plan / update-plan) runs at `20 Planning` and closes on the reviewer's `nothing substantive`. All backlog work goes through the project-scoped skill family in `.agents/skills/` — create-item, create-note, change-item-state, create-independent-plan, create-simple-plan, synthesize-plan, review-plan, update-plan, implement-plan — each acting as the invoking agent's own machine account over the app's REST API (identity: global.md → Agent Identity).

Two planning modes:

- **Collaborative plan** — two agents each run `create-independent-plan`; then one of those or a third agent runs `synthesize-plan`; the review is a ping-pong where one agent runs `review-plan` and another runs `update-plan`, until a `review-plan` comes back `nothing substantive`; Donnie then marks the item `30 Ready`.
- **Simple plan** — the plan is written by a single agent running `create-simple-plan`. The review usually proceeds the same ping-pong way, unless the plan is really simple, in which case Donnie reviews it himself and flips the item to `30 Ready`.

An item at `20 Planning` with its `agent-config` set is driven by the planning driver (`~/r/backlog-driver`, woken by a one-minute timer), which runs both `Simple` and `Synthesized` configs: it stamps the pass event, picks the next step and runs it headless. A Note Donnie writes on such an item is feedback while it is un-folded — a Note of his from the first pass event on, plus any Note the entry event names as already present — and a Note after a closing review restarts the loop; at `60 Done` a Note restarts nothing unless he reopens the item to planning himself. With `DRIVER_IMPLEMENT=1` set in `driver.env`, an item at `30 Ready` whose config names an implementer is implemented by the same driver in the item's clone, which flips it to `40 Implementing` and to `50 Code Complete` itself and files any parent's `Land:` note; `loop-implement-plan` is the driver's, and an item whose plan changes another repository keeps no `agent-config`. The `loop-*` skills (`loop-create-plan`, `loop-create-independent-plan`, `loop-synthesize-plan`, `loop-review-plan`, `loop-update-plan`, `loop-implement-plan`) are the driver's, not for hand use; by hand, load `create-simple-plan`, `create-independent-plan`, `synthesize-plan`, `review-plan`, `update-plan` and `implement-plan`. The loop runs as its own user — the system user that owns `/data/driver` (the driver repository's README → *The loop user*). An item's clone is that user's, so your git enters it through one door: `driver open "<item title>"` (magit refuses the clone until then), and by hand its app, its databases and its suite run as the loop user — in the clone, `sudo loop scripts/data-ui item start <item>`, `sudo loop scripts/data-ui item restart`, `sudo loop scripts/data-ui tests` — while `scripts/data-ui item status` and `scripts/data-ui psql` answer you where you stand.

**Parent and child items.** A complex item can be an umbrella: a parent with no plan and no code of its own, tracked through its children. There is no parent field and no children list type — the link is text, in both directions. The worked example is "Blog project" (journal note "Tracking", agreed 2026-12-01). Do not invent a different shape.

- **Forward.** The parent's description names the work: a dependency list in work order, each entry a markdown link to the child — a hash link, `https://backlog.demo.data-ui.com/#/app?type=items&id=<child uuid>`, not the public URL (decided 2026-12-02: a public page depends on a live guest-read check and 404s once that is revoked, while the hash link needs only the item to exist and opens it inside the app). Related items that are not children (post-MVP, mentioned only) stay out of that list. "Blog project" letters its dependencies `(A)`, `(B)`, … and the child titles echo the letter; the letter is practice, not something the skills read.
- **Back.** Each child carries a marker line in its description: `Parent: <parent title>`, the title written as a markdown link to the parent — `Parent: [<parent title>](https://backlog.demo.data-ui.com/#/app?type=items&id=<parent uuid>)` — spelled exactly `Parent:`, on a line of its own (an optional list bullet before it is tolerated), the parent's exact title after it (inside the brackets when linked; a plain-text title still reads). One parent only. Without the marker, the parent gets no tally note. Filing a child is `create-item` plus that line; the parent's description is updated to add the dependency entry.
- **Tally.** When a child reaches `50 Code Complete`, `implement-plan` stamps a journal note on the parent titled `Land: <child title>`. `change-item-state` stamps the same note when a child closed by hand reaches `50` or `60`. The first stamp stands. Neither skill flips the parent's state.
- **Parent states.** The parent stays `10 Open` until the first child starts implementing, then `40 Implementing`, then `60 Done` when every child in the dependency list has a Land note. Both flips are Donnie's, by hand or `change-item-state`.
- **Finding children.** Item descriptions are not searchable, and `/api/list` omits them. Find children from the parent's dependency list, or read a description back with `item`. `search=Parent:` finds nothing.

## Working with the Frontend

- Terminology: the Home / Settings / Admin buttons in the top-right header are the **view switcher** (they select `viewMode` via `switchViewMode`; Home calls `returnToLanding`). Distinct from the type tab row below the header, which picks a type within the current view.
- Build: `npm install && npm run build` in `web/`. Hunchentoot serves `web/dist/`; there is no dev server. **Without `npm run build`, frontend changes are invisible** (it runs `tsc`, then `vite build`).
- The app is intentionally simple — avoid heavy routing, state libraries, or styling until MVP is proven. All forms render from the schema returned by `/api/list`; the frontend does not hard-code field lists.
- `:ui` is the extension point, passed through verbatim — new `:widget` values need one keyword added to the `*widgets*` whitelist in `lisp/model.lisp` (plus a frontend branch); everything downstream of the whitelist is widget-agnostic. `:widget`, `:read-only`, `:not-null`, and `:table` are consumed by the React components.
- Permission flags (`create` / `delete` / `update`) from `/api/list` control visibility of Add, Delete, and Edit controls.
- `:widget :button` renders a button on the edit form; `onClick` posts to `/api/actions`; disabled while status is `running`.
- `:widget :image` / `:image-list` render thumbnail grids with a modal lightbox: the lightbox plays an MP4 — a native player, where Left / Right page the gallery and never seek. The `:table` key tells the frontend which type to use for `/api/file` URLs.

## Status Digest (September 2026)

- **End-to-end proven:** `scripts/data-ui deploy todos` → https://todo.demo.data-ui.com (k3d, HAProxy, TLS) — production, always built from the production clone at `/data/data-ui/repos/production`. Staging (host profiles + `profile expose`, serving each model's `:domain-stg`, derived as `-stg` on the first DNS label of `:domain`) is the flagship environment during MVP: it hosts Model Bank and has the Deploy button. Demo apps run as systemd units via the `e-demo` / `demo` verbs with nightly golden resets (`scripts/data-ui`, `ops/`); host apps load the staging clone at `/data/data-ui/repos/staging`, never a development checkout (updated by `staging update`; Model Bank activates separately via `staging activate-modelbank`). Development Lisp work happens in the development repo. **A second production site (prod-2, EC2) is being brought up** — production-only, explicit per-app DNS, ECR image cache, recorded-release rebirth; staging/demos/Model Bank stay on evo-x2 (see `docs/deployment.md` → Two Production Sites).
- Full CRUD on all types (built-in RBAC types included); JWT auth (plus guest login via `:guest-allowed` / `:guest-auto` / `:api-roles`); view-level and field-level scoping; write-through core path; action hooks (`:deploy-model`, `:generate-model`, `:spawn`); rollups (Phase A); file upload / list / delete (two-phase upload: `multipart` to `/api/upload`, then JSON `/api/insert` with the `file-token`).
- Frontend: type selector with categories, dynamic lists / forms, inline edit, sortable columns, debounced search with negative ("Not…") terms, filter chips, user-controlled column visibility (Columns control, per-browser per model+type localStorage, rollups excluded), pagination driven by `total`, rollup lists (server-side sortable measures), role management, image lightbox, named per-user saved list views on the filter bar (shared by URL).
- Known gaps: `:agg` fields on regular types are not sortable (use a rollup); file update unimplemented; one flaky scoping test; UI polish pending.
- Full catalog: README → Current Status; `docs/model-reference.md` → Known gaps and gotchas.

## Current Focus

The MVP was declared on December 31, 2026 and released as `v0.1.0` (release notes in `CHANGELOG.md`); the December 31 deadline that once headed this section is met. Post-MVP priorities are Donnie's to state, and until he restates them here the backlog queue orders the work: the "next" item is the lowest queue-slot among non-`60 Done` items (*Feature and Issue Tracking*).

During the run to the MVP, Model Bank was the priority function — the MVP's fitness function — and gaps surfaced by building it were, by definition, the highest-priority work. Polish waited; capability gaps that blocked real apps did not.

**Explicitly left out of the MVP (do not quietly pull in):** transactions / rollback around primary write + hooks + write-through; idempotent database initialization; single-statement `ON CONFLICT` upserts; YAML/JSON model input and the hosted AI front door.

**Critical invariant — no transactions today.** Hooks, write-through, and actions are NOT atomic with the primary write. A failing hook fails the operation without rolling back prior side effects. Design accordingly; see `docs/hook-registry.md` → MVP caveat.
