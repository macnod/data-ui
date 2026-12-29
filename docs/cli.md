# The Data UI CLI

Reference for the scripts in `scripts/`: `data-ui`, the primary entry point for development, testing, deployment, and database management; `publish-data-ui` for publishing to the public repo; and `crowd/crowd.mjs`, a few simulated users browsing a Data UI app in real Chrome.

For the surrounding machinery — environments, HAProxy, TLS — see [deployment.md](deployment.md); for snapshot concepts beyond the verb reference, [snapshots.md](snapshots.md).

---

## `data-ui`

Commands may be run from any directory. Each verb runs from the invoking script's own canonical checkout (the parent of `scripts/`), so caller cwd never selects another checkout's SQL, models, or ASDF system; the routine staging verbs (`profile`, `e-demo`, `demo`, named `repl`/`db`, a `psql` naming a bare profile, `staging activate-modelbank` / `modelbank-orphans` / `modelbank-running`, and snapshot verbs with a `stg:` address) route to the staging checkout at `$STAGING_CHECKOUT` automatically and never fetch — if no staging clone exists yet they tell you to run `scripts/data-ui staging update` first. `tests`, `debug`, and `field` never route; snapshot `dev:` and `prd:` addresses stay on the invoking script, and so does a `psql` target that is an address (`stg:`, `itm:`, `prd:`, `<site>:prd:`) — it asks where it is typed. The `item` verbs never route either: they are the launcher of the clone they run from, and the same six dev verbs behave differently inside an item's clone (see [Item environments](#item-environments)). `deploy` and `deploy-from-modelbank` never route either (both delegate production selection to the production checkout); `deploy-from-modelbank` is evo-x2-only — it reads the Model Bank rows there, and a production-only site refuses it.

### Synopsis

    scripts/data-ui <command> [arguments]

### Commands

#### `repl`

Starts a Common Lisp REPL (via Roswell) with the Data UI system loaded and initialized. Starts a PostgreSQL container, initializes the database, builds the frontend (unnamed `repl` only), and starts a Swank server.

Without `[profile]`, uses built-in dev defaults (HTTP 8081, Swank 4010, DB 5444) and does not create a profile.

With `[profile]`, loads `/data/data-ui/profiles/<profile>/profile.env` (complete partition) and auto `set-model` when `MODEL_NAME` is set.

Connect to the REPL from Emacs using `M-x slime-connect` (or your preferred Slime client) on the reported Swank port. When you exit the REPL, the database container **and its volume** are removed automatically: the next `repl` starts from an empty database, so the schema always matches the code just loaded. Development data survives only in snapshots. A session that is killed instead of exiting leaves the container running; `stop-repl-db` removes it.

In an item's clone (see [Item environments](#item-environments)) `repl` refuses: that image belongs to the item's unit, and a second image on the dev defaults would take 5444, 4010 and 8081 with the clone's code whenever the dev REPL is down. The message names the unit, the app's URL, its Swank port and `psql`; the exit is non-zero, so no caller mistakes it for a started REPL. A Lisp prompt in an item's image is reached by hand instead: `~/r/backlog-driver/data-ui-eval '<form>'` from the clone (`~/r/backlog-driver/README.md` → *Evaluating in the item's image*), or Slime attached to the item's Swank port as a passenger.

**Examples:**

    scripts/data-ui repl
    scripts/data-ui repl modelbank

#### `db`

Starts the PostgreSQL database container, initializes it, and opens an interactive `psql` session. Useful for manual database inspection.

Without `[profile]`, uses the same built-in dev defaults as `repl` and does not create a profile. With `[profile]`, uses that profile's database settings. On exit the container is removed with `--volumes`: the dev database is throwaway (wiped), while a profile's `pgdata/` is bind-mounted and never touched by `--volumes`.

In an item's clone `db` refuses, like `repl`: the item's databases are its unit's, and SQL reaches them through `psql`. There is no throwaway database to start in a clone, and no second image: the unit's is the only one.

**Examples:**

    scripts/data-ui db
    scripts/data-ui db modelbank

#### `psql`

Connects to an already-running PostgreSQL and opens a `psql` session without starting or stopping the database: development alongside the REPL, a host profile (Model Bank, the e-demos), any backlog item's app database, or a production app.

    scripts/data-ui psql [target] [psql options...]

Without a target it is the verb as it always was, and it asks nothing: the development database (whatever model the REPL has loaded) or, in an item's clone, the item's app database — `--test` its test database (up from a test run to the next run, `stop` or `item stop`) — with psql's own options passed through, so `scripts/data-ui psql -c 'select 1'` and `scripts/data-ui psql -f file.sql` run without a terminal and SQL piped on stdin works too; none of these route to the staging checkout.

A target names another database, in the snapshot addresses' grammar:

- `modelbank` — a host profile by name, as before
- `stg:modelbank` — the same profile by address
- `itm:simple-plan-sg_fix-eq` — any item's app database, from any checkout (the settings file is mode 640: the loop user's group)
- `prd:scenebook` — a production deploy on this site, typed on its deploy host
- `prod-2:prd:backlog` — a production deploy on another site (the site is its ssh Host alias), confirmed here and relayed over ssh to that site's own production clone

**Every named target confirms on the terminal.** It prints what it is about to open and you type the target as spelled — `modelbank`, `stg:modelbank`, `prod-2:prd:backlog` — and a wrong or empty reply aborts. The reply is read from the terminal, never from standard input, which may be carrying the SQL. `FORCE=1` skips the question, which is how scripts and agents run it; with no terminal and no `FORCE` the verb refuses rather than falling through. A confirmed session is an ordinary read/write `psql` session — there is no read-only mode. The prompt names the target (`prd:backlog=# `), since every Data UI database is `dataui` and psql's own prompt looks the same on all of them. The only named shape that asks nothing is `itm:` naming the clone's own item, typed in that clone: that is the database bare `psql` opens there without a question.

Everything after the target is psql's own (`-c`, `-v`, `-f`, …), and an operator's own later `-v PROMPT1=…` still wins. What the script can see of the target is checked before the question: an unknown profile, an unknown item, an instance not deployed on this site, a site that cannot be reached or is not the one named.

A `prd:` session runs psql **inside the instance's postgres pod** (`kubectl exec`), authenticated with the password already in the pod's own environment — the host reads no Secret and no command line carries one. Two consequences: a file named with `-f` is looked up in the pod, where a host path does not exist, so a host file's SQL goes on standard input instead (`scripts/data-ui psql prd:backlog < fix.sql`); and `copy … to stdout` redirected to a file is clean, because nothing but psql's output reaches standard output (the session's one-line note goes to standard error). A target on another site asks once, where it is typed, and is relayed over ssh; the relay needs that site's production clone to carry this change (its next deploy does that), and until then it stops at the old script's refusal, with a line saying so. Whether the site holds the instance is the site's own answer, given after the relay.

The verb's exit status is psql's: 0 normally, 1 for a failed `-c`, 2 when the connection cannot be made, 3 for a fed script that errors under `-v ON_ERROR_STOP=1`. A fed script that errors without it exits 0 — psql's own rule — so scripts and agents pass `-v ON_ERROR_STOP=1` themselves.

A target that is an address (one with a colon) never routes to the staging checkout: it runs on the invoking script, from the development checkout or an item's clone, and asks there. A bare profile name still routes, as before.

**Examples:**

    scripts/data-ui psql                                        # development; in an item's clone, the item's database
    scripts/data-ui psql --test -c 'select count(*) from users'  # in an item's clone: its test database
    scripts/data-ui psql modelbank
    scripts/data-ui psql stg:modelbank -c 'select 1'
    scripts/data-ui psql prd:scenebook                          # typed on evo-x2, its deploy host
    scripts/data-ui psql prod-2:prd:backlog < fix.sql           # typed on evo-x2, relayed to prod-2
    FORCE=1 scripts/data-ui psql prd:backlog -v ON_ERROR_STOP=1 -c '…'

#### `logs`

Reads an app's log where it is written — a host profile's or a staging app's in journald, any backlog item's app in its owner's user journal, a production app's container log on this site or on another site — under `psql`'s target grammar, and asks nothing.

    scripts/data-ui logs <target> [reader flags...]

A target is one of:

- `modelbank` — a host profile by name: `journalctl -u dataui@modelbank`, the line `e-demo start` prints
- `stg:modelbank` — the same profile by address
- `itm:simple-plan-sg_fix-eq` — any item's app, from any checkout: the `LOG=` line `item status` prints for whoever runs it — the owner's own user manager, or the owner's by name (`-M`) for anyone else
- `prd:scenebook` — a production app on this site: `kubectl -n dataui-scenebook logs --container data-ui deploy/dataui-scenebook`, typed on its deploy host
- `prod-2:prd:backlog` — a production app on another site (the site is its ssh Host alias), relayed over ssh to that site's own production clone, which runs the same verb there

The target is required. A bare name is resolved on this host, in order: a host profile, a production app on this site (the cluster is asked — and not asked at all where this host is not its deploy host), an item. When nothing matches, the refusal names the other-site spelling — `logs backlog` on evo-x2 says to try `prod-2:prd:backlog` — because nothing in the repository lists which site holds an app: the deploy manifest is site-local and sites are ssh Host aliases, so the verb never guesses. When the cluster cannot be asked (no cluster access — the common case in an item's clone — or a host that is not the deploy host), the refusal says so with kubectl's reason and still gives the spelling, tempered: the app may well be on this site.

The verb never routes to the staging checkout, where a `psql` naming a bare profile still does: a bare name is resolved on the invoking host, and an address runs on the invoking script — from the development checkout or an item's clone, alike.

**The verb only reads, so it asks nothing.** There is no confirmation, no `FORCE` and no terminal to have — where a named `psql` target refuses without a `FORCE=1`, `logs` simply answers, which is what makes it the log path for scripts and for agents in a headless run. One line on standard error names the arm that answered and the reader it runs; standard output is the reader's alone, so `scripts/data-ui logs prd:backlog --tail=5 > crash.log` captures log lines and nothing else. Everything after the target is the reader's own, passed through as typed: `kubectl logs` flags on the `prd:` arms (`-f`, `--tail=N`, `--since=1h`, `--previous`), `journalctl` flags on the profile and item arms (`-f`, `-n 50`; the unit is the verb's). Nothing is defaulted — no `-f`, no tail window — so a bare `logs prd:<name>` streams the whole container log, and that log is a rotating tail: a busy instance keeps about four minutes of it at debug severity ([Reading the app logs](deployment.md#reading-the-app-logs)). `--previous` is kubectl's alone; journald keeps the whole journal, so a profile's or an item's last crash is the unit's history, not a separate flag.

The verb's exit status is the reader's; on a relay it is the site's, and a non-zero one adds one line after the site's own answer, as `psql`'s relay does. The relay likewise needs that site's production clone to carry this change (its next deploy does that), and until then it stops at the old script's refusal.

`dev:` is refused. The development REPL's structured log is not the REPL's terminal but a file — `LOG_FILE`, by default `tests/repl.log` in the checkout the REPL was started from ([Log severity](#log-severity)) — and no target names a checkout's REPL, so the verb does not serve it: read the file where it stands. The profile and item units unset `LOG_FILE`, which is why their logs reach journald instead.

Each arm needs what its reader needs of the invoking account: cluster access for a `prd:` app on this site (kubectl must reach the API server — typed on the deploy host), the site's ssh Host alias for an app on another site, read access to the profile's `profile.env` for a profile, and journal read access for an item — the owner's user journal, so the owner's own account, or one `systemd-journal` admits. An account with none of these gets the verb's refusals, each naming what it lacked.

One exception to "standard output is the reader's alone": typed at a terminal, the relay's `ssh` is given a pty (standard input is a terminal), which merges the site's standard error into its standard output and ends every line `\r\n` — so `logs prod-2:prd:backlog --tail=5 > file` typed at a terminal, standard input still the terminal, captures the site's announcement line too. Through a pipe the bytes pass through untouched.

**Examples:**

    scripts/data-ui logs modelbank                               # a host profile on this host
    scripts/data-ui logs stg:modelbank -n 200
    scripts/data-ui logs itm:simple-plan-sg_fix-eq -f            # any item's app, from any checkout
    scripts/data-ui logs prd:scenebook --previous                # typed on evo-x2, its deploy host: the last crash
    scripts/data-ui logs prod-2:prd:backlog --tail=200           # typed on evo-x2, relayed to prod-2
    scripts/data-ui logs backlog                                 # on evo-x2: refused, with the other-site spelling

#### `profile`

Manages host profiles — named local instances (see [Host profiles](#host-profiles)). `create` makes one for a model, `delete` destroys one, `list` shows the existing ones, `expose` / `unexpose` toggle its reachability through the HAProxy TLS front door, and `install-model` delivers a local-only model into the staging clone.

Subcommands:

- `create <model> [profile]` — Create a host profile for a model
- `delete <profile>` — Delete a host profile
- `list` — List host profiles with model, ports, and status
- `expose <profile>` — Make a profile publicly reachable via HAProxy
- `unexpose <profile>` — Remove the HAProxy exposure
- `install-model <model>` — Deliver a local-only model to the staging checkout

**`create <model> [profile]`** creates a host profile for a model. The model must exist as `models/<model>.lisp` or `models/local/<model>.lisp` (set-model's order; test fixtures under `models/test/` are not accepted). A local-only model must be delivered to the staging checkout first — run `profile install-model <model>` from the development checkout. The profile name defaults to the model name; pass a second argument for a different profile name.

    scripts/data-ui profile create <model> [profile]

Behavior:

- Fails if the profile already exists (no `--force`; use `profile delete` first)
- Allocates free HTTP / Swank / DB ports, skipping reserved ports (unnamed repl, tests, deploy compile), ports claimed by other profiles' `profile.env` files, ports claimed by item environments' `run/profile.env` files under `DATA_UI_DRIVER_ROOT`, and live listeners
- Generates fresh secrets and prints the admin password on stdout
- Writes `profile.env` (mode 600) with absolute paths; hyphens in the profile name become underscores in `DB_NAME` / `DB_USER` (the container name stays hyphenated)
- Writes `LOG_SEVERITY=INFO`: a new profile's log carries info and above from its first start, with nothing to edit beforehand (see [Log severity](#log-severity))
- Does not start Postgres or the REPL

**Examples:**

    scripts/data-ui profile create todos
    scripts/data-ui profile create todos todos-2

**`delete <profile>`** deletes a host profile: runs `docker compose down --volumes` for its database project and removes the profile directory.

    scripts/data-ui profile delete <profile>

Behavior:

- Refuses if the profile's HTTP or DB port is listening (exit the REPL first)
- Asks you to type the profile name to confirm, unless `FORCE=1`
- Removes the profile's HAProxy exposure if present (on `DEPLOY_HOST`; otherwise prints "HAProxy cleanup skipped")
- Leaves snapshots and deploy state alone (matching snapshots are mentioned, not deleted)
- Does not touch the unnamed-repl, test, or deploy containers

**Examples:**

    scripts/data-ui profile delete todos
    FORCE=1 scripts/data-ui profile delete todos-2

**`expose <profile>`** makes a locally-run host profile reachable from the outside through the existing HAProxy TLS front door: `https://<model :domain-stg>` → `127.0.0.1:<HTTP_PORT>`.

    scripts/data-ui profile expose <profile>

Behavior:

- Primary profiles only (profile name equals its `MODEL_NAME`; `modelbank` yes, `modelbank-2` no)
- Requires `sudo` and must run on `DEPLOY_HOST` (default `evo-x2`), from a checkout containing `models/<model>.lisp` or `models/local/<model>.lisp` (and `ros`)
- The hostname comes from the model's `:domain-stg` when present, else `:domain` with `-stg` suffixed onto the first DNS label (the compiler's default derivation, duplicated here because the script reads the raw model file); the model must have a `:domain`, or the profile cannot be exposed
- Refuses if the domain is claimed by a deployed instance (use `delete` first) or by another profile (use `profile unexpose` first); re-exposing the same profile is idempotent
- Rewrites `PUBLIC_ORIGIN` in the profile's `profile.env` to `https://<domain>` (the public pages' canonical origin) and prints that the profile must be restarted so the image re-reads the variable
- TLS is covered by the existing `*.demo.data-ui.com` wildcard certificate — no TLS work needed
- Warns (does not fail) if the profile is not listening yet; expose-then-start is the intended workflow

**Example:**

    scripts/data-ui profile expose modelbank

**`unexpose <profile>`** removes a profile's HAProxy exposure (backend drop-in and map entry) and restores `PUBLIC_ORIGIN=http://127.0.0.1:<HTTP_PORT>` in `profile.env` (again with the restart notice). Idempotent: prints "not exposed" and exits 0 when there is nothing to remove. Requires `sudo` and must run on `DEPLOY_HOST`.

    scripts/data-ui profile unexpose <profile>

**Example:**

    scripts/data-ui profile unexpose modelbank

**`install-model <model>`** delivers a local-only model (`models/local/<model>.lisp`) from the development checkout into the staging clone's `models/local/`, where the `dataui@<profile>` unit's `set-model` reads it — git cannot carry the file (the ignore is the point), and `staging update` never installs ignored files. It is the staging sibling of production's `deploy-incoming` → `models/local/<name>.lisp` promote pattern.

    scripts/data-ui profile install-model <model>

Behavior:

- Runs on the deploy host (`STAGING_HOST`, default `evo-x2` — the `staging update` rule), from the development checkout; it never routes
- Refuses a same-named top-level `models/<model>.lisp` in either the development or the staging tree (committed models arrive via `staging update`; the canonical file would win in the staging unit's `set-model`)
- Requires the file's declared `:name` to match the operand; regular file, non-empty, ≤1 MiB, not a symlink
- Copies via temp + SHA-256 verify + `mv` (mode 600); overwrites an existing delivered copy when the bytes differ, and is a no-op when they match
- `profile delete` deliberately keeps the delivered model; removing it is a hand `rm` in the staging clone

The Mel's-app workflow shape: `install-model` (dev checkout) → `profile create` → `e-demo start` → `snapshot save <name> stg:<profile>`.

**Example:**

    scripts/data-ui profile install-model mel-01

#### `item`

    scripts/data-ui item create [item]
    scripts/data-ui item start [item] [--from <snapshot>]
    scripts/data-ui item stop [item]
    scripts/data-ui item restart [item]
    scripts/data-ui item status [item]
    scripts/data-ui item which
    scripts/data-ui item model <model> [item]
    scripts/data-ui item serve

The running app of a backlog item's own (see [Item environments](#item-environments)). Each item's clone under `/data/driver/` gets an SBCL image with Swank, an app database in the folder's `pgdata/`, and a test database of its own, so planning and implementing runs never touch the development ports (database 5444, Swank 4010, HTTP 8081, test database 5445). The item is a folder path (`/data/driver/<agent-config>/<item-slug>`) or its short name `<agent-config>_<item-slug>`; inside the item's clone it is omitted. `item` never routes to the staging checkout, and a production-only site (prod-2) refuses it.

Behavior:

- `create` gives an existing item folder its environment and starts nothing: six ports (the app's HTTP, Swank and database ports from 8183, 4112 and 5547 — a hundred above the profiles' bases — and the test identity's, the next free port of each), generated database and JWT secrets, `run/profile.env` (mode 640), and the `pgdata/`, `pgdata-test/`, `run/files` and `run/temp` directories (the two `pgdata*` mode 700). It refuses when the settings file stands: the ports and the secrets are the item's until the folder goes. A unit and two containers left behind by a hand-deleted folder of the same name are cleared first. The admin password is development's, `admin-password-1`, for every item: one login, loopback only.
- `start` enables and starts the user unit `dataui-item@<name>`, making the environment first when the folder has none (so a folder that never got one receives it at the planning driver's next wake) and clearing a failed unit first. Nothing happens when the app already runs. Its last line is `ITEM-APP started` or `ITEM-APP running`, the marker the planning driver reads. The app then stays up — systemd restarts it — until `item stop`, including while an implementation waits for review.
- `start --from <snapshot>` restores a snapshot into the item's database first, with the app down (`itm:<name>` is the address), then starts the unit: a fresh process, which self-heals. It is refused while the app runs (`item stop` first), and the restore refuses a model mismatch like any other. A restore that is refused or fails leaves the item as it was: the database the attempt brought up goes back down, and nothing starts. The snapshot is read, and the item's pre-restore slot written, in the pool as the item's owner; where the owner cannot read the pool — the loop user on evo-x2 — restore through `restore-item-snapshot` ([Item environments](#item-environments)).
- `stop` disables the unit — nothing restarts it, and a deleted folder leaves no enablement behind — and removes both database projects: the test one with its volume, the app's without, its data staying in `pgdata/`. It waits up to `ITEM_STOP_WAIT` seconds (default 120) for the two containers to go, and exits non-zero when the unit is still active or a container remains. Idempotent.
- `restart` restarts the unit on the clone's code and `MODEL_NAME` as they stand now: no new ports, no rebuild.
- `status` prints `KEY=value` lines — `UNIT`, `STATE` (`running`, `starting` while the unit is up and the app not yet answering, or the unit's own state), `HTTP_PORT`, `SWANK_PORT`, `DB_PORT`, `TEST_DB_PORT`, `URL`, `MODEL`, `LOG` — and no secret. It exits 0 only once the app's HTTP port listens, which is what a run waits on: a cold first start compiles the system and builds the frontend before it answers. The owner's `STATE` reads the unit. Anyone else asks no unit: `STATE` is `running` when the port listens and `down` otherwise, and `LOG` names the owner's manager.
- `which` prints the item of the invoking checkout and nothing else: `ITEM_NAME`, `ITEM_DIR`, `CHECKOUT`, and — when the driver's marker `run/item.json` stands and parses — the item's `TITLE` and `ITEM_ID`. It reads no settings file, asks no unit and probes no port, so it answers before the app exists and starts nothing. Outside an item's clone it exits 1. It takes no argument: the session's item is the clone it is run in.
- `model <model>` sets the model the app loads at its next start, rewriting `MODEL_NAME` in place (the file keeps its mode). The model must exist in the item's clone (`models/<model>.lisp` or `models/local/<model>.lisp`). A running app is restarted. A live `(set-model …)` in the image does not touch the file, so a restart reloads the file's model: `item model` is the path that persists.
- `serve` is the unit's own process (`ops/item-run`, in the driver repository, runs it): it loads the settings, brings the app database up, applies the init SQL, builds the frontend when `web/dist` is missing (`npm ci && npm run build`; a failed build is a warning, retried at the next start), and execs the Lisp image on `(main)`.

The item folder belongs to the **loop user** — the system user the planning driver runs as, which owns `/data/driver` ([Item environments](#item-environments)) — and its app, its databases and its suite are that user's alone. `create`, `start`, `stop`, `restart`, `model` and `serve`, and inside the clone `tests`, `debug` and `stop`, refuse a caller who is not that user, root included, before anything is read or started: `systemctl --user` reaches the *caller's* manager, and an app started there would run with the caller's powers over the clone's code; the suite wipes a directory and drives the owner's Podman socket. The refusal is exit 1 and names the one command to run by hand, in the item's clone — `sudo loop scripts/data-ui item start <item>`, and so for each verb (`loop` is the driver repository's door into the loop user's environment). `status` and `psql` answer a member of the loop user's group where they stand: they read the 640 settings file, connect by TCP, and touch no unit and no container.

The app answers at `http://127.0.0.1:<HTTP_PORT>` — loopback only: no HAProxy, no hostname, no TLS — with the frontend at `/`. Its log is journald's: as the loop user, `journalctl --user -u dataui-item@<name> -f`; `item status` prints the line for whoever runs it, and `scripts/data-ui logs itm:<name> -f` runs that line's command for whoever runs it ([`logs`](#logs)). Swank listens on the item's `SWANK_PORT`, so a Slime client attaches to the app as a passenger, as it does to a profile's. The app logs at the item's `LOG_SEVERITY` (`INFO` as `item create` writes it), and a changed value takes effect at the next `item restart` ([Log severity](#log-severity)).

**Examples:**

    scripts/data-ui item status
    scripts/data-ui item which
    sudo loop scripts/data-ui item start simple-plan-sg_fix-eq
    sudo loop scripts/data-ui item model books
    restore-item-snapshot --dry-run simple-plan-sg fix-eq stg-todos-golden
    restore-item-snapshot simple-plan-sg fix-eq stg-todos-golden

#### `tests`

Runs the full FiveAM test suite against a dedicated test database. Output is suppressed except for test results. The database container is started and stopped automatically.

- **Database port:** 5445 (separate from the REPL database)

In an item's clone the same command runs on the item's own test database instead: a fresh one each run (its `pgdata-test/` is wiped first), left up afterwards for `psql --test`. Nothing it writes lands in the clone — the init SQL and the log go under `run/`. Without the item's settings file it refuses and names `item start`; it never falls back to 5445. The suite is the loop user's alone, like every verb that touches the item's app and databases: by hand, `sudo loop scripts/data-ui tests`. The suite's own image logs at `DEBUG` — `tests/test.log` in development, `run/test.log` in an item's clone; in a clone the test identity pins it there, whatever the shell or the item's settings file says ([Log severity](#log-severity)).

**Example:**

    scripts/data-ui tests

#### `debug`

Same as `tests` but with full output from PostgreSQL and Docker Compose visible. Useful for diagnosing failures. In an item's clone it too runs on the item's own test database.

**Example:**

    scripts/data-ui debug

#### `stop`

Stops and removes the test database container (including volumes). Normally not necessary — the `repl` and `tests` commands clean up after themselves. In an item's clone, where `tests` leaves the database up on purpose, `stop` is what removes the item's test database.

**Example:**

    scripts/data-ui stop

#### `stop-repl-db`

Stops and removes the dev REPL database container **and its volume** — the throwaway 5444 database that `repl` uses without a profile. Use it when a `repl` session died without cleaning up and the next `repl` fails with "port 5444 is already in use": `repl` removes its database only after its Lisp process exits, so a session killed together with its Emacs never gets there and the container keeps running. Deliberately manual — an orphaned database keeps its data until this verb runs, so snapshot it first if you want it. The REPL is down, so the save needs `FORCE=1`: `FORCE=1 scripts/data-ui snapshot save <name> dev:<model>`.

Takes no argument: a named REPL shares its profile's database with the app's systemd unit and is never touched. Exits 0 when there is nothing to remove. In an item's clone it refuses: it names the development database, which an item's clone never touches (`stop` there removes the item's test database).

**Example:**

    scripts/data-ui stop-repl-db

#### `field`

Reads a top-level field from `models/<model-name>.lisp` or `models/local/<model-name>.lisp` (set-model's order). Used internally by the deploy pipeline, but can be called directly.

**Example:**

    scripts/data-ui field todos title
    scripts/data-ui field todos name

#### `deploy`

    scripts/data-ui deploy <model-name> [--from REMOTE/BRANCH]
    scripts/data-ui deploy-bootstrap

Always deploys the **production checkout** (`$DEPLOY_CHECKOUT`, default `/data/data-ui/repos/production`): it fetches and fast-forwards a clean clone to `public/master` — or exactly `REMOTE/BRANCH` with `--from` (canonical remotes `public` and `private`) — prints the source and full SHA, and re-executes the production script there for the actual build (Docker image, manifests, k3d rollout, HAProxy routing). No production build uses the caller's HEAD, branch, working tree, or remotes; development dirt is irrelevant, and the production clone's dirt aborts selection. A checkout lock (`$CHECKOUT_LOCK_ROOT`) serializes deploys, deletes, and dry runs.

A Model Bank worker instead sets `MODEL_FILE` (a unique file under `models/local/deploy-incoming/`, ≤1 MiB, snapshotted + SHA-256-verified before any Git or network mutation); it is installed as a candidate and promoted to the stable `models/local/<name>.lisp` only after rollout plus both health gates. `DRY_RUN=1` still fetches, fast-forwards, compiles, and writes deploy state — it is **not** side-effect-free; it skips tagging, image build, and cluster mutation. `deploy-bootstrap` is the bootstrap-only mode for a fresh host: create/validate the production clone (and migrate legacy VIP identities, at cutover) without compiling, building, or touching the cluster.

Requirements:
- `sudo` access (for HAProxy configuration)
- A clean production clone (created by `deploy-bootstrap` on a fresh host)
- When run on a machine other than `DEPLOY_HOST`, the script forwards over ssh (`-t`) to a host-side launcher; the caller's repo is never inspected, cleaned, or pushed. The forwarder crosses only allowlisted variables **that the operator set** — script-defaulted values (site defaults, deploy-environment exports) stay local so the remote site's own defaults win; `REBUILD` and `MOVE` are forwarded, secrets never are.

On an explicit-DNS site (prod-2) the deploy's closing summary prints a publication verdict read from the live A record: **published** (row and record agree), **published but unrecorded** (the last cutover stopped after the DNS change — re-run `cutover`), **unpublished** (run `cutover`), or **publication unknown** (the Route 53 lookup failed). A registry configured on the site adds the pull-or-build cache in front of the compile (see docs/deployment.md → Two Production Sites).

A deploy of a canonical model (its file is `models/<name>.lisp` in the deployed revision, no `MODEL_FILE`) also writes Model Bank, after both health gates: the model's row is found by the code's declared `:name` and its Canonical tick, the old-code note is filed and verified, the deployed code is written, a missing row is created private to `models-user`, and one `Model Bank:` line reports the outcome before the closing summary. A `WARNING: Model Bank:` line means the row was left alone and the deploy is unaffected. The step speaks to Model Bank's REST API as the account named in `$DATA_UI_STATE/modelbank-sync.env` — at Model Bank's loopback port on the staging host, at `MODELBANK_SYNC_URL` anywhere else — and is skipped, with one line, without that file.

Deployment state (rendered manifests, `ports.lock`, per-instance secrets, orphaned candidates, recovery records) lives outside every repo in `/data/data-ui/deploy/`, and so does the Model Bank sync's credentials file, `/data/data-ui/modelbank-sync.env`.

**Examples:**

    scripts/data-ui deploy todos
    scripts/data-ui deploy todos --from private/master
    DRY_RUN=1 scripts/data-ui deploy todos

#### `deploy-from-modelbank`

    scripts/data-ui deploy-from-modelbank <row-name> [--site evo-x2|prod-2] [--from REMOTE/BRANCH]

Deploys a model straight from its Model Bank row, with no handoff file. On `evo-x2` (`STAGING_HOST`) the verb finds the `:models` row by its name (`model_name`, free text — `SceneBook`, `Mel's App`), reads the row's `:model` text from Model Bank's own PostgreSQL database through the `modelbank` host profile, stages the exact bytes as a private mode-600 `MODEL_FILE`, and hands it to the `deploy` path above unchanged. It is the CLI counterpart of the Deploy button (which is UI-triggered and site-blind): the first brick of "production models live in Model Bank".

**Behavior:**

- **Read-only against Model Bank, and local to evo-x2.** One parameterized `SELECT`, through the database keys of Model Bank's `profile.env`, in a subshell — `load_profile` is never called, so none of Model Bank's secrets, database name, or directories reach the deploy's environment. Nothing is written to Model Bank: `model_deploy_status` belongs to its worker and secrets to its `:secrets` table. The verb refuses to run anywhere but `STAGING_HOST`, and a production-only site (prod-2) refuses it at its boundary. The write-back a deploy of a canonical model makes to its Model Bank row (see `deploy` above) never runs here: a handoff deploy takes its code from a row, which is the source and not a target.
- **The deploy operand is the model's declared `:name`, not the row name.** The verb reads `:name` from the staged text (through `lisp/deployment.lisp`, before any Git or network work), validates it as a deploy operand, and passes it to `deploy`, which re-checks it — the `:name` equality and the canonical-collision refusal — exactly as for any `MODEL_FILE` deploy.
- **Every deploy gate applies unchanged:** regular file, ≤ 1 MiB (checked before SBCL starts), SHA-256 snapshot and candidate verification, `:name`/`:title`/`:version`/`:domain`, the compile gate, the canonical-collision refusal, the production lock, the curated build context, both health gates, and promotion to `models/local/<name>.lisp` only after both. `DRY_RUN=1`, `REBUILD=1`, and `MOVE=1` behave as for `deploy`.
- **`--site` selects the production site** (default `evo-x2`). `--site prod-2` rides the same SSH/scp handoff as `DEPLOY_HOST=prod-2 MODEL_FILE=... scripts/data-ui deploy <name>` (only operator-set variables cross), and an unpublished deploy still needs `scripts/data-ui cutover <name>` on prod-2. Without `--site`, an exported `DEPLOY_HOST` that names another site is refused rather than silently ignored in favor of the default: pass `--site`, or unset `DEPLOY_HOST`.
- **`--from` selects the source** exactly as `deploy --from` does (default `public/master`).
- **Refused before any database, temp-file, Git, or SSH work:** a missing or empty row name, unknown or malformed options (`--site=x` and `--from=x` spellings, duplicates, a site other than `evo-x2` or `prod-2`), and an ambient `MODEL_FILE` — the model always comes from the row; unset it, or use `deploy` with `MODEL_FILE`.
- **No leftover files.** The staged copy is removed on every exit — success, a refusal, a failed deploy, `SIGINT`, `SIGTERM` — including after a local deploy's `exec` into the production script.

A row that does not exist, whose `:model` is empty (`NULL` or `""`), does not read as a model, has no `:name`, or declares a `:name` that is not a deploy operand is refused before anything is deployed, with the row named in the message.

**Examples:**

    scripts/data-ui deploy-from-modelbank SceneBook
    scripts/data-ui deploy-from-modelbank "Mel's App" --site prod-2
    scripts/data-ui deploy-from-modelbank SceneBook --from private/master
    DRY_RUN=1 scripts/data-ui deploy-from-modelbank SceneBook

#### `delete`

Undeploys the named model's app, always through the **production checkout's** script (it never fetches, switches, or requires a clean tree; run from any cwd, it validates checkout and host, takes the production lock, and re-executes). Identity comes from the explicit `MODEL_FILE`, else the canonical `models/<name>.lisp` in the production clone, else the stable `models/local/<name>.lisp`; it is validated before any snapshot, confirmation, or destructive step. Before destroying anything, it saves a **farewell snapshot** of the instance's last state to the shared snapshot pool as `prd-<name>-last` (same `-last` slot shape as the staging stop verb; the `prd-` prefix keeps the two apart in the one flat pool, and it rotates if the same name is ever redeployed and deleted again). Then it deletes the Kubernetes namespace and persistent volumes, wipes application data on the host, removes the HAProxy backend and map entry, and removes deploy state (including secrets). Asks for confirmation unless `FORCE=1` is set.

A failed farewell save aborts the delete with the data still intact — re-run with `FORCE=1` to delete without the snapshot. A re-run after a partial delete skips the farewell (nothing left to save) and proceeds. Docker images and git release tags are left in place, as is the farewell snapshot itself.

**Examples:**

    scripts/data-ui delete todos
    FORCE=1 scripts/data-ui delete todos

#### `cutover`

    scripts/data-ui cutover <model-name>

Explicit-DNS sites (prod-2) only, and site-local (run on the site itself). Publishes an already-deployed app: a `deploy` on those sites never touches DNS — this verb does. In order: the namespace exists and the Deployment is available; this instance's public IP is an Elastic IP bound to **this** instance (the scratch-host refusal — `describe-addresses` must return exactly one matching row whose `InstanceId` equals this instance's IMDSv2 id); a pinned `/health` (resolved to the site's own address); the per-app A record UPSERT in the site's Route 53 zone via `ops/prod-2-dns.sh` (TTL 300, waited to INSYNC); a final pinned `/health`; and only then the manifest row — the record only ever asserts a verified publication. Idempotent: every step is safe to repeat, and a re-run after a half-finished cutover converges (the closing summary of an ordinary deploy names the pending state as "published but unrecorded").

#### `rebirth`

    scripts/data-ui rebirth --adopt-data
    scripts/data-ui rebirth --fresh-data

The site-local recovery verb for prod-2 (exactly one mode required). Never touches DNS and never upserts or removes manifest rows — a rebirth reuses the Elastic IP. A supervisor holds the production lock for the whole run, prepares the production checkout exactly as a deploy does, verifies every app's recovery inputs first (preflight: the manifest parses, every release record exists and its recorded image pulls from ECR, VIP model bytes exist, and under `--fresh-data` every backup selection is complete), then redeploys each manifest app through a per-app child envelope from its **recorded release image** (`DEPLOY_RECORDED_RELEASE=1`: pull-or-die, no compile/build/tag; the record's model hash is checked against the checkout first — a mismatch dies, a full-SHA mismatch proceeds with a warning). Under `--fresh-data` the S3 manifest is materialized locally and each app's freshest complete backup set is restored in the printed order (`~/bin/<app>-backup recover`); a populated destination files tree dies demanding `REBIRTH_ALLOW_POPULATED_FILES=1`. The first failure stops the run with the retry command. `REBIRTH_APPS="a b"` overrides the inventory (the default comes from manifest rows only — S3 backup prefixes never resurrect an app); `REBIRTH_ALLOW_BUILD=1` builds at HEAD instead of the recorded image.

#### `staging`

    scripts/data-ui staging update [--from REMOTE/BRANCH]
    scripts/data-ui staging activate-modelbank [--leave-unexposed|--expose]
    scripts/data-ui staging modelbank-orphans
    scripts/data-ui staging modelbank-running

Manages the staging environment at `$STAGING_CHECKOUT` (default `/data/data-ui/repos/staging`). `update` (default `private/master`) bootstraps/selects the staging clone under the staging + production locks, quiesces Model Bank first (unexpose + drain; the unit itself is never restarted by an update — it keeps its old loaded code until activation), builds the frontend there (`npm ci` + `npm run build`), pre-warms SBCL, installs the host ops files, and plainly restarts active non-Model-Bank profiles behind per-profile health gates. Model Bank activates separately via `activate-modelbank`, which takes both locks itself, restarts the unit, verifies journal/loopback/Swank identity, and with `--expose` restores the originally recorded exposure (the fast path revalidates without restarting when already activated at the current staging HEAD; a public/private protocol mismatch blocks `--expose`). `update` does the same Model Bank write as a deploy of a canonical model for every restarted profile's model, once all gates pass, and `activate-modelbank` for Model Bank's own row once its restart verifies. `modelbank-orphans` is a read-only report of deploy-incoming orphans; `modelbank-running` is the private drain query. See [deployment.md](deployment.md) and [ops/README.md](../ops/README.md) for the quiescence barrier, the `activation.state` contract, and the timer catch-up rules.

**Examples:**

    scripts/data-ui staging update
    scripts/data-ui staging update --from private/feature/x
    scripts/data-ui staging activate-modelbank --expose

#### `traffic`

Shows HAProxy's per-IP rate-limit counters (concurrent connections, connection rate, request rate) and flags clients near or over the limits. Requires `sudo` for the HAProxy admin socket.

**Example:**

    scripts/data-ui traffic

#### `swank`

Manages Swank tunnels from a workstation to production deploys so `M-x slime-connect` reaches a live deployed image on either production site (see [deployment.md](deployment.md#connecting-a-repl-to-the-live-app)).

Subcommands:

- `start <production-site> <model> [<local-port>]` — Start a Swank tunnel to `<model>` on `<production-site>` (default local port `4005`) and print the `M-x slime-connect` line
- `stop <production-site> <model>` — Stop and remove the tunnel unit(s) for `<production-site>` + `<model>` (port is read from this workstation's local unit)
- `list` — List active and inactive Swank tunnel units with both local and remote states

Behavior and rules:

- **Workstation-only:** refuses on production-only hosts (`SITE_PRODUCTION_ONLY`, e.g. `prod-2`). Everything is ssh-push from the workstation; sites hold only the transient systemd user units.
- **One-hop vs two-hop:** when `<production-site>` equals this host's `local_site`, creates a single local systemd user unit (`dataui-swank-forward-<model>-<port>.service`) running `kubectl port-forward`. Otherwise creates a remote `kubectl port-forward` user unit on `<production-site>` plus a local ssh tunnel unit (`dataui-swank-tunnel-<site>-<model>.service`). Two-hop requires a working `ssh` Host alias matching `<production-site>`.
- **Started, not enabled:** units live in `~/.config/systemd/user/`, use `Restart=on-failure`, and are started rather than enabled so they survive terminal disconnects but do not resurrect after reboot. Units are the only state.
- **Pre-flight and refusals:** refuses on duplicate local tunnels for the same `<site>` + `<model>`, on local or remote live-listener port collisions (`ss -ltn`), on a missing deployment, or when the deployment lacks `SWANK_PORT` (`:repl nil`). On two-hop `stop`, if no local tunnel unit exists on this workstation, never removes a remote forward unit (it may belong to another workstation) — instead names any matching remote units and prints the explicit cleanup command.

**Examples:**

    scripts/data-ui swank start evo-x2 scenebook
    scripts/data-ui swank start prod-2 backlog 4006
    scripts/data-ui swank list
    scripts/data-ui swank stop prod-2 backlog

#### `snapshot`

Saves or restores a snapshot between explicit environments. A snapshot is a portable artifact in one shared pool — not "a profile's memory" — aimed wherever the command says.

Subcommands:

- `save [<site>:]<name> <src-address>` — Save the source's database state (a site prefix saves on that site: see *Site prefixes* below)
- `restore <name> <dst-address>` — Restore a snapshot onto a destination (then the automatic post-restore orphan sweep)
- `sweep-orphans <dst-address>` — Re-run the post-restore orphan sweep standalone: the same report, safety gate, DELETE, and post-verify the restore path runs, without a restore — for testing the gate and for re-running after a NOT-SAFE verdict is healed. The address resolves for the exports only; the verb never quiesces, never revives (on `prd:` the app stays at 1 replica throughout), and reads no model — the database's own FK graph is the truth. Exits 0 swept clean (or nothing to sweep), 1 refused (NOT SAFE or a failed sweep query)
- `list [<site>:]` — List the shared pool; names + provenance. No operand is this site's pool; `list prod-2:` is that site's whole pool
- `copy [<site>:]<src-name> [<site>:]<dst-name> [<model>]` — Copy a snapshot triple to a new name in the pool, or between two sites' pools; with `<model>`, the copy's `.meta` is retargeted to that model (for restoring into a renamed instance; see [snapshots.md](snapshots.md#copying-a-snapshot))
- `drop <name>` — Delete a snapshot (dump + files tar + .meta)
- `migrate` — One-time maintenance: rename legacy slots, stub .meta (idempotent)

**Addresses:** every address is `<qualifier>:<name>`, both tokens mandatory on `save` / `restore` — no defaults, no unqualified fallback. The one-arg forms (`snapshot restore books`, `snapshot save books-1`) are hard errors that name both legal shapes. The second token is the SOURCE on `save`, the DESTINATION on `restore` — same position, same vocabulary, role fixed by the verb.

- `dev:<model>` — the built-in dev environment (the 5444 REPL), asserting the loaded model: `dev:books` requires `models/books.lisp` or `models/local/books.lisp` (set-model's order) and confirms the live model via `/api/info` when reachable
- `stg:<profile>` — a host profile: `stg:books` resolves `/data/data-ui/profiles/books/profile.env`; model identity is its `MODEL_NAME` (the colon-tail is a PROFILE name, not a model name: `stg:mybooks` may run `MODEL_NAME=todos`)
- `itm:<item>` — a backlog item's own app database, an [item environment](#item-environments): `itm:simple-plan-sg_fix-eq` resolves `/data/driver/simple-plan-sg/fix-eq/run/profile.env` (the tail is the item's short name, `<agent-config>_<item-slug>`); model identity is its `MODEL_NAME`. Stays on the invoking script like `dev:`, and since the item's compose file is recorded absolutely, any checkout's script can address it. The supported restore is `item start --from <snapshot>`, with the app down — by hand through `restore-item-snapshot`, since the loop user cannot read the pool on evo-x2 ([Item environments](#item-environments))
- `prd:<instance>` — a k3d production deploy: `prd:todos` resolves from the live cluster (namespace `dataui-<name>`, its Secret, the files PV). The tail IS the model name. Must run on the deploy host (`$DEPLOY_HOST`) — `restore` and `sweep-orphans` always do — from a checkout (the verb `cd`s there like the demo verbs — it shells out to `lisp/deployment.lisp` for best-effort model-version reads). There is no ssh re-exec: snapshots read cluster truth and host files that only exist on the deploy host. A site-prefixed `save` is the one exception: `save prod-2:keep-1 prd:backlog` is re-run on the site that owns the pool, so the address resolves where its namespace lives.

Qualifiers are case-sensitive and resolved through a four-arm registry (`dev`, `stg`, `itm`, `prd`). Snapshot names share the profile charset (`^[A-Za-z0-9][A-Za-z0-9_-]*$`) — a colon in a name slot is a site prefix, never an address: `snapshot save stg:books stg:books` is a parse error, not a minted file (in a name slot `stg:` is an address qualifier, not a site, and the refusal is local). Inside an item's clone a `dev:` address is refused: it names the development database, which an item's clone never touches.

**Site prefixes:** `<site>:` before a snapshot *name* — on `list`, `save` and `copy` — names another site's pool; no prefix, or a prefix naming this site, means this site's pool. The site is its ssh Host alias, the name deploys already depend on (`DEPLOY_HOST=prod-2` is run literally as `ssh prod-2`), and there is no map of sites: before anything moves, the verb reads the remote's own marker back over ssh and requires it to equal the typed name, so a stale alias can never copy to the wrong site. `list prod-2:` lists a site's whole pool; `save prod-2:keep-1 prd:backlog` saves on the spot; `copy prod-2:keep-1 keep-1` pulls, `copy keep-1 prod-2:keep-1` pushes, `copy prod-2:a prod-2:b` is the in-pool copy run there, and two other sites relay through the invoking host. The remote half is the site's own production clone running `snapshot site <op>` — internal, never typed. Across sites the transport is scp with a size and sha256 check per file: a pull is verified here against the source site's digests, a push is verified on the destination before anything moves, and the files land on temp names and move onto the slot names only once every file verified (the dump last), so a failed transfer leaves nothing behind — a copy is never a restore, and it prints the restore line instead. An existing destination is refused unless `FORCE=1`, and `FORCE` never overrides a failed check. ssh and scp never prompt: a first-ever connection learns the host key, a changed key still refuses. A production-only site (`prod-2`) exchanges pools only with other production-only sites — any operand naming `evo-x2:` is refused there; from evo-x2 both directions with prod-2 work. `restore` and `drop` stay site-local and take no prefix. A site whose production clone predates these verbs answers `did not answer the site protocol`: its next deploy carries them.

Snapshots live in the shared pool `/data/data-ui/snapshots/` (the `DATA_UI_STATE` root; see [Host profiles](#host-profiles)). Dump and restore run inside the PostgreSQL server container (`compose exec` for `dev:` / `stg:` / `itm:`, `kubectl exec -i` into the postgres Deployment for `prd:`), so the client tools always match the server version.

**The .meta manifest:** `save` writes `<name>.meta` beside the pair — key=value lines (model, source-address, timestamp; model-version best-effort via the model file). Nothing in `.meta` comes from `/api/info`. `restore` refuses a model mismatch (`.meta.model` vs the destination address's model — never FORCE-able) and warns when both sides carry a model version and they differ. A missing `.meta` (old snapshots) warns — provenance unknown — then proceeds.

**Password re-stamping:** auth rows travel with the dump; the destination's `ADMIN_PASSWORD` does not. After a successful `pg_restore`, restore unconditionally re-stamps the destination's own admin password hash (`UPDATE users SET password_hash = ... WHERE user_name = 'admin'`, the hash computed exactly as rbac's `a:password-hash` does it). The working admin password after any restore is therefore the destination's own: the static `admin-password-1` for `dev:`, the `ADMIN_PASSWORD` line in `profile.env` for `stg:` and for `itm:` (an item's is development's value), the cluster Secret's `admin-password` key for `prd:`. Cross-environment restores still print a NOTICE (auth rows otherwise traveled; log in again — sessions break because the user table was swapped, and the dest `JWT_SECRET` is unchanged). A snapshot carrying a foreign admin hash — the historical residue of cross-env auditions — is neutralized by the next restore into any environment.

**Unreachable `/api/info`:** a login 401 is never "app down" (it is the expected residue of a cross-env restore) and can never be the source of identity. Policy splits by verb:

- `save` + unreachable `dev:` refuses (start the dev REPL first) unless `FORCE=1`
- `save` + unreachable `stg:` skips the confirm quietly (identity is `profile.env`, already checked)
- `save` + unreachable `itm:` proceeds with no note (identity is the item's `run/profile.env`, already checked)
- `save` + unreachable `prd:` skips the confirm quietly (identity is the namespace + Secret, already checked)
- `restore` + unreachable (either qualifier) skips the confirm — the app down is the natural restore shape (the nightly reset and the stop verb's p-last refresh both depend on this branch); under `prd:` the confirm is skipped outright — before the scale-to-0 it could only refuse on stale live-app state (the one thing the restore replaces), after it the app is down by design

(The historical "401 with the app up" save residue — a cross-env restore leaving the DB answering to the source's password — is gone: restore re-stamps the destination's own admin hash.)

**Files side:** a snapshot is a triple — `<name>.dump` (the database), `<name>.files.tar.gz` (the `DOCUMENT_ROOT` tree, whenever it exists at save time), and `<name>.meta`. The tar is optional throughout: snapshots without one restore the database only, and a save with a missing `DOCUMENT_ROOT` warns and saves the DB alone (still dropping a stale tar). The tar packs the tree under a canonical top-level `files/` entry regardless of the source's basename (dev packs `tests/shared-files/`, stg packs `profiles/<p>/files/`), so tars are portable across environments; restore accepts exactly one top-level directory of any name and renames it to the destination's `DOCUMENT_ROOT` basename during the swap — old tars on disk become portable retroactively.

Restore swaps, never deletes-then-untars: extract to staging, move the old tree aside as `files.pre-restore-<timestamp>`, move the fresh one in, and delete the old copy only after the swap succeeds. An unreadable or wrong-layout tar dies with the database restored and the files left untouched. If the swap itself is interrupted between the two `mv`s, the `.pre-restore-` copy (timestamped, beside `DOCUMENT_ROOT`) recovers the previous tree by a manual `mv`. `FS_TEMP_DIRECTORY` (two-phase upload staging) is a sibling of `files/`, so staging garbage is deliberately not captured.

**How restore works:** before touching anything, the restore checks the `.meta` model against the destination address, validates the snapshot as a readable archive (`pg_restore -l`), and stages a safety dump (plus the current files tree) to temp names. It then drops the entire `public` schema (tables, functions, triggers, sequences), recreates it, and loads the dump with `--single-transaction`, so a mid-restore failure leaves the schema as it was. If the restore fails, the script rolls back from the staged dump. On success the staged triple rotates onto the `<dest>-prerestore` slot (keyed on the destination address, colon → dash: `stg-books-prerestore`, `dev-books-prerestore`, `prd-books-prerestore`) — the pre-restore state is kept findable, the slot carries its own `.meta`, and it is overwritten by the next restore. On modelbank, that slot may be the only copy of the grungy state being destroyed, so copy it aside first when it matters. `save` stages the triple and moves it onto the slot names only when dump + `.meta` succeeded (a new dump beside a stale tar is a mixed state). Both commands require the destination's PostgreSQL to be running (`scripts/data-ui db` or `repl` for `dev:`, `e-demo start` / `demo start` for `stg:`, `item start` for `itm:`, the postgres Deployment being Ready for `prd:`).

**The post-restore orphan sweep:** after the success line (on `prd:`, after the revive — the app is serving), every restore automatically sweeps orphaned `resources` rows: the row-resourced table set derives from the database's FK graph (filtered to id-column FKs, so `resource_roles` never counts; never hardcoded — every model derives its own set), a report prints per table (res / rows / orphans / roleless-by-id / rows-without-resource, plus prefixes of dropped types as inert, unswept), and the sweep proceeds only when the by-id set is complete and roled everywhere (the manual recipe's SAFE TO SWEEP verdict, enforced in code). SAFE + orphans → one prefix-scoped DELETE (role links cascade), post-verify, exit 0. NOT SAFE → nothing deleted, the restore itself completed (the database is the dump, the app is up), exit 1 with a healing pointer: re-stamp or mint by id, never through the name-based rbac API; then re-run `snapshot sweep-orphans <dst-address>`. A source slot that will be restored again (a golden) must be healed and re-taken, or every later restore of it refuses again. No backup artifacts: the rollback is the snapshot itself (re-restore re-imports the orphans and the sweep converges — idempotent). Unsafe is never FORCE-able, like a model mismatch. The verdict rides the restore's exit status only — it never changes the restore's outcome or the app's availability. The one non-fatal caller is a `rebirth --fresh-data` recovery sequence: every restore but the last of the printed set warns instead of exiting 1 (an earlier verdict must not stop the sequence before fresher data lands); the last one is fatal exactly as a standalone restore's is. Hand-run runbook sequences are always fatal — never generalize "earlier restores only warn" beyond the rebirth loop.

**`prd:` restore downtime (ratified):** a `prd:` destination is deliberately stricter. Every check that can fail (model match, archive TOC, postgres reachable) runs *before* any scale, so a typo or corrupt archive dies with prod still up. Only then does the restore scale the app Deployment to 0 and wait until the pod is actually gone (the files PVC is RWO; a Terminating pod still holds the mount). The safety dump, schema drop, restore, files swap, and admin re-stamp all happen with the app down; the coda scales back to 1, waits for Ready, and requires HTTP 200 on `/health` via the loopback hop (any other answer is failure and names the prerestore slot). Never a live-app restore — prod downtime beats it while there are no transactions. An EXIT trap bounds the availability window: if the process is killed between the scale-to-0 and the revive, it restores any mid-swap files tree, scales the app back to 1, and prints an honest statement — which of the prerestore-slot-needed / drop-not-started / database-restored states holds. `kill -9` is the exception no trap covers: the app stays at 0 and the manual revive is `kubectl -n dataui-<name> scale deploy/dataui-<name> --replicas=1`.

**Named slots:** slots key on the destination address — `stg-<p>-golden` (deliberate: nightly reset source for e-demos, manual grungy-day restore on modelbank), `stg-<p>-last` (automatic, refreshed by the stop verb: the state at the last deliberate pause), `stg-<p>-prerestore` / `dev-<model>-prerestore` / `itm-<item>-prerestore` / `prd-<name>-prerestore` (automatic, rotated by restore; dev, itm and prd have no golden/last — no nightly reset, no stop verb rewrites their history). Nothing accumulates; the dated `pre-restore-*` branch is retired. Hand-named snapshots are deliberate history. Reserved names (runbook note): a hand-run `save` naming a slot overwrites it; a hand-run `drop` of a slot silently kills the nightly's golden (or the demo class's last) — no confirmation exists; and the pool is flat, not per-address — `save books-1 stg:books` then `save books-1 dev:books` overwrites the first.

**Typical workflows:**

Audition new data in stg, then discard it:

    scripts/data-ui snapshot save books-1 dev:books
    scripts/data-ui snapshot restore books-1 stg:books
    # ... play in stg; the 04:10 timer restores stg-books-golden

Promote auditioned data to golden:

    scripts/data-ui snapshot save stg-books-golden stg:books

Staging data into dev:

    scripts/data-ui snapshot restore stg-books-golden dev:books

Seed a production deploy from a saved snapshot:

    scripts/data-ui snapshot save chores-initial stg:chores
    scripts/data-ui deploy chores
    scripts/data-ui snapshot restore chores-initial prd:chores
    # then log in with the cluster Secret's admin-password

Back up (and recover) a production instance:

    scripts/data-ui snapshot save chores-backup prd:chores
    scripts/data-ui snapshot restore prd-chores-prerestore prd:chores

**Seeding a renamed instance:** a `prd:` address asserts the instance name as the model, so `stg-todos-golden` (model `todos`) cannot restore into `prd:todos-hannah` directly. Copy it under a new name with the model retargeted, then restore the copy:

    scripts/data-ui snapshot copy stg-todos-golden hannah-todos-seed todos-hannah
    scripts/data-ui snapshot restore hannah-todos-seed prd:todos-hannah

**Listing and deleting snapshots:**

    scripts/data-ui snapshot list
    scripts/data-ui snapshot drop books-1

**One-time migration:** after landing this CLI on a host with legacy profile-keyed slots, run `scripts/data-ui snapshot migrate` (as the state's owner — macnod, never sudo: the pool is macnod-owned and a root-written stub `.meta` sits unwritable in the next save's way). It renames `<p>-{golden,last,prerestore}` to `stg-<p>-*` and writes stub `.meta` files, idempotently per file — safe to re-run if interrupted. The CLI change, the migration, and the ops-script reinstall are one atomic change before the 04:10 timer can fire (disable the timer across the window).

#### `help`

Displays the built-in help text.

#### `e-demo` / `demo`

Demo lifecycle verbs for host profiles. `e-demo` is the *ephemeral* class (data is disposable, included in the 04:10 nightly golden reset); `demo` is the persistent class (no nightly reset; the golden stays manual-only).

- `e-demo start <profile> [--from <snapshot>]` — start (optionally seeding from a named snapshot instead of the golden)
- `e-demo stop <profile>` — teardown; refreshes the `stg-<p>-last` snapshot first
- `e-demo reset [profile...]` — nightly golden reset on demand: no args = every enabled e-demo; explicit profiles bypass the enabled check
- `demo start|stop|reset` — same verbs for the persistent class

Both drive the `dataui@<profile>` systemd units. See [Host profiles](#host-profiles) and [snapshots.md](snapshots.md).

### Publication order

`profile create <model>` runs in the staging checkout, so it reads staging's model files: a committed model must be published to the staging upstream (normally `private/master`) and delivered by `staging update` *before* `profile create` can see it, and a local-only model must be delivered by `profile install-model <model>` from the development checkout. `create` resolves both locations (set-model's order: `models/<model>.lisp`, then `models/local/<model>.lisp`).

### Host profiles

Named local instances live under `/data/data-ui/profiles/` (the `DATA_UI_STATE` root, env-overridable; snapshots under `/data/data-ui/snapshots/`, deploy state under `/data/data-ui/deploy/`). A profile exists if and only if `<name>/profile.env` exists. Profile identity is the directory name. Create profiles with `profile create` and destroy them with `profile delete`. A primary profile can be made publicly reachable through HAProxy with `profile expose` (staging hostname: the model's `:domain-stg`, or the `-stg`-suffixed `:domain`; see [Environments](deployment.md#environments)) and removed again with `profile unexpose`.

Unnamed `repl` / `db` / `psql` still use built-in dev defaults (HTTP 8081, Swank 4010, DB 5444, `tests/shared-files/`) and do not create a profile.

`profile.env` is the complete partition. Required keys:

- `HTTP_PORT`, `SWANK_PORT`, `SWANK_INTERFACE`
- `DB_PORT`, `DB_NAME`, `DB_USER`, `DB_PASSWORD`
- `DB_CONTAINER`, `DB_SERVICE`, `DB_DOCKER_COMPOSE`
- `PGDATA_DIR`, `PG_UID`, `PG_GID` (the pgdata bind mount and the unit user's ids — never `$(id -u)` of the caller)
- `ADMIN_PASSWORD`, `JWT_SECRET`
- `DOCUMENT_ROOT`, `FS_TEMP_DIRECTORY`, `LOG_FILE`
- `MODEL_NAME`

Optional keys:

- `HTTP_HOST`, `DB_HOST`, `WEB_DIRECTORY`, `LOG_SEVERITY`, `RUN_TESTS`
- `PROTECTED_USERS` (FR-12; stamped `demos`)
- `DEMO_CLASS` (D14; stamped `e-demo` or `demo` by the start verb — absent = not in the nightly set)

`LOG_SEVERITY` is optional because an absent or blank value means `INFO`, and `profile create` writes `INFO` outright: the image opens its one log sink at that threshold, and a changed value takes effect at the profile's next start. [Log severity](#log-severity) has the four accepted values, the startup refusal, and the rollout note for profiles whose file was written before the variable reached the sink.
Per-profile runtime files live beside `profile.env`:

- `repl.log` (`LOG_FILE` default; the systemd unit wrapper unsets it, so demo units log to journald instead)
- `files/` (`DOCUMENT_ROOT`)
- `temp/` (`FS_TEMP_DIRECTORY`)

`ports.lock` (deploy-side port cache) lives under `/data/data-ui/deploy/`. Local file data does not live under `~/k3d/volumes/`; that tree is for cluster PVs.

Postgres data for a named profile lives in the bind-mounted `<profile>/pgdata/` directory (D16; mode 700, owned by the unit user — the container runs as that uid via `user:` in `ops/pg-profile.yaml`, and the DB port publishes loopback-only). Profile databases use `ops/pg-profile.yaml`; the old `tests/docker-compose-pg-data-ui-repl.yaml` remains for the dev `repl` verb only.

Demo profiles run as systemd units (`ops/dataui@.service` + `/usr/local/lib/data-ui/profile-run.sh`), started with the lifecycle verbs — `e-demo start/stop/reset <p>` (nightly-reset class) and `demo start/stop/reset <p>` (no-reset class). `reset` is the nightly golden reset on demand: no args (e-demo only) runs the enabled set through `dataui-reset.service`; explicit profiles (either verb) run the grungy-day restore, any class. Ops installation belongs to `staging update` alone: `reset` never reinstalls `ops/petting-zoo-reset.sh`, and explicit-name resets keep running the installed `/usr/local/lib/data-ui/` copy unchanged — the 04:10 timer runs the installed copy, not the checkout's. `repl` is a development verb for the throwaway 5444 database; there is no REPL path into a demo profile — Slime attaches as a passenger to the unit's swank port.

### Item environments

A host profile runs a *model* from the staging checkout. An **item environment** runs a *checkout*: each backlog item the planning driver works on has a clone of its own, and that clone gets a running app of its own. Item clones are the fourth kind of source checkout ([deployment.md](deployment.md#source-environments-four-checkouts)); the driver (`~/r/backlog-driver`) makes and deletes them, never a hand.

```
/data/driver/{agent-config}/{item-slug}/
  repo/          the item's clone of private/master, on master
  run/           profile.env, files/, temp/, test.log, init.sql, and the driver's item.json
  pgdata/        the app database (a bind mount, mode 700)
  pgdata-test/   the test database (a bind mount, mode 700; wiped at the start of every test run)
```

This layout stands under `DATA_UI_DRIVER_ROOT` (default `/data/driver`). An item's short name is `<agent-config>_<item-slug>`, taken from its folder path.

`run/profile.env` is written once, by `item create`. It borrows a profile's vocabulary and its file name — the snapshot code's messages name `profile.env` — but it is not a profile: nothing under `/data/data-ui/profiles/` is read or written on its behalf, and `profile list` does not show it. Keys:

- `HTTP_PORT`, `SWANK_PORT`, `SWANK_INTERFACE`, `DB_PORT`; `TEST_HTTP_PORT`, `TEST_SWANK_PORT`, `TEST_DB_PORT`
- `DB_NAME`, `DB_USER`, `DB_PASSWORD`, `DB_HOST`, `HTTP_HOST`
- `DB_CONTAINER`, `DB_SERVICE`, `DB_DOCKER_COMPOSE` (absolute — the clone's `ops/pg-profile.yaml` — so any checkout's script can act on it), `PGDATA_DIR`, `PG_UID`, `PG_GID`
- `TEST_DB_CONTAINER`, `TEST_PGDATA_DIR`
- `ADMIN_PASSWORD`, `JWT_SECRET`
- `DOCUMENT_ROOT`, `FS_TEMP_DIRECTORY` (under `run/`, outside the clone, so nothing a run writes lands in the working tree)
- `MODEL_NAME`, `WEB_DIRECTORY`, `LOG_SEVERITY` (`INFO`), `RUN_TESTS`, `PUBLIC_ORIGIN`
- `ITEM_NAME`, `ITEM_DIR`

There is no `LOG_FILE` (journald owns the log), no `PROTECTED_USERS` and no `DEMO_CLASS`. A file missing a required key is refused loudly, never made up. It holds secrets and is mode 640: the owner's group reads it — the member who reviews and commits in the clone, and the staging checkout's port allocator, which reads every item's claims — nobody else, and only the owner writes it. `PG_UID` and `PG_GID` are the ids of the item folder's owner. No log line and no launched run's environment carries a secret. `LOG_SEVERITY=INFO` is the item's running severity: the image reads it at load and `init` opens its one log sink at that threshold (`install-log-sink`, `lisp/startup.lisp`), while the suite's own image is pinned to `DEBUG`. To debug an item at debug severity, change that line to `LOG_SEVERITY=DEBUG` and run `sudo loop scripts/data-ui item restart` in the clone; restore `INFO` the same way ([Log severity](#log-severity)).

Six ports per item, claimed from `item create` until the folder goes, running or not. The allocator is one union: `collect_taken_ports` reads every item's `run/profile.env`, so `profile create` can never take a stopped item's port, and `item create` reads the profiles' files and the live listeners in return. The app draws from 8183 (HTTP), 4112 (Swank) and 5547 (database) — a hundred above the profiles' bases — and the test identity takes the next free port of each sequence.

The item folder — its clone, its databases and its settings file — belongs to the **loop user**: the system user the planning driver runs as, which owns `/data/driver` and nothing else of the host (the driver repository's README, *The loop user*). The unit is `dataui-item@.service`, a systemd *user* unit of the loop user's own manager. Its template (`ops/dataui-item@.service.in`, rendered into `/etc/systemd/user/`) and its `ExecStart` shim (`ops/item-run`: it enters the item's clone and execs the clone's own `scripts/data-ui item serve`) live in the driver repository, and that repository's `ops/install.sh` installs them. Nothing is installed by `staging update`. Both databases — the app's and the test identity's — run on `ops/pg-profile.yaml`: loopback only, on a mode-700 bind mount, as containers of the loop user's rootless Podman (`podman.socket` in its manager, reached through `DOCKER_HOST=unix:///run/user/<uid>/podman/podman.sock`). The rootful daemon's `docker ps` does not list them; `sudo loop docker ps` does. The test database's container and compose project are `pg-data-ui-item-test-<name>`.

The verbs that run the item's app, its databases and its suite are the loop user's alone: by hand they go through `sudo loop`, in the item's clone. What reads only — `item status`, `psql` — answers a member of the loop user's group where they stand.

**To restore a snapshot into an item** is one command by hand: `restore-item-snapshot <agent-config> <item-slug> <snapshot>` (`~/bin` on evo-x2, outside this repository; `--dry-run` checks everything and prints the plan). It is the owner's verbs in order — `item stop`, `item model <model>` when the snapshot's model is not the item's, then `item start --from <snapshot>` — with the driver's lock (`/data/driver/driver.lock`) held from the stop until the item is started again, so no wake starts the item, or a run on it, over the restore. What the item held is kept in the pool as `itm-<agent-config>_<item-slug>-prerestore`; restoring that name undoes it. The bare verb does not run as the loop user on evo-x2: the restore reads the snapshot from the pool, and writes its staged safety dump and its pre-restore slot there, while the loop user is denied everything under `/data` but the driver's root. The script copies the snapshot to a directory of the loop user's own and points that one verb at it with `DATA_UI_STATE` — that verb alone, for `item start` without `--from` makes an item's environment when the folder has none, and its port allocator would then see no profiles.

    sudo loop scripts/data-ui item start simple-plan-sg_fix-eq   # the app up for good
    sudo loop scripts/data-ui item restart                       # the clone's code and MODEL_NAME as they stand
    sudo loop scripts/data-ui item model books                   # another model at the next start
    restore-item-snapshot --dry-run simple-plan-sg fix-eq stg-todos-golden
    restore-item-snapshot simple-plan-sg fix-eq stg-todos-golden
    sudo loop scripts/data-ui tests                              # the suite, on the item's own test database
    scripts/data-ui item status                     # ports, state, URL; exit 0 once the app answers
    scripts/data-ui psql -c 'select 1'              # the app database
    scripts/data-ui psql --test -c 'select 1'       # the test database the run left up
    scripts/data-ui item which                      # which item this checkout is
    ~/r/backlog-driver/data-ui-eval '(+ 1 2)'       # a form in the item's image, from the clone

In an item's clone, `repl`, `db`, `stop-repl-db` and `dev:` snapshot addresses refuse: each names the development environment, which an item's clone never touches (`psql dev:<model>` is refused the same way: development is bare `psql`). A profile named as an argument (`psql books`, `repl books`) still routes to the staging checkout, as from any other checkout. A `psql` target that is an address (`psql stg:books`, `psql itm:<another item>`, `psql prd:<name>`) stays in the clone's own script and asks like every named target; `itm:` naming the clone's own item, typed in its clone, asks nothing there — it is the database bare `psql` opens.

The driver starts an item's app before each run and stops it before it deletes the folder. `driver status` lists each folder's URL and who owns the root. By hand, a member of the loop user's group gets the clone's path and app URL from `driver env ensure "<title>"`, which for them makes nothing and starts nothing — it prints the `eval` lines, and on standard error the one command that starts the app as the owner.

### Environment Variables

The script reads several environment variables with hardcoded defaults. Override them by exporting before invocation. The deploy subset is also tabulated in [deployment.md](deployment.md#deploying-from-another-machine).

**Database:**

- `DB_HOST` (default: `127.0.0.1`)
- `DB_PORT` (default: varies by subcommand — 5444 for repl, 5445 for tests)
- `DB_NAME` (default: `dataui`)
- `DB_USER` (default: `dataui`)
- `DB_PASSWORD` (default: `dataui-password`)

**Application:**

- `HTTP_HOST` (default: `127.0.0.1`)
- `HTTP_PORT` (default: varies by subcommand — 8081 for repl)
- `ADMIN_PASSWORD` (default: `admin-password-1` — the static development admin password; profiles and deploys carry their own. Snapshot restore re-stamps this value — the destination's own — into the restored database's admin hash.)
- `LOG_SEVERITY` (default: `INFO` when unset or blank; `repl` and `tests` in the development checkout default it to `DEBUG`, keeping an exported value) — the threshold of the process's one log sink: `debug`, `info`, `warn` or `error`; any other word refuses the start. See [Log severity](#log-severity)

**Deployment (override with environment variables):**

- `DEPLOY_HOST` (default: `evo-x2`; on a host whose site marker — `$DATA_UI_STATE/site` — names a site, the site default applies, e.g. `prod-2`)
- `DEPLOY_CHECKOUT` (default: `/data/data-ui/repos/production`)
- `DEPLOY_STATE_DIR` (default: `/data/data-ui/deploy/`)
- `DATA_UI_STATE` (default: `/data/data-ui`; the root for profiles, snapshots, deploy state, and the site marker)
- `DATA_UI_DRIVER_ROOT` (default: `/data/driver`; the root of the item environments' folders, `/data/driver/{agent-config}/{item-slug}/`. The profile port allocator reads every item's `run/profile.env` under it, so the two never take each other's ports)
- `ITEM_STOP_WAIT` (default: `120`; how many seconds `item stop` waits for the item's two database containers to go before it exits non-zero)
- `K3D_CLUSTER` (default: `evo-x2`; site default on prod-2: `prod-2`)
- `IMAGE_REGISTRY` (unset on evo-x2; prod-2's site default is the ECR registry — arms the registry cache path)
- `REBUILD` (set to `1` to skip the registry probe, build, and push over the same content tag)
- `MOVE` (set to `1` to override the wrong-site guard and pin the public health gate to loopback)
- `DEPLOY_RECORDED_RELEASE` (set to `1` to redeploy the app's recorded image — the rebirth path; pull-or-die, no compile/build/tag, facts from the record)
- `SITE_DNS_MODE` (`wildcard` | `explicit`; prod-2's site default is `explicit`), `SITE_DNS_ZONE_ID`, `SITE_WILDCARD_ZONE`, `SITE_STATE_URI`, `SITE_PRODUCTION_ONLY`, `SITE_PUBLIC_IP`, `SITE_HEALTH_IP` (the per-site settings; see docs/deployment.md → Two Production Sites)
- `REBIRTH_APPS`, `REBIRTH_ALLOW_BUILD`, `REBIRTH_ALLOW_POPULATED_FILES` (rebirth overrides)
- `DRY_RUN` (set to `1` for dry-run deploys)
- `FORCE` (set to `1` to skip the delete / profile-delete confirmations and the question a named `psql` target asks, to let `snapshot copy` overwrite an existing destination, to skip the delete verb's farewell snapshot (`prd-<name>-last`), and as the one escape when `snapshot save` hits an unreachable `dev:` `/api/info`. It NEVER overrides a snapshot model mismatch, and the restore-unreachable skip needs no FORCE.)

### Log severity

`LOG_SEVERITY` is the threshold of the process's one p-log sink: the image reads it once, at load (`log-severity`, `lisp/data-ui.lisp`), and `init` opens the sink at it (`install-log-sink`, `lisp/startup.lisp`). Four values are accepted — `debug`, `info`, `warn`, `error`, in any case, with surrounding space ignored — and an entry is written when its severity is at or above the threshold. Unset or blank means `INFO`. Any other word (`warning` is not an alias) refuses the start: the image signals before a sink or Swank opens, naming the word and the four accepted, so a typo cannot silently select a level.

Each launch path writes its own value, and no verb changes it afterwards:

- development: `repl` without a profile, and `tests` in the development checkout, default to `DEBUG` (an exported `LOG_SEVERITY` is kept as it stands, so a bad exported word refuses that start too)
- a host profile: `INFO`, as `profile create` writes it — a profile created before the variable reached the sink may still say `LOG_SEVERITY=DEBUG`
- an item environment: `INFO` in `run/profile.env`; the suite's own image is pinned to `DEBUG` whatever that file or the shell says, so the item's `run/test.log` keeps its debug lines
- production: `LOG_SEVERITY=INFO` in the deploy template's app container

There is no live setter. To change a running instance's severity, change its environment and restart it: edit `profile.env` and `e-demo stop` / `e-demo start` (or the `demo` pair) for a profile; edit `run/profile.env` and `sudo loop scripts/data-ui item restart` in the item's clone for an item; `kubectl set env` and a rollout, or a redeploy on an edited template, for a production app. The start's log then opens with the confirmation — `"in":"install-log-sink","status":"log sink open"` — whose top-level `severity` field names the level the sink took.

At `INFO` and above a log line from this repository carries no credential it knows by shape: the access line's URI hides a `?token=` value, a `/api/value-id` lookup on a credential field, and a `filters` parameter that names one, and the two error funnels (`report-e` / `report-ve` and `abort-request`) redact tokens, raw JSON bodies, `:password` field values and the built-in Secrets value. `DEBUG` is not credential-safe: rbac and the backend log query values and password hashes there, and its volume shortens the time a container log keeps. Open it for a deliberate investigation and restore `INFO` after.

**Standing profiles are rollout state, not something a verb rewrites.** A `profile.env` written while the variable was inert still says `LOG_SEVERITY=DEBUG`, and with the variable reaching the sink that profile now logs at debug, every query's bound values included. Before the first `staging update` that restarts profiles on this code, review every `/data/data-ui/profiles/*/profile.env` and change each `LOG_SEVERITY=DEBUG` to `LOG_SEVERITY=INFO`; no verb scans or rewrites those files.
---

## `publish-data-ui`

Squashes private work into a clean commit and pushes to the public remote, then syncs the squashed history back to the private remote. This keeps the public history clean (one commit per publish) while the private remote retains full development history.

### Synopsis

    scripts/publish-data-ui "commit message"

### Prerequisites

- Must be on the `master` branch
- Working tree must be clean (all changes committed to private)
- The `public` and `private` git remotes must be configured

### What It Does

1. Verifies the current branch is `master`
2. Checks for uncommitted changes
3. Fetches both remotes and merges incoming `private/master` and `public/master` work into `master` (nothing is missed)
4. Backs up `master` to `private` with a plain push (local `master` is never reset and `private` is never force-pushed)
5. Compares `HEAD` against `public/master`; exits if there is nothing to publish
6. Counts the commits to be squashed, then builds the squash with `git commit-tree` (master itself is untouched)
7. Pushes the squashed history to `public`

### Examples

    scripts/publish-data-ui "Add snapshot command"
    scripts/publish-data-ui "Fix RBAC role assignment"

If no argument is given, the commit message defaults to `Update`.

---

## `crowd.mjs`

A few simulated people ("wanderers") browsing one Data UI app in real Chrome while you browse it too. It was written to exercise the interim request-serialization gate by hand (see [deployment.md](deployment.md) → The Kubernetes Manifests): real clicks on the real frontend produce the frontend's real traffic pattern, which is what the gate has to serve. It is not part of `scripts/data-ui tests` — it needs a live app, a desktop Chrome, and minutes rather than seconds.

### Synopsis

    npm ci --prefix scripts/crowd          # once
    scripts/crowd/crowd.mjs --user NAME [--creds FILE] [options]

### Prerequisites

- An app to browse: `--base URL` (default `http://localhost:8081`, the dev image). Any other host also needs `--allow-remote`, because `--updates` rewrites titles wherever the crowd is aimed.
- Google Chrome on the machine the crowd runs on. The script drives that installation through `playwright-core` (pinned in `scripts/crowd/package.json`) and downloads no browser of its own.
- An account, always named: `--user NAME` has no default. `guest` signs in without a password (when the model allows the guest). Every other account needs one — the `NAME:password` line of `--creds FILE`, or the `CROWD_PASSWORD` environment variable in place of the file — and with neither the script stops before any browser opens. The password is typed at the login form and never logged.
- For `--updates`, an account with update rights on the type being browsed.

### What It Does

1. Opens one Chrome and gives every wanderer its own browser context (its own profile and session).
2. Signs in once, through the app's own login form, and hands the stored session to the other wanderers — the way a returning visitor arrives with one. The whole crowd shares the one account, because the server keeps one refresh token per account and a second login retires the first. Browse under your own account, never the crowd's.
3. Lets each wanderer walk the real UI at human pace, with lognormal pauses between actions: type tabs, paging, column sorts, opening rows and the notes beneath them, a search term typed character by character and then cleared, chip filters, Home, Back / Forward, the odd reload. With `--updates` it also opens an item, clicks Edit, and replaces any leading `[NNNN]` in the title with a fresh one.
4. Records every request with its status and latency, probes `/health` every 5 seconds, and notes every anomaly.
5. Ends with a report, printed and saved: the traffic and outcome histogram, how many requests began while another was in flight, latency per endpoint, per-wanderer action counts, updates made, anomalies, and a verdict.

Every run writes `scripts/crowd/runs/<timestamp>-u<users>-s<seed>/` (ignored by git and by the Docker build): `report.txt`, `requests.jsonl` (one line per request: wanderer, method, path, type, start and end in ms, status, how many requests were already in flight when it began), `anomalies.jsonl`, `updates.jsonl` (the before and after of every title change), and up to eight screenshots taken on a hang, a failed update, or an action error.

### Options

`--help` prints the same list.

- `--user NAME` — the account every wanderer shares (required; `guest` needs no password)
- `--creds FILE` — a file with a `NAME:password` line for that account (required for every account but guest); the `CROWD_PASSWORD` environment variable stands in for the file
- `--base URL` — the app to browse (default: `http://localhost:8081`); `--allow-remote` is required before it may leave loopback
- `--users N` — wanderers (default: 1)
- `--minutes M` — run length; `0` means until Ctrl-C (default: 5)
- `--speed K` — divides every pause: 1 is human, 5 is hurried (default: 1)
- `--together` — everyone arrives at once (default: a staggered start)
- `--updates` — include title-prefix updates; `--update-pct P` is the chance an action is one (default: 15)
- `--headed` — show the Chrome windows (default: headless)
- `--seed N` — repeat a run (default: random, printed)
- `--out DIR` — where `runs/` go (default: beside the script)
- `--slow-ms MS` — the latency that counts as slow (default: 3000)
- `--timeout MS` — how long an action waits for its requests before it is a hang (default: 30000)
- `--hold-on-hang S` — on a hang, the wanderer sits still for S seconds before it reloads, so the server can be inspected while its requests are still open (default: 0)
- `--quiet` — no per-action lines

### Examples

    # one visible wanderer, reading only
    scripts/crowd/crowd.mjs --user guest --minutes 3 --headed
    # five headless wanderers while you browse the same app
    scripts/crowd/crowd.mjs --user guest --users 5 --minutes 10
    # title updates, alone first: one wanderer, every action an update
    scripts/crowd/crowd.mjs --user myaccount --creds /path/to/creds --updates --update-pct 100 --minutes 2 --headed
    # then among the crowd, at the default 15 percent
    scripts/crowd/crowd.mjs --user myaccount --creds /path/to/creds --users 5 --minutes 10 --updates

### Exit Status and Verdict

Exit status is 0 for a clean run, 1 when something went wrong, and 2 for a setup error, which leaves no run directory. The verdict is PROBLEMS when the run recorded a hang, an HTTP error, a network failure, a dialog, a failed update, an action error, or a fatal stop. Slow requests, browser console and page errors, and a lost session are reported but not counted.

Read a verdict with two things in mind. First, `/health` stays outside the serialization gate, so its probes passing says the image is alive, not that the app is serving; the verdict rests on the pages' own requests. Second, no run has yet met a real hang or HTTP error: those detectors have so far been exercised only by false alarms raised by the harness itself (since fixed).

### Notes

- While a crowd runs, keep database-touching REPL forms out of the image it browses: the gate covers dispatched requests, not the REPL or background threads.
- Keep a run under about 55 minutes. The shared session's access token lives an hour; past that, wanderers sign in again one after another, and each login retires the refresh token the others hold.
- A crowd leaves usage-log rows on the app, and with `--updates` prefixed titles. The titles have no undo: restore a snapshot, or put them back from `updates.jsonl`.
- Ctrl-C ends the run with its report; a second Ctrl-C abandons it.
