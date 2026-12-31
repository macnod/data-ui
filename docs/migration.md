# Migrations

How to change a model whose data you want to keep. The reload path does part of the work itself — it creates a missing table and adds a missing nullable column, rows intact — and reports everything else it finds out of step, which is hand SQL. "Migration" here is the discipline around both: snapshot first, reload, read the report, hand SQL for what it names.

## The common case: adding a nullable field

Four steps and no SQL, on a deployed app whose data you want to keep:

1. **Snapshot the app** — `scripts/data-ui snapshot save prd-<name>-<stamp> prd:<name>` from the deploy host, `stg:<profile>` on staging. The save is downtime-free.
2. **Add the field to the model** with no `:not-null t`, and bump `:version`.
3. **Deploy as usual** — `scripts/publish-data-ui`, then `scripts/data-ui deploy <name>`. For a staging or demo profile, push the model to `private` and run `scripts/data-ui staging update` instead — and `scripts/data-ui staging activate-modelbank` for Model Bank, whose unit an update does not restart.
4. **Read the log once the app is up** — `kubectl -n dataui-<name> logs deploy/dataui-<name>`, or the unit's journal for a profile. Each column the start added is one info line, `"state":"added column"`.

The new process adds the column when it starts, and every existing row stays, reading NULL or the field's `:default`. A `:default` rides along, and so does a `:target` reference field, as column plus foreign key. There is no `heal-model` to call and no SQL to run: the deploy is the restart.

A change that is only a nullable field leaves no `"state":"schema drift"` line. A warning names something else in that database that disagrees with the model — a `:not-null t` field, which is reported and not added, or a `:unique t` one, which gets its column but not its index — and its `:hint` holds the SQL. The warning repeats on every start until that SQL is done.

The reason each step is there, the staging and restore notes, and what a `:default` costs on a large table are in [Production: adding a nullable field](#production-adding-a-nullable-field). Everything harder starts at [What the reload adds, and what it reports](#what-the-reload-adds-and-what-it-reports).

## Engine facts

Every recipe on this page rests on four engine facts, verified in `lisp/model.lisp` and `lisp/database.lisp`:

- `set-model` compiles the file on disk, and when a model is already loaded it first runs `reset-tables`, dropping every user table of the loaded model. The drop is guarded by `(when *compiled-model* …)` — a fresh process (no model compiled yet) skips it. The reset also deletes the dropped tables' row resources first — one pre-drop statement over the row-resourced set derived from the compiled model (the same `:id` → `:resources` fields that generated the FKs), so a warm `set-model` no longer orphans them. Resources orphaned before this fix are not cleaned here: the sweep items own those.
- `heal-model` re-runs `set-model`'s idempotent tail against the already-compiled model: create missing tables, re-create missing indexes, add missing nullable columns and report the rest of the drift, restore the row-resource delete trigger on the tables that lack it, ensure roles, add resources. It never drops or rewrites a table, a row, a row's roles or a membership, with one removal besides: on a type's resource, a role the model no longer declares in `:type-roles` is detached (`add-type-roles`; never `admin`, never a row's roles). And it cannot load a different model file — it has no argument. Same model only.
- `create-tables` probes `information_schema` per table. A missing table is created whole, with its triggers and indexes. A table that already stands is reconciled with the compiled model in two add-only steps: each column the model declares and the table lacks is added (`alter table … add column` — nullable, with its default and, for a `:target` field, its foreign key) and every row stays; then each index the model declares and the table lacks — the identity index and the sort indexes — is created (`create [unique] index if not exists`, `ensure-indexes`), once the column adds are done. Last, the row-resource delete trigger: its function is created or replaced once per pass, and the `dui_delete_row_resource` trigger is created on every table whose rows own a resources row and that lacks it ([Row-resource delete triggers](#row-resource-delete-triggers)) — the one other change an existing table takes. Nothing else about an existing table is changed: a changed column type or nullability, a leftover column, a missing unique or foreign-key constraint, and an identity index that stands shaped differently from the model's are reported, never applied (the list is in [What the reload adds, and what it reports](#what-the-reload-adds-and-what-it-reports)). An index that exists under its name is never rewritten: `create index if not exists` skips it even when its column list changed. An index statement that fails — its column is absent, or a unique index meets duplicate rows — is logged at debug level (`ensure-indexes`, state `index skipped`) and the pass goes on. The seven rbac-owned base tables — `users`, `roles`, `permissions`, `resources` and their three join tables — are neither added to nor reported: rbac initializes them, and they intentionally differ from the base model; only their missing indexes are created. `settings` and the other built-ins are Data UI's own and are reconciled like any other table.
- A snapshot restore replaces the entire `public` schema (`DROP SCHEMA public CASCADE; CREATE SCHEMA public`), then `pg_restore`s the dump, re-stamps the destination's admin password, and runs the automatic post-restore orphan sweep (deleting restore-carried orphan `resources` rows; a NOT-SAFE verdict exits nonzero with the database still the dump — see `docs/snapshots.md` → the orphan-sweep section). Snapshots carry data and files, never code. Each restore saves the destination's pre-restore state to the `<name>-prerestore` slot and can be undone by restoring that.

Consequences:

- A **new nullable field on an existing type** needs no SQL: the reload adds the column, and existing rows read its default, or NULL when it has none.
- A **missing index** needs no SQL either: the sort index of a field that just got `:sortable t`, or an identity index somebody dropped, is created by the next pass. An index that already exists under that name is left exactly as it is, even when the model changed its columns.
- A **changed column type**, a **NOT NULL field the table lacks**, a **renamed or dropped field**, a **changed unique or foreign-key shape**, or a **changed identity index** — one that stands with other columns than the model's; an absent one is created — is never applied to an existing table — that is hand SQL, and the reload's report names each one (the worked example below shows the shape). The one exception is a column the engine owns: the built-in `usage_when`, which the pass converts itself when it finds it still `text` ([The one applied type change](#the-one-applied-type-change-usage_when)).
- A **new type** or **new field on a new join table** needs no SQL at all: the reload path creates what is missing.
- A **tightened `:type-roles`** needs no SQL: the next start detaches the role the type no longer declares from the type resource (`add-type-roles`; one warning per role in the log, and the entry under `:removed` in the report), rows and memberships are untouched, and redeploying the earlier model brings the grant back.
- Dropping a field from the model does not drop the column. The column stays (NOT NULL constraints included) until dropped by hand — reported as `:extra-column` — and inserts that omit it only work while the column is nullable or has a default.
- Loading a changed model file over live data requires a fresh process — that is the nil guard doing the work, and `heal-model` cannot replace the restart because it cannot re-read the file.

## What the reload adds, and what it reports

`create-tables` runs on every reload — `set-model` on a fresh process and `heal-model` on a live image — and returns a report, `(:added <entries> :drift <entries>)`, in DDL order: `(:added nil :drift nil)` on a clean pass. `set-model` returns it as its **second** value (its type/table summary stays the first); `heal-model` returns it. Each add is logged once at info and each drift entry once as a **warning**, both under `in=create-tables`, so the app's log shows what a deploy left for hand SQL without anyone diffing the model against the table. In the log's jsonl an add reads `"in":"create-tables","state":"added column",…` at severity `info`, and a drift entry `"in":"create-tables","state":"schema drift","kind":"…",…,"hint":"…"` at severity `warn` — so a grep for `"state":"schema drift"` lists everything a start left undone.

A third key, `:removed`, rides the report when — and only when — the pass detached a role from a type resource. `add-type-roles`, which runs after `create-tables` in the same tail, reconciles each type resource to the model's `:type-roles`: a declared role the resource lacks is attached, and a role the type neither declares nor is `admin` is detached. Each detachment is one entry, `(:kind :type-role :type-key … :resource-name … :role …)`, and needs no hand SQL — the removal is the work. Each is logged once as a **warning** under `in=add-type-roles`, state `removed type role`, naming the type and the role: in the log's jsonl `"in":"add-type-roles","state":"removed type role",…` at severity `warn`. No such line means nothing was detached, which is what a database that matches its model says.

**Added, no SQL needed.** On a table that already stands (any Data UI-managed table: user types, joiners, `:settings` and the other built-ins), every model field whose column the table lacks, provided the field is nullable, is not the primary key, and has one of the six column types (`text`, `integer`, `real`, `boolean`, `uuid`, `timestamp`). The column arrives nullable: existing rows read the declared default, or NULL when there is none. A nullable `:target` field arrives as column and foreign key in one statement, with its declared `ON DELETE` action, and its target type may be declared anywhere — `type-ddl-order` creates a new target table before the table that references it. A missing table (a new type, a new joiner) is still created whole with its triggers and indexes. So is a missing index, on any table that stands — the rbac-owned base tables included: `ensure-indexes` runs the model's identity index and sort indexes after the column adds, so the sort index of a field added in the same pass is built with it. The first pass that finds an index missing builds it, and a build holds a `SHARE` lock on its table — writes to that table wait, reads do not — for as long as it takes: a longer start-up, which runs before the web server listens, or a pause in that table's writes when `heal-model` runs on a live image. The row-resource delete trigger is added in the same pass and the same way — on every table whose rows own a resources row, with its function — a short catalog write per table that rewrites no row ([Row-resource delete triggers](#row-resource-delete-triggers)).

**Reported, left for hand SQL.** Each entry carries `:type-key`, `:table`, and `:field` / `:column` where they apply, expected and actual values, and a `:hint`.

| `:kind` | What stands | Hand SQL |
|---|---|---|
| `:missing-not-null-column` | A `:not-null t` field with no column — not added even with a default | `alter table … add column … not null` after a default or a backfill |
| `:missing-primary-key-column` | A primary-key field with no column | rebuild the table by hand |
| `:unknown-column-type` | A missing field whose type is not one of the six | add the column by hand |
| `:column-type-mismatch` | A column whose `data_type` is not the model's (`:expected`, `:actual`) | `alter table … alter column … type …` |
| `:column-nullability-mismatch` | A column whose NOT NULL differs from the model's (`:expected`, `:actual`: `"NO"` or `"YES"`) | `alter column … set not null` / `drop not null` |
| `:extra-column` | A column the model no longer declares — a dropped field, the old side of a rename, a hand-added column; `:not-null-no-default t` when it rejects inserts that omit it | `alter table … drop column …` |
| `:unique-index-missing` | A `:unique t` column with no single-column unique index — a column just added is one until its index exists | `create unique index …` |
| `:foreign-key-mismatch` | A `:target` field's constraint is `:missing`, declared `:multiple` times, `:composite`, aims at the wrong `:target`, or has the wrong `:delete-action`; `:unexpected` when a constraint names a column the model does not give a `:target` | drop and re-add the constraint |
| `:identity-index-mismatch` | `ix_<table>_identity` is `:unexpected`, `:not-unique`, `:invalid`, `:partial`, `:expression`-keyed, or lists other `:columns` than the model's identity; or `:missing` because the pass could not create it — its column is absent, or duplicate rows refused the unique index | drop and re-create the index; `:missing` needs no SQL once what refused the build is gone — the next pass creates it |

Reports repeat on every pass until hand SQL resolves them. Two things are deliberately not compared: default expressions on existing columns (Postgres rewrites what it stores — `'false'` to `false`, casts on text — so a textual compare would warn forever), and every index other than the identity index and unique coverage. A sort index is not compared because it needs no report: a missing one is created by the pass, and one that exists under its name is never rewritten.

There are no transactions around the pass: an add that fails stops the reload there, and the adds before it stand. That is safe to re-run — a completed add is present on the next pass and an uncompleted one is still absent — but sequence the hand SQL the same way. An index statement is the exception: `ensure-indexes` logs the error at debug level (state `index skipped`, with the DDL) and goes on, so a failed index never stops the start-up — an identity index left absent that way is still reported `:missing`; a sort index is not reported at all.

## The one applied type change: `usage_when`

Every column-type change is hand SQL, with one exception, and the engine owns it. Before backlog item "Time zone" the built-in `:usage` type's `:when` field was `text`, holding the UTC wall clock `record-usage` wrote; since, it is a `:timestamp` ([docs/model-reference.md](model-reference.md#timestamps-and-the-callers-time-zone)). When `create-tables` finds the compiled field a timestamp and the catalog still saying `text`, `ensure-usage-when-timestamp` (`lisp/model.lisp`) converts the column in place before the drift check runs:

    ALTER TABLE usage ALTER COLUMN usage_when TYPE timestamp
      USING usage_when::timestamp

which keeps every row's wall-clock value: the old text was already a zone-less UTC spelling, so nothing is re-read in another zone and no row moves. The conversion is one info line under `in=create-tables` (`"state":"converted column"`, the statement beside it as `:sql`), a second call is a no-op, and it runs on the same passes as the column adds — a fresh process's `set-model` at every start and deploy, and `heal-model` on a live image — so it has no recipe of its own. It exists so that an old snapshot or golden needs no hand SQL once it is restored.

**A value the cast cannot read does not stop the start-up.** The `ALTER` fails as a whole when one row holds text that is not a timestamp — a row written by hand, or from before `record-usage` wrote the column. The error is logged at error level under `in=create-tables` with the statement, the function returns nil, the column stays `text`, and the pass goes on: the ordinary drift check then reports the `:column-type-mismatch` (`:expected "timestamp without time zone"`, `:actual "text"`) with the same statement as its `:hint`, exactly as it would for an author column, and that warning repeats on every start. To finish, investigate each nonconforming value rather than silently rebasing it, then run the logged statement at a quiet moment — it takes a brief exclusive lock and rewrites the table — and read the Usage list back.

**Restore behavior.** A snapshot or golden taken before the item restores `usage_when` as `text`, and the next start — or `heal-model`, after a restore onto a live image — converts it again automatically; the same restore predates `settings.setting_time_zone`, which the same pass adds as a nullable column, every row reading its default `UTC`. One taken before backlog item "Timestamp display format" brings back no `settings.setting_timestamp_format` either, and the same pass adds it (nullable, default `YYYY-MM-DD h:mm AM/PM`). A golden taken after the deploy but before an account's zone was set by hand restores that account to `UTC` every night ([docs/deployment.md](deployment.md#time-zones-rollout-and-goldens)).

**Rolling back.** Restore the pre-deploy snapshot while running the old image, in that order. Never run an image from before the item against a database whose `usage_when` is a timestamp: the old model declares the column `text`, so its start reports the mismatch and its Usage log assumes text. If an emergency reverse is unavoidable, it is this statement — documented and reviewed, never treated as free:

    ALTER TABLE usage ALTER COLUMN usage_when TYPE text
      USING to_char(usage_when, 'YYYY-MM-DD"T"HH24:MI:SS')

## Row-resource delete triggers

A row of an ordinary table owns a `resources` row: its `id` is `references resources(id) on delete cascade`, and `resource_roles` cascades from the resource. A `DELETE` that took such a row by a foreign-key cascade — an item whose notes and plans reference it — used to take the row and leave that resource standing with its role links, one orphan per cascaded row: `be-delete` with `:delete :auto` removes only the deleted record's own resource, and nothing walked the cascade. Since backlog item "Fix cascade deletes leaving orphan resources" the database does it itself, in the same statement.

`create-tables` creates or replaces one function, once per pass, before its table loop — a trigger can be created only on a function that exists:

```sql
create or replace function public.dui_delete_row_resource()
returns trigger language plpgsql as $$
begin
    delete from public.resources where id = old.id;
    return old;
end;
$$;
```

Then, after each type's new-table or standing-table branch, it creates one `AFTER DELETE` row trigger named `dui_delete_row_resource` on that type's table when the type's `:id` targets `:resources` — every ordinary `rt_` table and the built-ins `secrets`, `saved_views`, `tokens`, `usage` and `styling` — and `pg_trigger` lacks the trigger on that relation. No trigger goes on `users`, `settings`, the RBAC tables or a joiner: none owns a resource. PostgreSQL decides which rows a statement removes, at any cascade depth and along any number of paths, so the trigger runs once per deleted row, whichever way the row went — `be-delete`'s `:auto` arm, a custom `:delete` function (`:users`: a user's secrets and saved views go with the user), a usage purge, `delete-by-id`, direct SQL. A resource deleted first finds its row already gone and a row deleted first finds its resource already gone; neither order errors.

Four things it does not do:

- **`SET NULL` is not a cascade.** A row kept by `on delete set null` — a reminder that outlives its item, the `:usage` actor reference — is not deleted, so no trigger fires for it, and it keeps its resource and its role links.
- **`DROP` and `TRUNCATE` fire no row triggers.** `reset-tables` deletes the dropped tables' row resources before its drops for that reason; neither is this trigger's work.
- **It sweeps nothing.** An orphan that predates the trigger stands until `orphan-sweep` removes it. The trigger stops new orphans; it does not remove old ones.
- **It repairs absence only.** The pass checks that a trigger named `dui_delete_row_resource` stands on the relation. One disabled or reshaped by hand is left exactly as it is, and the check below reads that owner uncovered.

The installation reaches existing tables because it is idempotent DDL the pass runs every time. A database that predates the trigger — every deployed app at the upgrade, and a dump taken before it once restored — gains the function and every trigger at its next pass: a fresh process's `set-model` at every start (the restart a deploy is), or `heal-model` on a live image. Never `set-model` on a live image for this — its `reset-tables` drops the loaded model's tables. Neither the function nor a trigger is an entry in the report, and a warm pass returns `(:added nil :drift nil)`: the report does not say whether the triggers stand — the per-database check below does.

**The per-database check.** One statement — the same text the test suite runs, in `tests/cascade-delete-tests.lisp` — reads every owner table and whether its trigger stands: by name, on that relation, not internal, enabled, a row `AFTER DELETE` trigger, on the one function. Run it through `scripts/data-ui psql` on each app after the restart that deploys the item; every owner must read `t`:

```sql
select c.conrelid::regclass as owner,
       exists (select 1 from pg_trigger t
               where t.tgrelid = c.conrelid
                 and t.tgname = 'dui_delete_row_resource'
                 and not t.tgisinternal and t.tgenabled = 'O'
                 and t.tgtype = 9
                 and t.tgfoid = to_regprocedure(
                       'public.dui_delete_row_resource()')) as covered
from pg_constraint c
join pg_attribute a  on a.attrelid  = c.conrelid  and a.attnum  = c.conkey[1]
join pg_attribute fa on fa.attrelid = c.confrelid and fa.attnum = c.confkey[1]
where c.contype = 'f' and c.connamespace = 'public'::regnamespace
  and c.confrelid = 'public.resources'::regclass
  and array_length(c.conkey, 1) = 1
  and a.attname = 'id' and fa.attname = 'id' and c.confdeltype = 'c'
order by 1;
```

The function is read with `to_regprocedure`, never a `::regprocedure` cast. On a database without the function the cast raises an error instead of answering, and a missing function is one of the states this check exists to find — an app not yet restarted, an older dump restored onto a live image. `to_regprocedure` answers NULL there, and every owner reads `f`. `f` on a database that has the function names a table without its trigger: one left standing by a type the model no longer declares, which no pass visits because `create-tables` walks the compiled model's types, until hand SQL drops it or gives it the trigger — or a trigger disabled by hand.

"Exactly one per owner, and none elsewhere" is a second statement; its rows must be the first statement's owners and no others:

```sql
select t.tgrelid::regclass as owner, count(*) as triggers
from pg_trigger t
where t.tgname = 'dui_delete_row_resource' and not t.tgisinternal
group by t.tgrelid
order by 1;
```

## Which reload call, when

Situation → call:

- **Fresh process, changed model file** (the migration path): `(set-model "backlog")`. No model is compiled, so the drop is skipped; `create-tables` creates the missing tables, adds the missing nullable columns and creates the missing indexes, and its report is `set-model`'s second value; hand SQL finishes what the report names.
- **Live image, same model, drift to heal** (after a restore onto a running image, or engine code gained a new system table): `(heal-model)`. Catches the schema up to the compiled model without dropping anything — missing tables created, missing nullable columns re-added, missing indexes re-created, the row-resource delete triggers restored — and returns the same report.
- **Live image, changed model file**: restart the process, then `set-model` (the fresh-process case). There is no one-call path today: `heal-model` takes no file argument. A second `set-model` in the live image drops the loaded model's tables, restored rows included.
- **Just re-reading the same file after an edit that keeps all tables and columns**: a restart is still the safe answer. `heal-model` alone does not re-read the file; a bare `set-model` on a live image drops the tables.

Never `reset-database` or `reset-to-model` over data you want to keep — both drop everything.

## The dev recipe

The dev database is throwaway: `repl` and `db` remove the container and its volume on exit, so nothing durable ever lives only in the dev database. A migration therefore starts and ends with snapshots.

1. **Snapshot first, before editing the model.** With the dev app running (`scripts/data-ui repl`, model loaded):

   ```sh
   scripts/data-ui snapshot save dev-backlog dev:backlog
   ```

2. **Edit the model file** (`models/<name>.lisp`, unstaged is fine — the reload reads the file on disk). Bump `:version`: the snapshot's `.meta` records the model version at save time, and restore warns when snapshot and on-disk model disagree — an unbumped version makes that warning impossible.

3. **Start a fresh REPL** (the existing one has a model compiled; a `set-model` there would drop your tables). Terminal 1:

   ```sh
   scripts/data-ui repl
   ```

   Do not call `set-model` yet. Leave `MODEL_NAME` unset so nothing auto-loads.

4. **Restore the snapshot.** Terminal 2, while the REPL's Postgres (5444) is up:

   ```sh
   scripts/data-ui snapshot restore dev-backlog dev:backlog
   ```

   A `dev:` restore over a REPL with no model loaded prints `note: /api/info unreachable; proceeding (identity is .meta vs the address, both static)` — expected, not a failure (a model-less `/api/info` confirms nothing; the restore falls back to the static `.meta`-vs-address identity check). The pre-restore (empty) state rotates into `dev-backlog-prerestore`.

5. **Load the edited model** — in the REPL now:

   ```lisp
   (set-model "backlog")
   ```

   `*compiled-model*` is nil, so `reset-tables` is skipped and your restored rows survive. `create-tables` creates the tables the new model adds (a new joiner, say), adds each missing nullable column and each missing index to the tables that already stand, and returns its report as `set-model`'s second value. The same events are logged — one info line per column added, one warning per drift entry, in `tests/repl.log` unless `LOG_FILE` says otherwise — but the report is the list to work from:

   ```lisp
   (multiple-value-bind (summary report) (set-model "backlog")
     report)
   ;; => (:ADDED (...) :DRIFT (...)) — (:ADDED NIL :DRIFT NIL) once the schema matches
   ```

6. **Hand SQL for what the report names** — via `scripts/data-ui psql` (the REPL's own container; no separate `db` session needed). A new nullable field is not on this list: step 5 added it. What stays manual is every `:drift` entry — a NOT NULL or primary-key column, a column type, a mis-shaped identity index, a `:unique t` column without its unique index, a foreign key on an existing column, a dropped column — and each entry's `:hint` holds the statement's shape ([What the reload adds, and what it reports](#what-the-reload-adds-and-what-it-reports)). Then `(heal-model)`: it returns the same report and drops nothing, and a clean `(:added nil :drift nil)` says nothing the report looks at is left. The worked example below is exactly this step.

7. **Verify, then save the result under a new name** so the pre-migration snapshot stays untouched (in the backlog run below: `dev-backlog-1` beside `dev-backlog`):

   ```sh
   scripts/data-ui snapshot save dev-backlog-m2m dev:backlog
   ```

   The moment the REPL exits, the volume is gone; if you skip this step the migrated state dies with the session.

## Production: adding a nullable field

A deploy is the fresh-process recipe with nothing left to do by hand. The new image is a new process — `main` calls `set-model`, `*compiled-model*` is nil, so the drop is skipped — and it starts against the instance's own database, which a redeploy keeps (`docs/deployment.md` → Update or take down a deployed app). What that process does to the old tables is what the dev recipe's step 5 does. A staging or demo profile is the same: its unit's restart is a fresh process reading the staging checkout's model.

1. **Snapshot first.** `scripts/data-ui snapshot save prd-<name>-<stamp> prd:<name>` from the deploy host — the save is downtime-free, and the grammar is `docs/snapshots.md`. There is no transaction around the pass: an add PostgreSQL refuses stops the start-up there (the app does not come up), and the adds before it stand. The snapshot is the way back.
2. **Edit the model.** Add the field nullable — no `:not-null t`, not the primary key, one of the six column types. A `:default` may ride along (existing rows read it), and so may a `:target` with its `on delete` action. Bump `:version`: the deploy names its tag and release directory from it.
3. **Commit, publish, deploy.** The usual update — `scripts/publish-data-ui`, then `scripts/data-ui deploy <name>`.
4. **Read the log once the app is up** — `kubectl -n dataui-<name> logs deploy/dataui-<name>` for a deploy, the unit's journal for a profile. Every column the pass added is one info line and every drift entry one warning, all under `in=create-tables`. A change that is only a nullable field leaves no `schema drift` line and needs no SQL. A `schema drift` warning is not about the field just added — it is something else in that database disagreeing with the model (a table older than this code, a column changed by hand, a dump restored from an earlier model): its `:hint` names the SQL, and the warning repeats on every start until the hand SQL is done.
5. **Run that SQL where the data lives** — `scripts/data-ui psql prd:<name>`, from the deploy host; for an app on another site, `scripts/data-ui psql prod-2:prd:<name>` typed on evo-x2 ([cli.md](cli.md#psql)). It asks on the terminal — type the target as spelled — and opens a read/write `psql` session in the instance's postgres pod: interactive, `-c '<statement>'`, or the statements fed on standard input (`scripts/data-ui psql prd:<name> < fix.sql`; `-f` would name a file inside the pod, where a host path does not exist). A script or an agent passes `FORCE=1` to skip the question and `-v ON_ERROR_STOP=1` so a statement that fails ends the feed with a non-zero status. The snapshot of step 1 is the way back, so take it first here too.

A `prd:` restore ends in a fresh process as well, so no `heal-model` follows it. A restore onto a *live* image is the next section.

`alter table … add column` takes a brief exclusive lock on the table. A default PostgreSQL does not count as volatile — a constant, `now()` — is filled in without touching the rows; a volatile one (`uuid_generate_v4()`) rewrites every row (checked on this project's PostgreSQL 16), which on a large table is a maintenance-window change rather than a routine deploy.

## Restoring onto a live image

`snapshots.md` says "Postgres up, REPL down — never drop `public` under a live REPL connection pool". In practice (verified by repeated use on the dev image), restoring into a running Slime-connected REPL works: the restore drops and rebuilds `public` under the app's connection pool, and the image carries on. The documented caution dates from before that was exercised. Two real effects to plan around:

- **Everything the dump predates vanishes** — tables and RBAC rows introduced by newer engine code (the `usage` table after the action-log work, for example). A dump taken before backlog item "Time zone" also brings `usage_when` back as `text`, which the same call converts again. A dump taken before backlog item "Timestamp display format" brings back no `settings.setting_timestamp_format`, and the same call adds it. A dump taken before backlog item "Fix cascade deletes leaving orphan resources" brings back no `dui_delete_row_resource` function and no trigger of that name — the restore replaced the schema — so until the same call runs, a cascade delete leaves orphan resources again ([Row-resource delete triggers](#row-resource-delete-triggers)). That is what `(heal-model)` is for; run it after any restore onto a live image. Never `set-model` there — its `reset-tables` drops the loaded model's user tables, the just-restored rows included. (A fresh process needs neither: the nil guard skips the drop at startup.) `heal-model` returns the same report as a fresh `set-model`: the tables and columns it had to re-create are under `:added`, and anything else it found out of step — a column the dump predates that is NOT NULL, say — is under `:drift`, for hand SQL.
- **The live image is now serving the old compiled model against the restored schema.** Restoring does not recompile anything. Same-model drift → `heal-model`; changed model file → restart into the dev recipe above.

Also note the shape `snapshots.md` recommends for dev restores — "quit the REPL, keep Postgres up via `scripts/data-ui db`, restore" — cannot hand the data to a REPL afterwards: `repl` refuses to start while `db`'s Postgres holds 5444, and `db` removes the volume on exit. Either restore onto the live REPL (as above) or use the fresh-REPL order of the dev recipe (start `repl` first, then restore into it).

The pre-restore slot rotates on every restore, so a bad one is undoable (`snapshot restore dev-backlog-prerestore dev:backlog`) — but note the undo itself is another restore, and it overwrites the current `dev-backlog-prerestore` slot with what it saves (the bad state). Keep genuinely wanted states in explicitly named snapshots.

Staging (`stg:`) and production (`prd:`) restores are covered in `snapshots.md` — including the production rule that restores always scale the app to 0 (downtime by design) and back.

## Worked example: backlog, plans 1:N → M2M

The first real migration: `models/backlog.lisp` changed the `:plans` field on `:items` from a 1:N foreign key (`rt_plans.plan_item`) to an M2M list field through a new joiner table, `:item-plans`. `:identity t` had to come off `:plans :item` (the identity had been the composite `(title, item)`), so a freshly compiled `rt_plans` now has a single-column identity index on `plan_title` alone.

What the reload path did automatically, per the engine facts above:

- `rt_item_plans` (columns `item_id`, `plan_id`, both `references … on delete cascade`) — created by `create-tables`, because the table did not exist in the restored dump.
- Roles, type resources, settings — healed by the same tail; the type resources are also reconciled to the model's `:type-roles`, by it (a role the model no longer declares is detached, `admin` never).

What it could not do, and the hand SQL for each. (The migration ran before the reload added columns and reported drift. Run today, the report names two of the three before any of them is done: the identity index as an `:identity-index-mismatch` whose `:reason` is `:columns`, and — from the reload that removes `:item` from `:plans` — the old column as an `:extra-column` with `:not-null-no-default t` and the constraint on it as an `:unexpected` `:foreign-key-mismatch`, each with a `:hint`. The backfill is data, which no schema report sees.)

- **The identity index.** The restored `rt_plans` still carried the old two-column index `ix_rt_plans_identity (plan_title, plan_item)`; the compile emits `create unique index if not exists ix_rt_plans_identity on rt_plans (plan_title)`, which no-ops because the name exists. The 46 plan titles are distinct, so the replacement is safe on this data (check yours first — a duplicate title is a data problem the old index was hiding):

  ```sql
  drop index ix_rt_plans_identity;
  create unique index ix_rt_plans_identity on rt_plans (plan_title);
  ```

- **The join-table backfill.** The item→plan links still lived only in `rt_plans.plan_item`. Copy them into the joiner (idempotent by the `not exists` guard):

  ```sql
  insert into rt_item_plans (item_id, plan_id)
  select p.plan_item, p.id
  from rt_plans p
  where not exists (
    select 1 from rt_item_plans ip
    where ip.item_id = p.plan_item and ip.plan_id = p.id);
  ```

- **The old FK column.** `rt_plans.plan_item` stays — column and its NOT NULL — until dropped by hand. Dropping it is deliberately sequenced after the backfill (it is the backfill's source), and it is also what makes the M2M display real: while `:plans :item` remains in the model, the `:items` view reaches `rt_plans` through that FK, not through the joiner, so the Plans field shows the FK links and edits write join rows the display never reads. Removing `:item` from `:plans` in the model (a second reload, second migration) flips the view onto `rt_item_plans`. Then:

  ```sql
  alter table rt_plans drop column plan_item;
  ```

  (Not-null first means new plan inserts through the old model would still require it — another reason the model-side removal and the column drop belong to the same step.)

Check column names before running backfill SQL against your own tables: `\d rt_item_plans`. Joiner column names follow `<type>_id` from the two `:reference` fields.

Finally, snapshot the result under a new name (in the actual run: `snapshot save dev-backlog-1 dev:backlog`, leaving the pre-migration `dev-backlog` untouched — both slots exist in the pool as of 2026-11-16).

## Out of scope

- Beyond `alter table … add column` for a nullable column, `create index if not exists` for a missing identity or sort index, and the one built-in `usage_when` conversion ([above](#the-one-applied-type-change-usage_when)), no ALTER synthesis: no column-type, nullability or default change, no `:unique t` constraint, no index or constraint replaced or dropped on an existing table, no column dropped or renamed. The reload reports each and leaves the SQL to you (for now).
- No transactions around any of this: a failed hook or SQL statement does not roll back prior side effects (`docs/hook-registry.md` → MVP caveat). Sequence destructive steps so a failure leaves the database re-runnable (the backfill above is idempotent for exactly this reason).
- YAML/JSON model input, model versioning machinery, and automatic model-change detection — all post-MVP backlog items.
