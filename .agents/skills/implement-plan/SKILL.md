---
description: "Implement one backlog item from the production Data UI Backlog app (backlog.demo.data-ui.com) end to end, as the invoking agent's own machine account. Starts only from 30 Ready (flips the item to 40 Implementing with a '→ 40 Implementing' journal Event) or 40 Implementing (resumes an interrupted run — no duplicate event); every other state stops and asks. Plan source: the item's canonical 'Plan: <item title>' row (kind Simple or Synthesized); 2+ Independents without one → stop and suggest synthesize-plan; a lone Independent → stop and ask; no plans → the item's own description, flagged. Guards the checkout clean and the image up before any write: in an item's clone (a backlog item's checkout under /data/driver, where scripts/data-ui item which exits 0) that clone and the item's own app, in the development checkout ~/common-lisp/data-ui its repo and its image as before. Invoking the skill is Donnie's explicit permission to edit Lisp files for the item; changes are left unstaged, the final gate is scripts/data-ui tests, and on completion the item is flipped to 50 Code Complete with an event plus an implementation-summary journal Note; when the item's description carries a `Parent: <title>` marker (a child item), the parent's journal also gets a `Land: <child title>` tally note. 60 Done stays Donnie's — he reviews, commits, and flips. Use when Donnie asks to implement, work, or start a backlog item ('implement X', 'start implementing X', '/implement-plan <item title>'). Project-scoped to data-ui; works from any harness (Emacs gptel, OpenCode) on evo-x2."
name: implement-plan
---

# Skill: implement-plan

Implement one backlog item from the production Data UI Backlog app, with the bookkeeping attributed to the invoking agent: flip the item to `40 Implementing` (event-stamped), implement its canonical plan in the data-ui repo, leave every change unstaged, then flip to `50 Code Complete` (event-stamped) and file an implementation-summary journal Note. `60 Done` stays Donnie's — he reviews, commits, and flips. The app is the backlog; the org backlog files were deleted at the November 2026 cutover (git history keeps them).

## When to Use

- Donnie asks to implement / work / start a specific backlog item — "implement X", "start implementing X", "work the plan for X", "/implement-plan <item title>".
- Requires the item at `30 Ready` (normal start) or `40 Implementing` (resume an interrupted run). `20 Planning` means the plan isn't approved yet — approval to `30 Ready` is Donnie's, not this skill's.
- **Not** for: planning (create-simple-plan, create-independent-plan, synthesize-plan), state changes on their own (change-item-state — this skill flips states only as part of implementing), notes on their own (create-note), or any project other than data-ui — "implement todo N" in job-search or another repo means that project's own todo.org workflow. If the session's AGENT.md in context is not data-ui's, stop.

## Instructions

### 1. Access

All API calls go through the `backlog` wrapper — it resolves your identity, logs in your machine account, and attaches the Bearer token itself, failing loudly with its own message on unresolved identity or failed login; treat either as stop-and-ask-Donnie (never act under another agent's identity). Identity flags: `--name <agent stem>` (Emacs/gptel agents) or `--provider P --model M` (OpenCode). Verb reference and app gotchas live in the `backlog-api` skill; output is the raw JSON envelope — pipe through `jq`.

### 2. Find the item and read its context

Items are addressed by exact title (the unique identity column; the title `in` filter is `:eq`-bug-safe). No match → tell Donnie and ask; never guess or fuzzy-match.

```bash
B=~/r/elisp/ai/agents/backlog
F=$(jq -nc --arg t "$ITEM_TITLE" '[["items","title","in",[$t]]]')
$B --name rose list type=items filters="$F" limit=1 \
  | jq '.result.records[0] | {id, title, status, contributors, plans}'
```

Take `id` (the update targets it), `status`, `contributors`, and `plans` (the linked plan titles — step 4 cross-checks them). Then read the full record and the journal (the item's `description` is not in list results):

```bash
$B --name rose item type=items id=$ITEM_ID \
  | jq '.result.record | {title, description, "public-url"}'

# the item's journal — the same title row applied to notes
# (target-keyed :in, the :eq-bug-safe shape)
$B --name rose list type=notes filters="$F" sort=date:desc \
  | jq -c '.result.records[] | {title, kind, author, date, summary}'
```

### 3. Guard the item's state

By the `status` just read:

- `30 Ready` → **normal start**: step 6 flips to `40 Implementing` and stamps the event.
- `40 Implementing` → **resume**: no flip, no event (the journal keeps the first entry into the state); step 6 ensures contributors only. Note the date of the existing `→ 40 Implementing` event from the journal — the report shows it as the original start.
- `10 Open` → **stop and ask** — unplanned item; route to the planning skills first.
- `20 Planning` → **stop and ask** — the plan isn't approved yet; approval to `30 Ready` is Donnie's.
- `50 Code Complete` → **stop and ask** — already implemented; reviewing, committing, or reopening is his call.
- `60 Done` → **stop and ask**.

### 4. Resolve the plan source

One query returns every plan referencing the item (target-keyed `in`):

```bash
$B --name rose list type=plans filters="$F" \
  | jq -c '.result.records[] | {id, title, kind, author}'
```

Resolve in this order:

- **Exactly one canonical plan** — kind `Simple` or `Synthesized`. That is the plan; read it fully (below). Its title should read `Plan: <item title>`; if it doesn't (the item was renamed after filing), use it anyway and note the drift in the report — the kind marks it canonical, not the title. If the plan document declares itself superseded or withdrawn → stop and ask Donnie.
- **Two or more canonical plans** → stop and ask — ambiguous, and cannot happen through the family skills; report both rows.
- **Independents only, two or more** → stop and ask, suggesting synthesize-plan — the canonical plan is one synthesis away.
- **Exactly one Independent** → stop and ask — an Independent is a pipeline input, not a canonical plan. Donnie's call: a second independent plus synthesis, or a Simple plan (create-simple-plan).
- **No plans at all** → the item's own `description` (step 2) is the plan — the old skill's fallback — **flagged in the final report**.
- Cross-check against the item's `plans` list from step 2: the two views should agree. A plan referencing the item but missing from its list — or a non-empty list with an empty query result — is a data inconsistency; report it, don't heal it.

Read the canonical plan in full — the `description` is the plan document:

```bash
$B --name rose item type=plans id=$PLAN_ID \
  | jq '.result.record | {title, kind, author, summary, description}'
```

### 5. Guard the workspace and the live image

Both checks precede every write — a failed guard leaves the app untouched. Which checkout the session works in decides the rules, so first run `scripts/data-ui item which` in the working directory: **exit 0** — an item's clone, and the clone rules apply; **exit 1** — not one, and the development rules apply, in the development checkout alone. (The clone's ways in full: data-ui's `AGENT.md` → *Working in an item's clone*.)

- **An item's clone** — a backlog item's checkout under `/data/driver/{agent-config}/{item-slug}/repo`, with an app of its own:
  - **Whose session this is.** The clone belongs to the loop user — the system user the planning driver runs as — and its app, its databases and its suite are that user's alone. A run the driver launches is that user, and every command below runs as written. Any other session in the clone — Donnie's by hand, or an agent started from his account — is refused by `item start`, `item stop`, `item restart` and `item model`, and in the clone by `tests`, `debug` and `stop`, root included; each refusal names the command to run instead, the same words behind `sudo loop`. So by hand: `sudo loop scripts/data-ui item start`, `sudo loop scripts/data-ui item restart`, `sudo loop scripts/data-ui tests`. By hand, `driver env ensure "<title>"` makes nothing and starts nothing: it prints the `eval` lines and the one command that starts the app as the owner — run that. A session that cannot run `sudo` cannot run any of them: there it stops, gives Donnie the one command the refusal named, and waits for its result.
  - **The clone is this item's.** The `ITEM_ID=` line of that output must equal the item's `id` from step 2 (`$ITEM_ID`). Another id → stop: the session is in another item's clone (`TITLE` says which), and it starts in the item's own — `~/r/backlog-driver/driver status` lists the folders, and `driver env ensure "<title>"` makes one and starts its app. No `ITEM_ID=` line (a folder without its marker) → stop: the driver has not finished the folder.
  - **Clone clean, on a fresh start.** `git status --porcelain` at the clone's root must print nothing — untracked files count. Not empty → stop, show Donnie the output. A **resume** expects the opposite — the interrupted run's work is still there, uncommitted — so it skips this check and puts `git status --porcelain` in its report.
  - **The item's app up.** `scripts/data-ui item status` must exit 0. Any other exit: run `scripts/data-ui item start` (the item's own app on its own ports — never a REPL, which `repl` refuses here; by hand, `sudo loop scripts/data-ui item start`), then poll `item status` every ten seconds, ten minutes at most. Still not 0 → stop, and report the `LOG=` line's command with the journal's last lines.
- **The development checkout** — the working directory is under `~/common-lisp/data-ui`:
  - **The item's clone, if it has one.** `grep -l "\"item-id\":\"$ITEM_ID\"" /data/driver/*/*/run/item.json` names a folder → stop and ask Donnie: the item has a clone, and its work belongs there, not in his checkout. An item with no `agent-config` never gets one and is implemented here.
  - **Repo clean.** `git -C ~/common-lisp/data-ui status --porcelain` must output nothing. Untracked files count — including this family's own skill dirs awaiting Donnie's commit; he commits them first. Not empty → stop, show him the output; the house rule is that Donnie provides a clean repo.
  - **Live image up.** `(eval-in-data-ui "(lisp-implementation-type)")` must return a value — via the `Eval` tool (Emacs harnesses) or `emacsclient -s "$(~/r/elisp/ai/agents/emacs-instances --slime)" -e` (OpenCode; see global.md → Elisp Access — find the Emacs instance first: a bare `emacsclient` lands in an instance without Slime and answers `Not connected` while the image is fine). Error, `emacs-instances --slime` exit 1 (no instance holds a Slime connection), or no socket → stop; ask Donnie to start the Data UI image and Slime. Never start Emacs yourself, never pass `-a` to emacsclient.
- **Neither** — `item which` exits 1 and the working directory is not under `~/common-lisp/data-ui`: the staging clone, the production clone, or another copy → stop and ask Donnie where to work.

### 6. Flip to 40 Implementing (or resume)

Contributors: ensure both Donnie and yourself — set semantics, send the full desired list.

```bash
CONTRIBS=$(jq -nc --arg d "Donnie" --arg a "Rose" \
             --argjson e "$EXISTING_CONTRIBS" \
  '(($e // []) + [$d, $a]) | unique')
```

**Fresh start** (item was `30 Ready`) — update, then read the journal, then the event only when it is absent, sequentially. Notes identity is `(:title :item)` — one `→ 40 Implementing` event per item, forever — and the item may have made an earlier excursion into the state (reopened to 30 and started again), so the journal is read before stamping and keeps the first entry:

```bash
DATA=$(jq -nc --arg s "40 Implementing" --argjson c "$CONTRIBS" \
  '{status:$s, contributors:$c}')
$B --name rose update type=items filters=$ITEM_ID data="$DATA" | jq .
# => {"status":"success","result":"<uuid>"} — result must equal $ITEM_ID

EVENT_40_ID=$($B --name rose list type=notes filters="$F" limit=200 \
  | jq -r '.result.records[] | select(.title=="→ 40 Implementing") | .id')
```

`$EVENT_40_ID` non-empty → the journal already holds the event: **no insert**. The flip stands and the first entry stays; report its date as the original start (the resume read below shows it).

Empty → stamp it:

```bash
NOW=$(date -u +%Y-%m-%dT%H:%M:%S)
DATA=$(jq -nc --arg title "→ 40 Implementing" --arg item "$ITEM_TITLE" \
  --arg author "Rose" --arg date "$NOW" \
  '{title:$title, item:$item, kind:"Event",
    author:$author, date:$date}')
$B --name rose insert type=notes data="$DATA" \
    roles='["backlog-agents","contributors"]' \
  | jq -c 'if .status == "success" then .result else . end'
# => {"id":"<uuid>","inserted":true} — keep the id as $EVENT_40_ID
```

The **identity 500** on that insert — `status: "fail"`, `Database error 23505`, naming the `ix_rt_notes_identity` constraint — means the read missed a standing event (a journal past the 200-row window, or a concurrent flip). `/api/insert` answers `inserted:false` only for a byte-identical payload, and a dated event never is: a differing payload is a loud error by design (the sty-unique-index doctrine). Nothing was written — re-run the read, take the standing event's id as `$EVENT_40_ID`, and report its date; never retitle, reword, or retry. Every later journal insert in this skill (steps 8, 9, 9b) is handled the same way.

**Resume** (item already `40 Implementing`) — **no status key, no event**. Send the update only if Donnie or you are missing from `contributors` (a no-op update needlessly re-stamps `updated-at`); if both are present, skip the update entirely. Report "resuming — first entry into `40 Implementing` kept from <date>", taking the date from the journal:

```bash
$B --name rose list type=notes filters="$F" \
  | jq -c '.result.records[] | select(.title=="→ 40 Implementing") | {date, author}'
```

### 7. Implement

The invocation of this skill is Donnie's explicit permission to edit Lisp source files in data-ui for this item — the AGENT.md restriction lifts for the duration. Still:

- Re-read the doc for each area before touching it: `docs/model-reference.md` (models/fixtures), `docs/lisp-style.md` (any Lisp), `docs/hook-registry.md` (hook code) — plus whichever doc AGENT.md names for the area (`docs/rest.md` for the REST layer, `docs/deployment.md` for deploy work, ...).
- Track the implementation steps with your harness's todo/task-list mechanism.
- After editing any `.lisp` or `.el` file: verify parentheses — `(ai-check-parens "<file>")` via the `Eval` tool or `emacsclient -s <socket> -e` (any Emacs instance answers: in an item's clone, one of those `~/r/elisp/ai/agents/emacs-instances` lists with no flag; in the development checkout, the Slime instance) — then reload it into the live image before testing anything, or you test stale code. In an item's clone the reload is the client's heredoc form of `AGENT.md` → *Working in an item's clone* — `~/r/backlog-driver/data-ui-eval - <<EOF` with `(load "$(git rev-parse --show-toplevel)/lisp/model.lisp")`, unquoted so that the path is built from the clone and never typed under `~/common-lisp` — and a broad change is `scripts/data-ui item restart` — by hand, `sudo loop scripts/data-ui item restart` — then a wait for `item status` to exit 0. In the development checkout it is `eval-in-data-ui` with `(load "...")`, and `(hard-reset)` when the change is broad. Mind the `rest.lisp` reload gotcha in AGENT.md.
- Test only through `tests/helpers.lisp` runners; you may add a `run-*` helper there (agents are explicitly permitted to modify that file), but the test suites themselves still need human permission. Test models come only from `models/test/`. In an item's clone every run is `scripts/data-ui tests` or `debug` (by hand, behind `sudo loop`) — never a suite through `data-ui-eval`, whose helpers would reset the item's own app database. In the development checkout, long in-image suites use the background-thread + file pattern (60s eval timeout — never poll with sleeps).
- Frontend changes: `npm run build` in `web/` — without the build, changes are invisible. In an item's clone, `npm ci` first when `web/node_modules` is missing or the lock file changed, and never `npm install`, which may rewrite the tracked `package-lock.json`; in the development checkout, `npm install && npm run build`.
- **Final gate:** `scripts/data-ui tests` (full suite against the code on disk, on an isolated test database — the item's own in a clone, 5445 in the development checkout) must pass before the wrap-up writes of steps 8–9b. In an item's clone by hand it is `sudo loop scripts/data-ui tests` (step 5).
- Never stage or commit anything. All changes stay unstaged for Donnie's review — in an item's clone, in the clone itself, where he reviews and commits.
- In-session direction from Donnie overrides the plan document where they conflict — record every deviation in the summary note.
- **Cannot complete** (blocked, tests failing, plan turns out wrong)? Stop implementing. Leave the item at `40 Implementing` — no 50 flip, no summary note — and report exactly where the work stands: files touched, what is done, what is not, and why. A later run resumes at 40.

### 8. Flip to 50 Code Complete

Only when the plan is implemented and every gate is green. Same discipline as step 6's fresh start — update, then read the journal, then the event only when it is absent, sequentially. The item may have held `50` earlier (reopened and re-implemented); the journal keeps the first entry:

```bash
DATA=$(jq -nc --arg s "50 Code Complete" --argjson c "$CONTRIBS" \
  '{status:$s, contributors:$c}')
$B --name rose update type=items filters=$ITEM_ID data="$DATA" | jq .
# => {"status":"success","result":"<uuid>"} — result must equal $ITEM_ID

EVENT_50_ID=$($B --name rose list type=notes filters="$F" limit=200 \
  | jq -r '.result.records[] | select(.title=="→ 50 Code Complete") | .id')
```

`$EVENT_50_ID` non-empty → the journal already holds the event: **no insert**. The flip stands; report the first entry's date.

Empty → stamp it:

```bash
NOW=$(date -u +%Y-%m-%dT%H:%M:%S)
DATA=$(jq -nc --arg title "→ 50 Code Complete" --arg item "$ITEM_TITLE" \
  --arg author "Rose" --arg date "$NOW" \
  '{title:$title, item:$item, kind:"Event",
    author:$author, date:$date}')
$B --name rose insert type=notes data="$DATA" \
    roles='["backlog-agents","contributors"]' \
  | jq -c 'if .status == "success" then .result else . end'
# => {"id":"<uuid>","inserted":true} — keep the id as $EVENT_50_ID
```

The **identity 500** here is handled as in step 6: the read missed a standing event, nothing was written — re-run the read, take the standing event's id as `$EVENT_50_ID`, and report its date.

### 9. File the implementation-summary Note

A Note-kind journal entry — the app-world equivalent of the old skill's DONE-with-summary. Title `Implementation summary` (unique per item), author = you, date = now, `summary` always sent (≤1000 chars, the searchable surface), `description` = the body, any length (not sortable, no index): what was built, files touched, tests run and their results, deviations from the plan, and what Donnie should look at first in review. The note is filed once per item, so the journal is read first:

```bash
NOTE_ID=$($B --name rose list type=notes filters="$F" limit=200 \
  | jq -r '.result.records[] | select(.title=="Implementation summary") | .id')
```

`$NOTE_ID` non-empty → a prior run already filed this note (an interrupted run that got as far as the note): **no insert**. Stop and ask Donnie whether to update the existing row — never re-file under a retitled name.

Empty → file it:

```bash
[ "${#SUMMARY}" -le 1000 ] || { echo "summary over 1000 chars" >&2; exit 1; }
DATA=$(jq -nc --arg title "Implementation summary" --arg item "$ITEM_TITLE" \
  --arg author "Rose" --arg date "$NOW" \
  --arg summary "$SUMMARY" --arg desc "$DESC" \
  '{title:$title, item:$item, kind:"Note",
    author:$author, date:$date,
    summary:$summary, description:$desc}')
$B --name rose insert type=notes data="$DATA" \
    roles='["backlog-agents","contributors"]' \
  | jq -c 'if .status == "success" then .result else . end'
# => {"id":"<uuid>","inserted":true} — keep the id as $NOTE_ID
```

The **identity 500** here is handled as in step 6, with step 9's own follow-up: the read missed a standing note, nothing was written — re-run the read, take the standing note's id as `$NOTE_ID`, and stop and ask as above.

### 9b. Note the parent, when the item is a child

A **child item** carries a marker line in its description: `Parent: <item title>` — spelled exactly `Parent:`, the line starting with it (an optional list bullet before it is tolerated). The title is written as a markdown link to the parent, `Parent: [<item title>](<url>)` (decided 2026-12-02), and is the text inside the brackets; a plain-text title still reads — either way it must be the parent's exact title. The last `sed` strips the link. Each child that reaches code complete adds one tally note to its parent's journal, so an umbrella item (for example "Blog project") can be closed once every child in its dependency list has landed. The note is stamped **once per child**: this step reads the parent's journal first and inserts only when the note is absent, so a re-run after a reopen never attempts a second insert. Nothing here touches the parent's state — its Open → Implementing → Done path is Donnie's.

Detect the marker and resolve the parent by exact title (the title `in` filter is `:eq`-bug-safe):

```bash
MARK='^[[:space:]]*([-*+][[:space:]]+)?Parent:'
PARENT_TITLE=$($B --name rose item type=items id=$ITEM_ID \
  | jq -r '.result.record.description // ""' \
  | grep -m1 -E "$MARK" \
  | sed -E "s/$MARK//; s/^[[:space:]]+//; s/[[:space:]]+\$//; s/^\[(.*)\]\([^)]+\)\$/\1/")

# empty PARENT_TITLE → not a child: skip the rest of this step
PF=$(jq -nc --arg t "$PARENT_TITLE" '[["items","title","in",[$t]]]')
$B --name rose list type=items filters="$PF" limit=1 \
  | jq '.result.records[0] | {id, title, status, "public-url"}'
```

No record → **stop and report**: the marker names no item (exact-title match; never guess or fuzzy-match). The child's own bookkeeping is complete by now — the 50 flip, its event and the summary note all stand — so this is a partial failure for step 10's report, not a reason to redo anything.

Read the parent's journal once — the read is both the existence check and the report's tally count. The tally note's title is `Land: <child title>` — a note's identity is `(title, item)`, so the child's title keeps one note per child per parent:

```bash
PARENT_NOTES=$($B --name rose list type=notes filters="$PF" limit=200)
LAND_NOTE_ID=$(jq -r --arg t "Land: $ITEM_TITLE" \
  '.result.records[] | select(.title == $t) | .id' <<<"$PARENT_NOTES")

# the parent's tally, for the report — before this run's stamp
jq -c '[.result.records[] | select(.title | startswith("Land: "))]
    | {landed: length, children: map(.title[6:])}' <<<"$PARENT_NOTES"
```

`$LAND_NOTE_ID` non-empty → this child's tally note already stands on the parent (an earlier run reached 50, the item was reopened and implemented again): **do not insert**. The journal keeps the first stamp — never retitle or reword it; its date goes in the step 10 report. Skip the insert and go to step 10.

Empty → stamp the tally note:

```bash
NOW=$(date -u +%Y-%m-%dT%H:%M:%S)
# the child's link is a hash link, never the public URL (decided 2026-12-02):
# a public page depends on a live guest-read check and 404s once that is
# revoked; the hash link needs only the item to exist
LINK="https://backlog.demo.data-ui.com/#/app?type=items&id=$ITEM_ID"
SUMMARY="$ITEM_TITLE reached 50 Code Complete on $NOW, by Rose"
DESC="A child of this item: its description carries the marker."
DESC="$DESC $SUMMARY. The implementation summary is on its journal:"
DESC="$DESC $LINK"
DATA=$(jq -nc --arg title "Land: $ITEM_TITLE" --arg item "$PARENT_TITLE" \
  --arg author "Rose" --arg date "$NOW" \
  --arg summary "$SUMMARY" --arg desc "$DESC" \
  '{title:$title, item:$item, kind:"Note", author:$author, date:$date,
    summary:$summary, description:$desc}')
$B --name rose insert type=notes data="$DATA" \
    roles='["backlog-agents","contributors"]' \
  | jq -c 'if .status == "success" then .result else . end'
# => {"id":"<uuid>","inserted":true} — keep the id as $LAND_NOTE_ID;
#    the parent's tally is the count above plus this note
```

A duplicate on that insert — the **identity 500** (step 6) — means the read missed a standing note: another agent stamped it between the read and the insert, or the parent's journal runs past the 200-row window. Nothing was written. The flips stand and the journal keeps that first stamp: re-run the read, take the standing note's id as `$LAND_NOTE_ID`, and report its date; never retitle, reword, or retry.

Donnie flips the parent to `60 Done` when every child in its dependency list appears there.

### 10. Verify and report

```bash
$B --name rose item type=items id=$ITEM_ID \
  | jq '.result.record | {title, status, contributors,
      "updated-at", "public-url"}'

for ID in $EVENT_40_ID $EVENT_50_ID $NOTE_ID; do
  $B --name rose item type=notes id=$ID \
    | jq -c '.result.record | {title, kind, author, date}'
done

# the tally note — only when step 9b ran
[ -n "$LAND_NOTE_ID" ] && $B --name rose item type=notes id=$LAND_NOTE_ID \
  | jq -c '.result.record | {title, item, kind, author, date}'
```

Check: item `status` is `50 Code Complete`; `contributors` include Donnie and you; `updated-at` bumped; each event and the note exist with the right author and date; when step 9b ran, the tally note names the parent.

Report to Donnie: the item title and its full state path (`30 → 40 → 50`, or `40 → 50` resuming, with the original-start date on a resume); the plan source used (canonical plan title + kind — noting title drift — or **item description, flagged**); the checkout the work is in — in an item's clone: its `CHECKOUT` path, the app's `URL` from `item status`, and its branch when that is not `master`; files touched; test results including the final gate (`scripts/data-ui tests`) and the frontend build when `web/` changed; the events and note referenced by title (noting standing first entries by date); when the item is a child, the parent's tally (`Land: <item>` on the parent — an earlier stamp's date when the note already stood — and how many Land notes the parent holds); a link to the item (its `public-url` when the row is public, otherwise the hash link `https://backlog.demo.data-ui.com/#/app?type=items&id=<uuid>`). **All changes are unstaged** — he reviews, commits, then flips `60 Done` (by hand or change-item-state). No transactions — on partial failure say exactly what landed: a failed 50-flip leaves the work real but the item at `40 Implementing` (re-run step 8); a failed note insert leaves both flips standing (re-run step 9); a failed parent lookup or tally-note insert leaves all of that standing (re-run step 9b once the marker names a real item).

## Inputs

- **Item title** (required) — the exact title of the item to implement.
- **Extra direction** (optional) — in-session instructions from Donnie override the plan document where they conflict; every deviation is recorded in the summary note.

## Notes

- **End state is `50 Code Complete`, never `60 Done`**: commit and the 60 flip are Donnie's — the house workflow (the agent never stages or commits; the human reviews, then closes).
- **Resume semantics:** `40 Implementing` is re-enterable; the journal keeps the *first* `→ 40 Implementing` event; a resume stamps no duplicate events and skips a no-op item update (a pointless `updated-at` re-stamp).
- **Journal inserts read first:** every event and note this skill writes is checked against the journal before the insert, so a standing row is never posted twice. A duplicate that slips past a read surfaces as the identity 500, never as `inserted:false` — `/api/insert` gives that reply only for a byte-identical payload (step 6 has the detail). The insert lines print the whole error envelope on failure (`jq -c 'if .status == "success" then .result else . end'`); a bare `jq '.result'` would reduce the 500 to `null`.
- **The plan-source chain is stateless** — a resume resolves it the same way: the canonical plan is the kind-`Simple`-or-`Synthesized` row among the plans referencing the item. Title drift from a later item retitle doesn't change that (the kind marks canonical, not the title); only the conventional name drifts.
- The only filters issued here are the items title `in` lookup, that same row applied to `type=notes` (journal reads) and `type=plans` (plan-source resolution). Never `["plans","item","eq",...]` or `["notes","item","eq",...]` (same-type `:eq` on a reference field 500s; backlog-api has the detail).
- The clean-repo gate counts untracked files — this family's own skill dirs block the first run until Donnie commits them. That is the house rule (he provides a clean repo), not a bug.
- **Two sets of rules, chosen once.** Step 5 picks the clone's or the development's by `scripts/data-ui item which`, and nothing later in the skill asks again; in the clone's, whose session it is — the driver's, or by hand — is said there too.
- Sequential writes: 40-flip update → event → *(implement)* → 50-flip update → event → note → the parent's tally note, when the item is a child. Never parallel.
- Reference fields submit display names (`status` = the state display name, `item` = the item title, `kind` = "Event" / "Note", `author` = your author row name); list fields submit arrays; JSON wire keys are hyphenated (the `data=` payloads).
- Agents **create** and **update** but never **delete**; this skill updates one item and inserts at most two events, one note, and one `Land:` tally note on the parent.
- The old file-world skill, `implement-data-ui-plan`, was retired at the November 2026 cutover (skill dirs and org backlog files deleted; git history keeps them); its craft (clean repo, live image, permission framing, paren checks, test gates, unstaged wrap-up) lives on in steps 5, 7, and 10.
