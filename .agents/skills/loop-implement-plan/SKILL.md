---
description: "The driver's unattended implement step (~/r/backlog-driver, launched by `driver wake`; the driver is the only caller — never load it by hand, load implement-plan instead). For a backlog item of the production Data UI Backlog app (backlog.demo.data-ui.com) at 40 Implementing that holds a canonical plan (Simple or Synthesized): load implement-plan and run it with the overrides below — inputs come from the driver's message, identity is AI_AGENT's, no status change, no event and no parent tally note (base steps 6, 8 and 9b belong to the driver), the journal is read whole so Donnie's Notes guide the work, the checkout is the item's clone in the current directory (clean on attempt 1, resumed in place after), edited Lisp files are checked with ~/r/backlog-driver/lisp-parens and reloaded through ~/r/backlog-driver/data-ui-eval (or `scripts/data-ui item restart`), the final gate is `scripts/data-ui tests`, and wherever the base skill would stop and ask Donnie it refuses and files nothing. Files one Note-kind journal entry titled as the message names ('Implementation summary' or 'Implementation summary (pass N)'). Success ends 'RESULT: ok <note id>', a refusal ends 'RESULT: refused <reason>', and an unfinished run ends 'RESULT: incomplete <where the work stands>'; the driver judges by the journal, never by that line."
name: loop-implement-plan
---

# Skill: loop-implement-plan

The driver's implement step, run unattended: one headless `opencode run` that `driver wake` launches as the config's `implementer` under the `backlog-implement` agent, in the item's clone, with nobody at the keyboard. It is a delta over `implement-plan`, never a second copy of it: the base skill keeps the lookup shapes, the plan-source rules, the doc discipline, the summary Note payload and the identity-500 handling, and this file carries only what running unattended changes. `implement-plan` itself is unchanged for interactive use.

**Load `implement-plan` and follow it, with these overrides.**

## Overrides common to the loop skills

- **Inputs come from the message, not from Donnie.** The driver's message names the item title, the implementation number, the attempt number (`attempt K of L`, `— resuming` when K is above 1), the exact title the summary Note takes, Donnie's Notes on the item, and on a resume the last attempt's final reply and transcript path. There is no in-session direction and nobody to ask.
- **Identity is `AI_AGENT`'s.** `AI_AGENT` names the agent the driver launched this run as. Every wrapper call is `backlog --name "$AI_AGENT" …` — never the base skill's example `--name rose`, and never `--provider`/`--model` (whoami checks `--name` before `$AI_AGENT`, so a copied example files as Rose). The `author` in the summary Note is the resolved agent's: its `whoami --name "$AI_AGENT"` line prints the `author`. `AI_AGENT` unset, empty, or naming no registered agent → refuse.
- **Never ask.** Where the base skill says stop and ask Donnie — a state guard, no canonical plan, a superseded plan, a cross-check that disagrees, an existing summary Note, an identity 500 — refuse: file nothing, write nothing to the backlog, and end with `RESULT: refused <reason>`. Success ends `RESULT: ok <note id>`, and work that cannot be completed ends `RESULT: incomplete <where the work stands>`. The driver judges by the journal, never by this line; anything short of the summary Note costs one attempt.
- **No status change, no event and no parent note.** Base steps 6, 8 and 9b belong to the driver and do not run: never update the item's `status` or `contributors`, never stamp `→ 40 Implementing` or `→ 50 Code Complete`, and never stamp a `Land:` note on a parent. The run's one write to the backlog is the implementation-summary Note (step 9).
- **Ground truth is the data-ui checkout of the current directory** — the item's clone, where the run starts — not `~/common-lisp/data-ui`. Edit only inside this checkout, leave every change unstaged, and never stage, commit or push. Consult the area docs the clone carries (`AGENT.md` names them) before touching each area.
- **Evaluating in a Lisp image goes through `~/r/backlog-driver/data-ui-eval` and nothing else.** The item's app is the driver's to start — it asked for it from this clone before this run began, on ports of its own: start no image and no database, and never use `eval-in-data-ui`, `emacsclient`, `emacs-instances` or Slime — they reach Donnie's Emacs and the development image. The app may still be coming up, because the wake does not wait for it: before the first call, poll `scripts/data-ui item status` every ten seconds until it exits 0, and give up after ten minutes — go on without the image and say so in the final report. Then, from the clone, `~/r/backlog-driver/data-ui-eval '<form>'` (or `-`, to read the form from stdin, which spares the shell its quoting) prints one JSON object — `output`, `values`, `error`, the three strings `eval-in-data-ui` returns — and exits 0 when `error` is null. It evaluates only in an image that loaded the checkout it is run in, and never on ports 4010 or 4011. One form a call; several go in one `(progn …)`. Never run a test suite through it: the helpers reset the database the app runs on. `scripts/data-ui tests` from the clone is the suite, on the item's own test database.

## Journal read override (step 2)

Replace step 2's single-page journal list with the whole-journal read below: `form=update-form` (descriptions come back in the list call, so Donnie's Notes are read in full), `sort=created-at:desc`, `limit=200`, paged by `offset` until a page comes back short. `mktemp -d` creates the scratch directory under `$TMPDIR` (never straight under `/tmp`).

```bash
B=~/r/elisp/ai/agents/backlog
F=$(jq -nc --arg t "$ITEM_TITLE" '[["items","title","in",[$t]]]')
D=$(mktemp -d); OFF=0
while :; do
    PAGE="$D/$(printf %05d "$OFF").json"
    $B --name "$AI_AGENT" list type=notes filters="$F" form=update-form \
        sort=created-at:desc limit=200 offset=$OFF > "$PAGE" || break
    N=$(jq -e 'select(.status == "success") | .result.records | length' "$PAGE") || break
    [ "$N" -lt 200 ] && break
    OFF=$((OFF + 200))
done
jq -cs '[.[].result.records] | add // []' "$D"/*.json > "$D/journal.json"   # newest first
```

Read every Note by `Donnie` or `Donnie (P)` from `$D/journal.json` (oldest first) alongside the item's description and the canonical plan: his Notes carry the direction an in-session instruction gives in an interactive run.

## State and plan overrides (steps 3 and 4)

- **Step 3 — the item must be at `40 Implementing`.** Any other status — including `30 Ready`, which means a run was launched without the driver's flip — is a refusal: file nothing and end `RESULT: refused item is at <status>, not 40 Implementing`.
- **Step 4 — a canonical plan is required.** Resolve the plan rows exactly as base step 4 does, with one override: **every non-canonical outcome is a refusal** — two or more canonical plans, Independents only (one or more), a cross-check mismatch against the item's `plans` list, a plan that declares itself superseded or withdrawn, or **no plan at all** (do not fall back to the item's description). Only a single canonical plan (`Simple` or `Synthesized`) proceeds.

## Workspace and app guard override (step 5)

Replace base step 5 whole:

- **The checkout is the item's clone in the current directory.** Run `scripts/data-ui item which` from the current directory: it must exit 0 and its `ITEM_ID=` line must equal `$ITEM_ID` from step 2. Any other exit or a different id → refuse (`RESULT: refused not in this item's clone`).
- **Working tree state by attempt.** On a fresh start (the message does not say `— resuming`), `git status --porcelain` at the clone's root must print nothing (untracked files count), or refuse (`RESULT: refused clone is not clean on fresh start`). On a resume (the message says `— resuming`), the tree may hold what earlier attempts left: inspect `git status --porcelain`, `git diff`, and any previous attempt's final reply and transcript named in the message, and continue from there without discarding or resetting earlier work.
- **The item's app is the driver's to start.** Never run `scripts/data-ui item start`. When the run needs the item's image, poll `scripts/data-ui item status` every ten seconds for ten minutes at most (60 iterations) until it exits 0:

  ```bash
  for ((i = 0; i < 60; i++)); do scripts/data-ui item status >/dev/null && break; sleep 10; done
  ```

  If it never exits 0, go on without the image and say so in the summary Note and final report.

## Steps 6, 8 and 9b do not run

The driver flipped the item to `40 Implementing`, ensured contributors and stamped the entry event before launching this run, and will flip it to `50 Code Complete`, stamp that event, restart the item's app and file any parent's `Land:` note once the summary Note lands. Skip base steps 6, 8 and 9b completely.

## Implementation overrides (step 7)

Keep base step 7's doc-reading, plan-following and unstaged-changes rules, with Donnie's Notes on the item serving as in-session direction (they override the plan document where they conflict; record every deviation in the summary Note), and replace these five bullets:

- **Parenthesis checking without Emacs.** After editing any `.lisp` file, check its parentheses with `~/r/backlog-driver/lisp-parens <file>…` (exits 0 when balanced, 1 with line-numbered issues). Never call `ai-check-parens`, `ai-parens-issues`, `emacsclient` or `emacs-instances` — there is no Emacs in an unattended run.
- **Reloading edited Lisp files into the item's image.** The suite runs the code on disk, so the image matters only to forms evaluated in it and to what the app serves. After editing a `.lisp` file and checking its parentheses, before evaluating in the image or looking at the app, reload it from the clone with `~/r/backlog-driver/data-ui-eval '(load "lisp/<file>.lisp")'` (the image's working directory is already the clone), or for a broad change restart the app with `scripts/data-ui item restart` from the clone and poll `scripts/data-ui item status` until it exits 0. Never `(hard-reset)` and never `set-model` through the client: the item's database keeps its rows and each resets what it sees. Compiler warnings are not returned by `data-ui-eval` (`eval-safely` drops `*error-output*`), so a file that compiles with warnings reloads quietly; the suite on disk is the check.
- **Running tests.** Run the full suite from the clone with `scripts/data-ui tests` — it runs on the item's own test database against the code on disk and is the final gate before step 9. Never run any `run-*` helper or test suite through `data-ui-eval` (it would reset the item's app database). Test models come only from `models/test/`, and existing test suites still require Donnie's permission unless the canonical plan specifies editing them.
- **Frontend builds.** When `web/` changes, run `npm run build` in `web/` — without it, frontend changes are invisible. Run `npm ci` first only when `web/node_modules` is missing or `web/package-lock.json` changed; never run `npm install`, which may rewrite the tracked `package-lock.json` and leave an unasked diff.
- **Cannot complete.** If blocked, if tests fail and cannot be fixed cleanly, if the plan turns out wrong, or if the run is approaching its limit without a green final gate: stop implementing, leave the working tree as it stands (unstaged, nothing staged, committed or reverted), file nothing to the backlog, remove the scratch directory (`rm -rf "$D"`), and end with `RESULT: incomplete <where the work stands>`, naming the files touched, what is done, what is not, and why. The next attempt receives that final reply as its starting point.

## Summary Note and verification overrides (steps 9 and 10)

- **Step 9 runs as written, with the title the message names** (`Implementation summary` for implementation 1, `Implementation summary (pass N)` for later implementations) and `author` set to the resolved `$AI_AGENT`'s author. Check `$D/journal.json` (and a fresh read before the insert) for a standing row with that title: if one already stands, or if the insert meets an identity 500, refuse (`RESULT: refused summary note already exists`) — never retitle. Keep `summary` at or under 1,000 characters; include what was built, files touched, tests run and their results (including `scripts/data-ui tests` and any frontend build), whether the image was reached, deviations from the plan (including any direction from Donnie's Notes), and what Donnie should look at first in review.
- **Step 10 verifies the summary row only** (`$B --name "$AI_AGENT" item type=notes id=$NOTE_ID`) and prints a short final report naming the clone's path, the item app's `URL` (from `scripts/data-ui item status`, when available), the files touched, the final gate result, and any deviations. Never leave files staged or committed.
- **End lines and cleanup.** The run's last shell command removes the scratch directory: `rm -rf "$D"`. End the final reply with `RESULT: ok <note id>` on success, `RESULT: refused <reason>` on refusal, or `RESULT: incomplete <where the work stands>` when unfinished.
