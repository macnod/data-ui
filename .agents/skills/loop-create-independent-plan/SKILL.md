---
description: "The planning driver's unattended independent planning step (~/r/backlog-driver, launched by `driver wake`; the driver is the only caller — never load it by hand, load create-independent-plan instead). For a backlog item of the production Data UI Backlog app (backlog.demo.data-ui.com) at 20 Planning: load create-independent-plan and run it exactly, with the overrides below — inputs come from the driver's message, identity is AI_AGENT's, no status change and no event, ground truth is the data-ui checkout of the current directory, strict blindness toward peer plans and ../run/ transcripts, and wherever the base skill would stop and ask Donnie it refuses and files nothing. Files one Independent-kind plan row titled '<short item name> - <agent display name>' and links it on the item. Success ends 'RESULT: ok <plan id>', a refusal ends 'RESULT: refused <reason>'; the driver judges by the journal, never by that line."
name: loop-create-independent-plan
---

# Skill: loop-create-independent-plan

The driver's independent planning step, run unattended: one headless `opencode run` that `driver wake` launches as the config's `planner-1` or `planner-2`, in the item's clone, with nobody at the keyboard. It is a delta over `create-independent-plan`, never a second copy of it: the base skill keeps the title convention, the payload shapes and the identity-500 handling, and this file carries only what running unattended — and blindly — changes. `create-independent-plan` itself is unchanged for interactive use.

**Load `create-independent-plan` and follow it, with these overrides.**

## Overrides common to the planning loop skills

- **Inputs come from the message, not from Donnie.** The driver's message names the item title and the pass number. There is no in-session direction and nobody to ask.
- **Identity is `AI_AGENT`'s.** `AI_AGENT` names the agent the driver launched this run as. Every wrapper call is `backlog --name "$AI_AGENT" …` — never the base skill's example `--name rose`, and never `--provider`/`--model` (whoami checks `--name` before `$AI_AGENT`, so a copied example files as Rose). The `author` in every payload, and the contributor the skill ensures, are the resolved agent's: its `whoami --name "$AI_AGENT"` line prints the `author`. `AI_AGENT` unset, empty, or naming no registered agent → refuse.
- **Never ask.** Where the base skill says stop and ask Donnie — a state guard, an existing plan, a palette gap, a cross-check that disagrees, an identity 500 — refuse: file nothing, write nothing, and end with `RESULT: refused <reason>`. Success ends `RESULT: ok <row id>`. The driver judges by the journal, never by this line; a refusal costs one attempt, like any failure.
- **No status change and no event.** The item's status is never changed and no `→ <state>` event is stamped; pass events belong to the driver.
- **Ground truth is the data-ui checkout of the current directory** — the item's clone, where the run starts — not `~/common-lisp/data-ui`. Consult the area docs the clone carries (`AGENT.md` names them) when judging the code.
- **Evaluating in a Lisp image goes through `~/r/backlog-driver/data-ui-eval` and nothing else.** The item's app is the driver's to start — it asked for it from this clone before this run began, on ports of its own: start no image and no database, and never use `eval-in-data-ui`, `emacsclient`, `emacs-instances` or Slime — they reach Donnie's Emacs and the development image. The app may still be coming up, because the wake does not wait for it: before the first call, poll `scripts/data-ui item status` every ten seconds until it exits 0, and give up after ten minutes — go on without the image and say so in the final report. Then, from the clone, `~/r/backlog-driver/data-ui-eval '<form>'` (or `-`, to read the form from stdin, which spares the shell its quoting) prints one JSON object — `output`, `values`, `error`, the three strings `eval-in-data-ui` returns — and exits 0 when `error` is null. It evaluates only in an image that loaded the checkout it is run in, and never on ports 4010 or 4011. One form a call; several go in one `(progn …)`. Never run a test suite through it: the helpers reset the database the app runs on. `scripts/data-ui tests` from the clone is the suite, on the item's own test database.

## Blindness rule (mandatory)

A second independent planner runs after the first on the same item in the same folder. Independence depends on never seeing any peer plan:

- **Never inspect peer plans.** Never call `backlog item type=plans` on any other plan, and never print any other plan's `title`, `summary`, or `description` from `list type=plans` (`:plans :list-form` returns `:summary`, up to 1,000 characters, so raw `list type=plans` leaks a peer's design if printed).
- **Never read `../run/`.** Prior steps' `.jsonl` transcripts live beside `repo/` under `../run/`; do not list, open, or search anything under `../run/`.
- **Keep `EXISTING_PLANS` opaque.** In base step 2, print only `{id, title, status, contributors}` for context; capture the item's `.plans` array directly into a shell variable (or temporary file) without echoing it and pass it straight to `jq` in base step 7 solely so existing links are preserved when appending your new plan title.
- **Run this blind guard before drafting.** Pipe `list type=plans` directly into `jq` with this run's resolved author so stdout prints only `ok` or a `refuse:` line — a peer `Independent` authored by another agent prints `ok` without revealing its title, summary, or description:

```bash
B=~/r/elisp/ai/agents/backlog
AUTHOR=$(~/r/elisp/ai/agents/whoami --name "$AI_AGENT" | jq -r '.author')
F=$(jq -nc --arg t "$ITEM_TITLE" '[["items","title","in",[$t]]]')
$B --name "$AI_AGENT" list type=plans filters="$F" \
  | jq -r --arg author "$AUTHOR" '
      if .status != "success" then "refuse: failed to list plans"
      elif any(.result.records[]; .kind == "Simple" or .kind == "Synthesized") then "refuse: canonical plan already exists"
      elif any(.result.records[]; .kind == "Independent" and ((.author // "") | ascii_downcase) == ($author | ascii_downcase)) then "refuse: already have an Independent plan by this author on this item"
      else "ok" end'
```

## Overrides for this skill

- **Refuse unless the item is at `20 Planning` and passes the blind guard.** Base step 3's `20 Planning` row is the only one that proceeds, so the step 7 update carries no `status` key; every other state, and any output from the blind guard other than `ok`, is a refusal.
- **Base step 8 does not run** — no `→ 20 Planning` event.
- **Base steps 2 and 4 through 7 run as written**, subject to the blindness rule above. Read the full descriptions of `Note`-kind rows on the item's journal (`form=update-form` on `list type=notes`, or `item type=notes` for each `Note` row) so `Details` and any Donnie Notes are drafting context. A Note from Donnie already on the item is context too, not a reason to skip: the driver folds it after the canonical plan lands, before the first review.
- **Draft against the clone.** Research the code in the current directory; where a claim about the running code would settle something, ask the item's image with `~/r/backlog-driver/data-ui-eval` (the common override above), once `scripts/data-ui item status` exits 0. The app is the driver's to start and may still be coming up: start no image and no database, and name in the plan the claims the run could not run.
- **Identity 500 on insert (base step 6) is a refusal.** Do not look up or print peer plan rows and never silently retitle; end `RESULT: refused plan title collision`.
- **A landed plan with a failed item update is not retried.** When the plan insert succeeded and the step 7 update failed, report what landed (the plan id and title) and stop: the driver links the plan, ensures the contributors, and files a Repair Note.
- **Base step 9 verifies only your own plan row (`id=$PLAN_ID`) and the item update** (checking that your new plan title appears in `.plans` without printing peer plan titles), and ends with a short report whose last line is `RESULT: ok <plan id>`, or `RESULT: refused <reason>`.
