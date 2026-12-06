---
description: "The planning driver's unattended create step (~/r/backlog-driver, launched by `driver wake`; the driver is the only caller — never load it by hand, load create-simple-plan instead). For a backlog item of the production Data UI Backlog app (backlog.demo.data-ui.com) at 20 Planning that holds no plan of any kind: load create-simple-plan and run it exactly, with the overrides below — the inputs come from the driver's message, identity is AI_AGENT's, no status change and no event, ground truth is the data-ui checkout of the current directory, and wherever the base skill would stop and ask Donnie it refuses and files nothing. Files one Simple-kind plan row titled 'Plan: <item title>' and links it on the item. Success ends 'RESULT: ok <plan id>', a refusal ends 'RESULT: refused <reason>'; the driver judges by the journal, never by that line."
name: loop-create-plan
---

# Skill: loop-create-plan

The driver's create step, run unattended: one headless `opencode run` that `driver wake` launches as the config's `planner-1`, in the item's clone, with nobody at the keyboard. It is a delta over `create-simple-plan`, never a second copy of it: the base skill keeps the title convention, the payload shapes and the identity-500 handling, and this file carries only what running unattended changes. `create-simple-plan` itself is unchanged for interactive use.

**Load `create-simple-plan` and follow it, with these overrides.**

## Overrides common to the three loop skills

- **Inputs come from the message, not from Donnie.** The driver's message names the item title and the pass number. There is no in-session direction and nobody to ask.
- **Identity is `AI_AGENT`'s.** `AI_AGENT` names the agent the driver launched this run as. Every wrapper call is `backlog --name "$AI_AGENT" …` — never the base skill's example `--name rose`, and never `--provider`/`--model` (whoami checks `--name` before `$AI_AGENT`, so a copied example files as Rose). The `author` in every payload, and the contributor the skill ensures, are the resolved agent's: its `whoami --name "$AI_AGENT"` line prints the `author`. `AI_AGENT` unset, empty, or naming no registered agent → refuse.
- **Never ask.** Where the base skill says stop and ask Donnie — a state guard, an existing plan, a palette gap, a cross-check that disagrees, an identity 500 — refuse: file nothing, write nothing, and end with `RESULT: refused <reason>`. Success ends `RESULT: ok <row id>`. The driver judges by the journal, never by this line; a refusal costs one attempt, like any failure.
- **No status change and no event.** The item's status is never changed and no `→ <state>` event is stamped; pass events belong to the driver.
- **Ground truth is the data-ui checkout of the current directory** — the item's clone, where the run starts — not `~/common-lisp/data-ui`. Consult the area docs the clone carries (`AGENT.md` names them) when judging the code.

## Overrides for this skill

- **Refuse unless the item is at `20 Planning` and holds no plan of any kind.** Base step 3's `20 Planning` row is the only one that proceeds, so the step 8 update carries no `status` key; every other state, and base step 4's "any row at all" guard, is a refusal.
- **Base step 9 does not run** — no `→ 20 Planning` event.
- **Base steps 2 and 5 through 8 run as written.** The journal read of step 2 is context for the draft. A Note from Donnie already on the item is context too, not a reason to skip: the driver folds it on the following wake, before the first review.
- **Draft against the clone.** Research the code in the current directory. No image and no database is provided: do not start one, and name in the plan the claims the run could not run.
- **A landed plan with a failed item update is not retried.** When the plan insert succeeded and the step 8 update failed, report what landed and stop: the driver links the plan, ensures the contributors, and files a Repair Note.
- **End with a short report** whose last line is `RESULT: ok <plan id>`, or `RESULT: refused <reason>`.
