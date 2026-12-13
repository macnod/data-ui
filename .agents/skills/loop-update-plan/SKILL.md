---
description: "The planning driver's unattended update step (~/r/backlog-driver, launched by `driver wake`; the driver is the only caller — never load it by hand, load update-plan instead). For the canonical plan (kind Simple or Synthesized) of a backlog item of the production Data UI Backlog app (backlog.demo.data-ui.com) at 20 Planning: load update-plan and run it exactly, with the overrides below — the feedback is the Note ids the driver's message names (Donnie's Notes: kind Note, author Donnie or Donnie (P)) plus the latest Review when it is the latest loop note and is not closing; the journal is read whole and the current pass is its window; a closing Review contributes no findings, and the base skill's closed-loop and latest-Update stops apply only when no Note is given; each disposition opens with a Responds to: line and carries one Folded: line per Note; identity is AI_AGENT's, ground truth is the data-ui checkout of the current directory, and wherever the base skill would stop and ask Donnie it refuses and files nothing — with one exception: findings already reflected in the plan get their disposition, never a refusal. Updates the plan row and files one Update-kind journal note titled 'Update disposition — N', counted over every pass. Success ends 'RESULT: ok <note id>', a refusal ends 'RESULT: refused <reason>'; the driver judges by the journal, never by that line."
name: loop-update-plan
---

# Skill: loop-update-plan

The driver's update step, run unattended: one headless `opencode run` that `driver wake` launches as the config's `updater`, in the item's clone, with nobody at the keyboard. It is a delta over `update-plan`, never a second copy of it: the base skill keeps the verify-before-accepting discipline, the disposition shape, the payload shapes and the identity-500 handling, and this file carries only what running unattended changes. `update-plan` itself is unchanged for interactive use.

**Load `update-plan` and follow it, with these overrides.**

## Overrides common to the planning loop skills

- **Inputs come from the message, not from Donnie.** The driver's message names the item title, the pass number and the feedback Note ids. There is no in-session direction and nobody to ask.
- **Identity is `AI_AGENT`'s.** `AI_AGENT` names the agent the driver launched this run as. Every wrapper call is `backlog --name "$AI_AGENT" …` — never the base skill's example `--name rose`, and never `--provider`/`--model` (whoami checks `--name` before `$AI_AGENT`, so a copied example files as Rose). The `author` in every payload, and the contributor the skill ensures, are the resolved agent's: its `whoami --name "$AI_AGENT"` line prints the `author`. `AI_AGENT` unset, empty, or naming no registered agent → refuse.
- **Never ask.** Where the base skill says stop and ask Donnie — no canonical plan, an identity 500, a palette gap — refuse: file nothing, write nothing, and end with `RESULT: refused <reason>`. Success ends `RESULT: ok <row id>`. The driver judges by the journal, never by this line; a refusal costs one attempt, like any failure. One base-skill stop is not a refusal: the backstop for findings already reflected (*Feedback override*), which files its disposition instead.
- **No status change and no event.** The item's status is never changed and no `→ <state>` event is stamped; pass events belong to the driver.
- **Ground truth is the data-ui checkout of the current directory** — the item's clone, where the run starts — not `~/common-lisp/data-ui`. This replaces the ground-truth sentence under the base skill's heading *7. Verify the findings and fold*; consult the area docs the clone carries (`AGENT.md` names them) when judging the code.
- **Evaluating in a Lisp image goes through `~/r/backlog-driver/data-ui-eval` and nothing else.** The item's app is the driver's to start — it asked for it from this clone before this run began, on ports of its own: start no image and no database, and never use `eval-in-data-ui`, `emacsclient`, `emacs-instances` or Slime — they reach Donnie's Emacs and the development image. The app may still be coming up, because the wake does not wait for it: before the first call, poll `scripts/data-ui item status` every ten seconds until it exits 0, and give up after ten minutes — go on without the image and say so in the final report. Then, from the clone, `~/r/backlog-driver/data-ui-eval '<form>'` (or `-`, to read the form from stdin, which spares the shell its quoting) prints one JSON object — `output`, `values`, `error`, the three strings `eval-in-data-ui` returns — and exits 0 when `error` is null. It evaluates only in an image that loaded the checkout it is run in, and never on ports 4010 or 4011. One form a call; several go in one `(progn …)`. Never run a test suite through it: the helpers reset the database the app runs on. `scripts/data-ui tests` from the clone is the suite, on the item's own test database.

## Journal read override (step 4)

Replace step 4's `sort=date:desc limit=100` with the same whole-journal read `loop-review-plan` uses: `form=update-form` (descriptions come back in the list call, and the fold checks read them), `sort=created-at:desc`, `limit=200`, paged by `offset` until a page comes back short. The read must not stop once the newest pass event is in hand: `update_count` counts the kind over the full set, every pass, because notes identity is `(:title :item)` and a repeated title is the identity 500.

The blocks below share shell variables (`$B`, `$F`, `$D`): a shell tool's variables do not survive its call, so run them in one invocation, or set them again in each.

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

A failed page ends the read early — check `$OFF` against the journal before trusting a count from it. `latest_loop` comes from the window — the rows after the newest pass event, a row titled `→ 20 Planning` or `→ 20 Planning (pass N)`, or the whole journal when there is none.

```bash
jq -c '
  def pass_event: (.title == "→ 20 Planning") or (.title | startswith("→ 20 Planning (pass "));
  def closing: ((.summary // "") | ascii_downcase | startswith("nothing substantive"))
            and ((.description // "") | sub("\n$"; "") | split("\n") | last == "nothing substantive");
  (reduce .[] as $r ({rows: [], cut: false}
      ; if .cut then . else (if ($r | pass_event) then (.cut = true) else (.rows += [$r]) end) end) | .rows) as $w
  | { latest_loop: ([$w[] | select(.kind == "Review" or .kind == "Update")][0]
        | if . == null then null else {kind, title, closing: closing} end),
      update_count: [.[] | select(.kind == "Update")] | length,
      updates: [.[] | select(.kind == "Update") | {title, summary}],
      details: [.[] | select(.title == "Details")][0] }' "$D/journal.json"
```

## Feedback override (step 6)

- **The feedback is the Note ids the message names, plus the latest Review when that Review is the latest loop note and is not closing** (it is unanswered and carries findings). Nothing else: there is no in-session paste.
- **Check each Note id before folding anything.** It must be a row of the item's journal, kind `Note`, author `Donnie` or `Donnie (P)` (his phone author), and either sit after the item's first pass event or be named on an entry event's `Feedback already present:` line. Anything but `ok` → refuse, file nothing.

  ```bash
  for NOTE_ID in $NOTE_IDS; do
      jq -r --arg id "$NOTE_ID" '
        def donnie_note: (.kind == "Note" and (.author == "Donnie" or .author == "Donnie (P)"));
        def pass_event: (.title == "→ 20 Planning") or (.title | startswith("→ 20 Planning (pass "));
        [ .[] | select(pass_event) | (.description // "") | scan("(?m)^Feedback already present: ([0-9a-fA-F-]{36})") | .[0] ] as $named
        | ([ to_entries[] | select(.value | pass_event) | .key ] | max) as $first_pass
        | ([ to_entries[] | select(.value.id == $id) | .key ] | first) as $i
        | if $i == null then "refuse: no note with that id on the item"
          elif (.[$i] | donnie_note | not) then "refuse: not a Donnie Note"
          elif (($first_pass == null) or ($i < $first_pass) or ($named | index($id) != null)) then "ok"
          else "refuse: context (before the first pass event and not named on it)" end' "$D/journal.json"
  done
  ```

- **A closing Review contributes no findings.** With one as the latest loop note — his Note on a closed loop, sent from the phone — the feedback is the Notes alone: fold them and file the disposition, and do not refuse for the closed review. `nothing substantive` is a stop line, not a finding, and what a closing Review may still hold is `[taste]`, which is folded only on his explicit instruction.
- **The base skill's two stops apply only when the message names no Note**: "latest loop note is an `Update`" and "the findings close with `nothing substantive`". With Notes named, neither applies — a Note he wrote on an item just sent back to planning is folded alone, though the new window holds no live Review.
- **The backstop's answer is yes.** When every finding is already reflected in the current plan text — the create step honoured a Note while drafting, or a fold landed without its disposition — take the path the base skill keeps for Donnie's yes: skip 8a, and file the disposition under 8b describing the landed changes as accepted, with its `Folded:` lines. Nobody can answer the offer, and a refusal would hand the same Note to every later wake until the item stalled; without a `Folded:` line the Note is never answered. Cite where the plan already carries each one.

## Fold override (step 7)

- **How a Note is judged.** A direction about what the item should be — scope, product, what the plan should say — is folded as stated and recorded `accepted: Donnie's direction`. A factual claim is verified like any finding: true → accept and fix the plan; contradicted by the code → reject with the evidence and flag it for him. Anything unclear is flagged, never guessed.
- **A Note is never dropped.** Every Note the message names gets exactly one disposition, as every finding does.

## Write override (step 8)

- **8a runs as written** — the plan row first, and only when something was accepted. A failed plan update is a refusal, not a stop-and-report: write no note and end `RESULT: refused plan update failed`.
- **8b's title and summary run as written** (the counter from the full set). **The description opens with a `Responds to:` line**, then one `Folded:` line per Note, then the disposition list:

  ```
  Responds to: Review findings — M and Donnie's Notes: "<title>", "<title>"
  Folded: <note id> — "<title>"
  Folded: <note id> — "<title>"

  Disposition list:
  - accepted: <finding or Note> → <what changed>
  - rejected: <finding or Note> → <one-line reason>
  - flagged: <finding or Note> → <why it needs Donnie>
  ```

  With Notes alone the thread line is `Responds to: Donnie's Notes: "<title>", "<title>"`; with a Review alone, the base skill's `Responds to: Review findings — M`. Spell each `Folded:` line exactly `Folded: <note id> — "<title>"` with the Note's id and title as the journal holds them: the driver and the next review read those lines to know the Notes are answered, and a Note without one stays un-folded and is handed to the next update. A no-change run (everything rejected or flagged) skips the plan write and still files its disposition, with its `Folded:` lines. So does a run whose findings were already in the plan: the disposition is the artifact either way.

## Step 9 as written; the end

Base step 9 (contributors, verification, report) runs as written. **End with a short report** whose last line is `RESULT: ok <note id>`, or `RESULT: refused <reason>`. The run's last shell command removes the scratch directory: `rm -rf "$D"`.
