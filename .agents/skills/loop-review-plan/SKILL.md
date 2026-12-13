---
description: "The planning driver's unattended review step (~/r/backlog-driver, launched by `driver wake`; the driver is the only caller — never load it by hand, load review-plan instead). For the canonical plan (kind Simple or Synthesized) of a backlog item of the production Data UI Backlog app (backlog.demo.data-ui.com) at 20 Planning: load review-plan and run it exactly, with the overrides below — the inputs come from the driver's message, the journal is read whole and the current pass is its window, Donnie's un-folded Notes are part of the ask, the first review after a fold is fresh, identity is AI_AGENT's, ground truth is the data-ui checkout of the current directory, and wherever the base skill would stop and ask Donnie it refuses and files nothing. Files one Review-kind journal note titled 'Review findings — N', counted over every pass. Success ends 'RESULT: ok <note id>', a refusal ends 'RESULT: refused <reason>'; the driver judges by the journal, never by that line."
name: loop-review-plan
---

# Skill: loop-review-plan

The driver's review step, run unattended: one headless `opencode run` that `driver wake` launches as the config's `reviewer`, in the item's clone, with nobody at the keyboard. It is a delta over `review-plan`, never a second copy of it: the base skill keeps the tagged findings, the stop rule, the payload shapes and the identity-500 handling, and this file carries only what running unattended changes. `review-plan` itself is unchanged for interactive use.

**Load `review-plan` and follow it, with these overrides.**

## Overrides common to the planning loop skills

- **Inputs come from the message, not from Donnie.** The driver's message names the item title and the pass number. There is no in-session direction and nobody to ask.
- **Identity is `AI_AGENT`'s.** `AI_AGENT` names the agent the driver launched this run as. Every wrapper call is `backlog --name "$AI_AGENT" …` — never the base skill's example `--name rose`, and never `--provider`/`--model` (whoami checks `--name` before `$AI_AGENT`, so a copied example files as Rose). The `author` in every payload, and the contributor the skill ensures, are the resolved agent's: its `whoami --name "$AI_AGENT"` line prints the `author`. `AI_AGENT` unset, empty, or naming no registered agent → refuse.
- **Never ask.** Where the base skill says stop and ask Donnie — no canonical plan, an identity 500, a palette gap — refuse: file nothing, write nothing, and end with `RESULT: refused <reason>`. Success ends `RESULT: ok <row id>`. The driver judges by the journal, never by this line; a refusal costs one attempt, like any failure.
- **No status change and no event.** The item's status is never changed and no `→ <state>` event is stamped; pass events belong to the driver.
- **Ground truth is the data-ui checkout of the current directory** — the item's clone, where the run starts — not `~/common-lisp/data-ui`. This replaces the ground-truth sentence under the base skill's heading *6. Review the plan*; consult the area docs the clone carries (`AGENT.md` names them) when judging the code.
- **Evaluating in a Lisp image goes through `~/r/backlog-driver/data-ui-eval` and nothing else.** The item's app is the driver's to start — it asked for it from this clone before this run began, on ports of its own: start no image and no database, and never use `eval-in-data-ui`, `emacsclient`, `emacs-instances` or Slime — they reach Donnie's Emacs and the development image. The app may still be coming up, because the wake does not wait for it: before the first call, poll `scripts/data-ui item status` every ten seconds until it exits 0, and give up after ten minutes — go on without the image and say so in the final report. Then, from the clone, `~/r/backlog-driver/data-ui-eval '<form>'` (or `-`, to read the form from stdin, which spares the shell its quoting) prints one JSON object — `output`, `values`, `error`, the three strings `eval-in-data-ui` returns — and exits 0 when `error` is null. It evaluates only in an image that loaded the checkout it is run in, and never on ports 4010 or 4011. One form a call; several go in one `(progn …)`. Never run a test suite through it: the helpers reset the database the app runs on. `scripts/data-ui tests` from the clone is the suite, on the item's own test database.

## Journal read override (step 4)

Replace step 4's `sort=date:desc limit=100` with the read below: `form=update-form` (descriptions come back in the list call, and the fold and closing checks read them), `sort=created-at:desc`, `limit=200`, paged by `offset` until a page comes back short — the whole journal, every page. The read must not stop once the newest pass event is in hand: on pass 2 that page holds pass 2 only, a missed review would make the counter file a title that already stands, and the identity 500 on that insert would reach the driver as a failed attempt.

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

A failed page ends the read early — check `$OFF` against the journal before trusting a count from it. Three things come from that one read, and they need different amounts of it:

- **The window** is the rows after the newest pass event — a row titled `→ 20 Planning` or `→ 20 Planning (pass N)` — or the whole journal when there is none. `latest_loop`, the mode and the re-review's dispositions come from the window: every `Update` in the window newer than the window's newest `Review`, oldest first, which is base step 4's rule.
- **The Donnie Notes that may be feedback** are kind `Note`, author `Donnie` or `Donnie (P)` (his phone author), sitting after the first pass event — the oldest pass event, whoever wrote it — plus any Note an entry event names on a `Feedback already present:` line. Whether each is un-folded is decided by the `Folded:` lines: a Note is folded when an `Update` anywhere in the journal, whichever pass filed it, carries `Folded: <note id> — "<title>"`. A disposition that carries no such line was filed before the rule; for it the fallback is time (a Note older than the newest such disposition is folded). The skill does not read the driver's log, and with no pass event it has no such list.
- **The title counters** (`Review findings — N`, `Update disposition — N`) count the kind over the full set, every pass: notes identity is `(:title :item)`, so a repeated title is the identity 500.

```bash
jq -c '
  def pass_event: (.title == "→ 20 Planning") or (.title | startswith("→ 20 Planning (pass "));
  def loop_note: (.kind == "Review" or .kind == "Update");
  def donnie_note: (.kind == "Note" and (.author == "Donnie" or .author == "Donnie (P)"));
  def closing: ((.summary // "") | ascii_downcase | startswith("nothing substantive"))
            and ((.description // "") | sub("\n$"; "") | split("\n") | last == "nothing substantive");
  (reduce .[] as $r ({rows: [], cut: false}
      ; if .cut then . else (if ($r | pass_event) then (.cut = true) else (.rows += [$r]) end) end) | .rows) as $w
  | ([$w[] | select(loop_note)]) as $loop
  | ([$loop | to_entries[] | select(.value.kind == "Review") | .key] | min) as $last
  | [ .[] | select(.kind == "Update") | (.description // "") | scan("(?m)^Folded: ([0-9a-fA-F-]{36})") | .[0] ] as $folded
  | [ .[] | select(pass_event) | (.description // "") | scan("(?m)^Feedback already present: ([0-9a-fA-F-]{36})") | .[0] ] as $named
  | ([ to_entries[] | select(.value | pass_event) | .key ] | max) as $first_pass
  | ([ to_entries[] | select(.value.kind == "Update") | select((.value.description // "") | test("(?m)^Folded: ") | not) | .key ] | min) as $ruleless
  | { window: [$w[] | {kind, title}],
      latest_loop: ($loop[0] | if . == null then null else {kind, title, closing: closing} end),
      dispositions: [ $loop | to_entries[] | select(.value.kind == "Update" and ($last == null or .key < $last))
                       | {title: .value.title, folded: [(.value.description // "") | scan("(?m)^Folded: ([0-9a-fA-F-]{36})") | .[0]]} ] | reverse,
      review_count: [ .[] | select(.kind == "Review") ] | length,
      reviews_anywhere: any(.[]; .kind == "Review"),
      donnie_unfolded: [ to_entries[] | select(.value | donnie_note)
          | select(($first_pass == null) or (.key < $first_pass) or (.value.id as $id | $named | index($id) != null))
          | select(.value.id as $id | ($folded | index($id)) == null)
          | select(($ruleless == null) or (.key < $ruleless))
          | .value | {id, title, author} ],
      details: [ .[] | select(.title == "Details") ][0] }' "$D/journal.json" | tee "$D/facts.json"
```

`dispositions` is newest first as the window is, so read it oldest first; base step 4's "fetch the next pages until the newest `Review` is in hand" is already satisfied, and the disposition and Note descriptions are in `$D/journal.json` — no per-note `item` fetch is needed.

## Overrides for this skill

- **Mode — base step 4's rule, with one override.** `latest_loop` in the window is an `Update` → **re-review**; a `Review`, or none → **fresh review**. The override: **when the journal holds no `Review` in any pass (`reviews_anywhere` is false), the run is a fresh review whatever the latest loop note is.** It keeps the base skill's fresh-review list under *6. Review the plan* — every factual claim, internal consistency and gaps, over the whole plan — and it also checks each disposition in the window and each Note those dispositions folded, as a re-review would. Without this rule a fold that ran before any review leaves an `Update` as the latest loop note, the base skill makes the run a re-review of the fold alone, and the loop can close on a plan nobody has read end to end.
- **The thread line and the summary.** A fresh review with no disposition in the window: `Fresh review of Plan: <title>`. A fresh review that also checks dispositions: `Fresh review of Plan: <title> — also Update disposition — M`, or `— M through — N` for several, oldest first. A re-review: the base skill's `Re-review of Update disposition — M`, or `— M through — N`. The summary names the mode and the range the same way, with the round and the counts.
- **Donnie's Notes are part of the ask, whichever pass they sit in.** `donnie_unfolded` — his Notes that count and are not yet folded — are feedback the plan has not answered: check each against the plan as you would a finding; a direction the plan does not yet follow is one. For each disposition in `dispositions`, check that every Note on its `folded` list was honored: a direction folded as stated is accepted, and a factual claim of his that the disposition rejected is re-verified against the code.
- **Closing needs both signals.** A review with nothing at `[error]`/`[improvement]` level ends its description with exactly `nothing substantive` (its own final line) **and** opens its summary with those words, as base step 7 says. The driver's closing test requires both; one without the other reads as a non-closing review, and the loop runs an update on it.
- **Base steps 5, 7, 8 and 9 run as written.** A `Review`-less note-kinds palette is a refusal, and so is an identity 500 on the insert (the counter or the journal moved: file nothing, never retitle).
- **End with a short report** whose last line is `RESULT: ok <note id>`, or `RESULT: refused <reason>`. The run's last shell command removes the scratch directory: `rm -rf "$D"`.
