---
description: "Change an item's status in the production Data UI Backlog app (backlog.demo.data-ui.com) over its REST API, as the invoking agent's own machine account. Every transition stamps a '→ <status>' journal Event (author = the agent, date = now); flipping an item into 40 Implementing or beyond adds the agent to its contributors if absent; a child item (a `Parent: <title>` line in its description) reaching 50 Code Complete or 60 Done also gets a `Land: <child title>` tally note on its parent. Refuses no-op flips (item already in the requested state). Use when Donnie asks to change, set, flip, advance, or reopen an item's state — mark done, mark ready, start implementing, code complete ('mark X done', 'X is ready now', 'start implementing X', '/change-item-state <item title> <state>'). Project-scoped to data-ui; works from any harness (Emacs gptel, OpenCode) on evo-x2."
name: change-item-state
---

# Skill: change-item-state

Change one `:items` row's status in the production Data UI Backlog app, via REST, attributed to the invoking agent. Every transition stamps a journal Event (`→ <state>`); flips into 40 Implementing or beyond add the agent to the item's contributors. Item state lives in the app; the org backlog files were deleted at the November 2026 cutover (git history keeps them).

## When to Use

- Donnie asks to change / set / flip / advance / reopen an item's state — mark something done, mark ready, start implementing, code complete, reopen a done item.
- **Not** for: creating items (create-item), filing notes or plans, or edits to other fields (description, tags, target-date, queue-slot) — later skills in this family; ask before improvising them.

## Instructions

### 1. Access

All API calls go through the `backlog` wrapper — it resolves your identity, logs in your machine account, and attaches the Bearer token itself, failing loudly with its own message on unresolved identity or failed login; treat either as stop-and-ask-Donnie (never act under another agent's identity). Identity flags: `--name <agent stem>` (Emacs/gptel agents) or `--provider P --model M` (OpenCode). Verb reference and app gotchas live in the `backlog-api` skill; output is the raw JSON envelope — pipe through `jq`.

### 2. Find the item and its current state

Items are addressed by exact title (the unique identity column; the title `in` filter is `:eq`-bug-safe). No match → tell Donnie and ask; never guess or fuzzy-match.

```bash
B=~/r/elisp/ai/agents/backlog
F=$(jq -nc --arg t "$TITLE" '[["items","title","in",[$t]]]')
$B --name rose list type=items filters="$F" limit=1 \
  | jq '.result.records[0] | {id, title, status, contributors}'
```

Take `id` (the uuid — the update targets it directly), `status` (current display name), and `contributors` (needed for the 40+ rule).

### 3. Resolve the target state

Fetch the palette and match the requested state exactly:

```bash
$B --name rose list type=states | jq -c '.result.records[].name'
# => "10 Open" "20 Planning" "30 Ready" "40 Implementing" "50 Code Complete" "60 Done"
```

Natural-language mapping: done / finished / shipped → `60 Done`; implementing / in progress / started / working on → `40 Implementing`; ready → `30 Ready`; planning → `20 Planning`; open / reopened → `10 Open`; code complete → `50 Code Complete`. Ambiguous or unmatched → ask Donnie; never pick a close name.

**Refuse no-ops:** requested state == current state → stop and report the current state (no update, no event).

Transitions are otherwise free-form — forward, backward, skips — no lifecycle enforcement lives here; the semantic discipline (e.g. flip to 40 Implementing only when implementation actually begins) is AGENT.md's job. The report always shows old → new so regressions stay visible.

### 4. Update the item

The update verb takes partial `data` (omitted fields are left unchanged); **omit `roles`** — the record keeps them. Never send `updated-at` / `created-at` (both read-only; the DB trigger re-stamps `updated-at` on every update). `status` submits as the display name.

**Contributors rule:** when the new state is `40 Implementing`, `50 Code Complete`, or `60 Done` and your author is not already in `contributors`, send the full list with yourself appended — the list then reflects who actually worked the item. Otherwise send status only.

```bash
# status only
DATA=$(jq -nc --arg s "$STATE" '{status:$s}')

# status + contributors (40+ and you're absent)
DATA=$(jq -nc --arg s "$STATE" --arg a "Rose" --argjson e "$CONTRIBS" \
        '{status:$s, contributors:(($e // []) + [$a])}')

$B --name rose update type=items filters=$ITEM_ID data="$DATA" | jq .
# => {"status":"success","result":"<uuid>"} — result must equal $ITEM_ID
```

A non-success response (HTTP 4xx/5xx with a JSON error body) → report the error verbatim to Donnie and stop.

### 5. Stamp the transition event

Every transition lands a journal Event, matching the seed pattern: kind `Event`, author = you, date = now, no summary/description. The event's `item` reference resolves by title, so the item must already exist (it does — step 4 ran first). Notes identity is `(:title :item)`, so an item that enters a state again cannot reuse its first title: the title follows the pass rule (backlog-api → *Transition events and passes*) — the first entry into a state is `→ <state>`, and every later entry is `→ <state> (pass N)`. **Read the journal before stamping**: the read counts the entries already on the item, and the count decides the title.

```bash
JF=$(jq -nc --arg t "$TITLE" '[["items","title","in",[$t]]]')
PASSES=$($B --name rose list type=notes filters="$JF" limit=200 \
  | jq --arg base "→ $STATE" '[.result.records[] | select(.title == $base
      or (.title | startswith($base + " (pass ")))] | length')
# => 0: the item never held this state — the event is "→ $STATE"
#    1: a re-entry — the event is "→ $STATE (pass 2)"; 2 → (pass 3); and so on
EVENT_TITLE=$(jq -rn --arg base "→ $STATE" --argjson n "$PASSES" \
  'if $n == 0 then $base else $base + " (pass " + (($n + 1)|tostring) + ")" end')

NOW=$(date -u +%Y-%m-%dT%H:%M:%S)
DATA=$(jq -nc --arg title "$EVENT_TITLE" --arg item "$TITLE" \
  --arg author "Rose" --arg date "$NOW" \
  '{title:$title, item:$item, kind:"Event",
    author:$author, date:$date}')
$B --name rose insert type=notes data="$DATA" \
    roles='["backlog-agents","contributors"]' \
  | jq -c 'if .status == "success" then .result else . end'
# => {"id":"<uuid>","inserted":true} — keep the id as $EVENT_ID
```

A re-entry stamps a new row and leaves the first event untouched — never retitle or reword it. The status update stands; the report names the pass stamped (for example `→ 20 Planning (pass 2)`), and step 6's read-back shows its date.

A duplicate on that insert — the **identity 500**: `status: "fail"`, `Database error 23505`, naming the `ix_rt_notes_identity` constraint — means the read missed a standing event with that title (a journal past the 200-row window, or a concurrent flip). `/api/insert` answers `inserted:false` only for a byte-identical payload, and a dated event never is: a differing payload is a loud error by design (the sty-unique-index doctrine). Nothing was written — re-run the read, take the standing row with that title as `$EVENT_ID`, and report its date; never retitle, reword, or retry.

### 5b. Note the parent, when the item is a child

Runs only when the new state is `50 Code Complete` or `60 Done`. A **child item** carries a marker line in its description: `Parent: <item title>` — spelled exactly `Parent:`, the line starting with it (an optional list bullet before it is tolerated). The title is written as a markdown link to the parent, `Parent: [<item title>](<url>)` (decided 2026-12-02), and is the text inside the brackets; a plain-text title still reads — either way it must be the parent's exact title. The last `sed` strips the link. Each child that reaches either state adds one tally note to its parent's journal, so an umbrella item (for example "Blog project") can be closed once every child in its dependency list has landed. This covers a child Donnie implements and closes by hand; implement-plan stamps the same note at 50. The note is stamped **once per child**: this step reads the parent's journal first and inserts only when the note is absent, so a child arriving here at 60 with the note already standing never attempts a second insert. Nothing here touches the parent's state.

Detect the marker and resolve the parent by exact title (the title `in` filter is `:eq`-bug-safe). `/api/list` omits `description`, so the item is read back here:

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

No record → **stop and report**: the marker names no item (exact-title match; never guess or fuzzy-match). The status change and its event stand; say so.

Read the parent's journal once — the read is both the existence check and the report's tally count. The tally note's title is `Land: <child title>` — a note's identity is `(title, item)`, so the child's title keeps one note per child per parent:

```bash
PARENT_NOTES=$($B --name rose list type=notes filters="$PF" limit=200)
LAND_NOTE_ID=$(jq -r --arg t "Land: $TITLE" \
  '.result.records[] | select(.title == $t) | .id' <<<"$PARENT_NOTES")

# the parent's tally, for the report — before this flip's stamp
jq -c '[.result.records[] | select(.title | startswith("Land: "))]
    | {landed: length, children: map(.title[6:])}' <<<"$PARENT_NOTES"
```

`$LAND_NOTE_ID` non-empty → this child's tally note already stands on the parent (implement-plan stamped it at 50, or an earlier flip did): **do not insert**. The journal keeps the first stamp — never retitle or reword it; its date goes in the step 6 report. Skip the insert and go to step 6.

Empty → stamp the tally note:

```bash
NOW=$(date -u +%Y-%m-%dT%H:%M:%S)
# the child's link is a hash link, never the public URL (decided 2026-12-02):
# a public page depends on a live guest-read check and 404s once that is
# revoked; the hash link needs only the item to exist
LINK="https://backlog.demo.data-ui.com/#/app?type=items&id=$ITEM_ID"
SUMMARY="$TITLE reached $STATE on $NOW, flipped by Rose"
DESC="A child of this item: its description carries the marker."
DESC="$DESC $SUMMARY. The child: $LINK"
DATA=$(jq -nc --arg title "Land: $TITLE" --arg item "$PARENT_TITLE" \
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

A duplicate on that insert — the **identity 500** (step 5) — means the read missed a standing note: another agent stamped it between the read and the insert, or the parent's journal runs past the 200-row window. Nothing was written. The status change stands and the journal keeps that first stamp: re-run the read, take the standing note's id as `$LAND_NOTE_ID`, and report its date; never retitle, reword, or retry.

Donnie flips the parent to `60 Done` when every child in its dependency list appears there.

### 6. Verify and report

Read both rows back (record `roles` ride `/api/item`, not `/api/list`):

```bash
$B --name rose item type=items id=$ITEM_ID \
  | jq '.result.record | {title, status, contributors, "updated-at", "public-url"}'

$B --name rose item type=notes id=$EVENT_ID \
  | jq '.result.record | {title, item, kind, author, date}'

# the tally note — only when step 5b ran
[ -n "$LAND_NOTE_ID" ] && $B --name rose item type=notes id=$LAND_NOTE_ID \
  | jq -c '.result.record | {title, item, kind, author, date}'
```

Check: item `status` is the new state; `updated-at` bumped; contributors include you when the 40+ rule fired; the event's title/author/date are right; when step 5b ran, the tally note names the parent.

Report to Donnie: the item title, **old → new** status, the contributors addition (if any), the event referenced by title (on a re-entry, the pass stamped — `→ <state> (pass N)`); when the item is a child, the parent's tally (`Land: <item>` on the parent — an earlier stamp's date when the note already stood — and how many Land notes the parent holds); and a link to the item (its `public-url` when the row is public, otherwise the hash link `https://backlog.demo.data-ui.com/#/app?type=items&id=<uuid>`). No transactions — if the event insert failed, the status change stands; if step 5b's parent lookup or note insert failed, the status change and the event stand; say exactly what landed and what didn't.

## Inputs

- **Item title** (required) — the exact title of the item to flip.
- **Target state** (required) — a state display name or its natural-language equivalent; resolved against the live palette.

## Notes

- Sequential writes: update, then event, then the tally note when the item is a child — never parallel.
- The update verb's response has no `inserted` flag. On inserts a duplicate never answers `inserted:false` for a freshly drafted payload — it is the identity 500 (step 5) — so the event and the `Land:` tally note both read the journal first instead of relying on that reply.
- Every insert line prints `.result` on success and the whole error envelope on failure (`jq -c 'if .status == "success" then .result else . end'`); a bare `jq '.result'` would reduce the identity 500 to `null`.
- The only filter issued here is the items title `in` lookup — never `["notes","item","eq",...]` (same-type `:eq` on a reference field 500s; backlog-api has the detail). Item targeting uses the bare uuid.
- Errors from the update and insert verbs render as HTTP 4xx/5xx plus a JSON error body — report verbatim, no blind retries. The identity 500 on a journal insert is the one error handled in-flow (steps 5 and 5b).
- Context: "next" item = lowest queue-slot among non-`60 Done` items — flipping something into `60 Done` changes what is next.
