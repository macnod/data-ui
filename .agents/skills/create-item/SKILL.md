---
description: "Create a new item in the production Data UI Backlog app (backlog.demo.data-ui.com) over its REST API, as the invoking agent's own machine account, with queue-slot positioning and a Created journal event. When the distilled description would exceed ~300 words, files the overflow as a birth 'Details' note (kind Note) linked to the item and leaves the item description a summary of it. Ask for the position when the invocation carries no positioning parameter, and confirm the mvp tag unless the invocation passes mvp. Use when Donnie asks to file, add, or create a backlog item ('file that as a backlog item', 'add an item for X', '/create-item [existing item title] [mvp]'). Project-scoped to data-ui; works from any harness (Emacs gptel, OpenCode) on evo-x2."
name: create-item
---

# Skill: create-item

Create one `:items` row in the production Data UI Backlog app from session context, via REST, attributed to the invoking agent. Also stamps the item's first journal event ("Created"). When the drafted description would exceed ~300 words, additionally files a birth "Details" note (kind Note) carrying the full context verbatim, leaving the item description a summary of it. New items are app rows; the org backlog files were deleted at the November 2026 cutover (git history keeps them).

## When to Use

- Donnie asks to file / add / create a new backlog item — a bug, capability gap, chore, or question for the backlog.
- **Not** for: notes on existing items (create-note), plans, state changes, or tag/author creation (other skills in this family; ask before improvising them). One exception rides this skill: the birth "Details" note filed on its own new item when the description overflows (step 2b) — that is not a create-note call.

## Instructions

### 1. Access

All API calls go through the `backlog` wrapper — it resolves your identity, logs in your machine account, and attaches the Bearer token itself, failing loudly with its own message on unresolved identity or failed login; treat either as stop-and-ask-Donnie (never file under another agent's identity). Identity flags: `--name <agent stem>` (Emacs/gptel agents) or `--provider P --model M` (OpenCode). Verb reference and app gotchas live in the `backlog-api` skill; output is the raw JSON envelope — pipe through `jq`.

### 2. Draft the row from session context

- **title** — short noun phrase naming the ask, ≤ 120 chars, unique. Spec detail belongs in the description, not the title.
- **description** — markdown distilling the ask and its context from the conversation. Always substantive; never blank. Draft the full text first ($DRAFT) and apply the size check: over ~300 words, $DRAFT does not go in the description field — split it (step 2b) and write $DESC as a summary of the note. At or under ~300 words, $DESC is simply $DRAFT.
- **status** — display name (not uuid). Default `10 Open` unless Donnie says otherwise. States: 10 Open, 20 Planning, 30 Ready, 40 Implementing, 50 Code Complete, 60 Done.
- **tags** — existing tag names only (`:join-items-exist` rejects unknown names; fetch the palette with `list type=tags`). If the natural tag doesn't exist, leave it off and say so — creating tags is out of scope here. Pick the natural tags yourself; the only tag that needs Donnie's say-so is `mvp` — see the mvp parameter below.
- **contributors** — default `["Donnie", "<your author>"]` unless the request says otherwise.
- **target-date** — only when Donnie named a deadline.
- **queue-slot** — computed below; always sent explicitly (blank = NULL = sorts last, invisible to "next item").

**Title check, first.** Before any drafting or slot math, confirm the title is free — one lookup with the title `in` row (the `:eq`-bug-safe shape):

```bash
F=$(jq -nc --arg t "$TITLE" '[["items","title","in",[$t]]]')
$B --name rose list type=items filters="$F" limit=1 \
  | jq -c '.result.records[0] | {id, title, status}'
```

A record → the title is taken: stop and tell Donnie which row holds it. A title exists once, forever, and `/api/insert` does not say so politely — a re-filed title with a new description is rejected with the identity 500 (step 4), never answered with `inserted:false`.

### 2b. Split an oversized description

When the full description draft ($DRAFT) exceeds ~300 words (≈ 2000 characters, ballpark — count words), the description field does not carry it:

```bash
wc -w <<<"$DRAFT"   # over 300 → split (this step)
```

The split produces three pieces:

- **Item description ($DESC)** — written fresh: two to four sentences carrying the ask's substance. No pointer to the note — the journal's child region under the item's fields already surfaces it, so the summary stands alone.
- **Details note body** — $DRAFT, verbatim. No trimming, however long: note descriptions are not sortable and carry no index, so any length is fine, and this note is the item's details layer, not a standalone journal note. The report carries the word count.
- **Details note summary ($NOTE_SUMMARY)** — a one-to-three-sentence gist: the note's search surface (note search matches titles and summaries, never descriptions). Hard cap 1000 chars.

The split is automatic — no ask, no parameter (an explicit in-session instruction from Donnie to keep everything in the description overrides it; note the size in the report). Write order stays sequential: item (holding the summary description), Created event, then the Details note (step 5b).

### 3. Compute the queue slot

Queue discipline: `:queue-slot` integer, smaller = earlier, gaps of 100 from 1000. Slot math is **not** hand-rolled: the `backlog-slot` script computes every positioning word against the live queue — one server-side query per question (the server caps `limit` at 200, so "pull everything and sort locally" silently truncates; pagination bugs live here, and the script is the cure).

```bash
S=~/r/elisp/ai/agents/backlog-slot

$S --name rose bottom                 # append: highest slot + 100
$S --name rose top                    # before the first non-done item
$S --name rose before "<item title>"  # before that item (title or slot number)
$S --name rose after "<item title>"   # after that item
```

Line 1 of stdout is the bare slot; the `prev` / `next` lines are the would-be neighbors (quote them in the report). Identity flags (`--name` / `--provider` / `--model`) pass through; exit 1 with a stderr message means the anchor was not found — tell Donnie, never guess.

**No positioning argument → ask.** Never silently append: ask Donnie where the item should land (top / bottom / before-or-after which item) and only then run the matching script call. `bottom` runs only on an explicit "append" / "at the end" / "last".

Edge cases the script owns: tie (no room between neighbors — the anchor's slot is reused and a warning prints; **flag the tie in your report**), anchor with a null slot, empty queue (the seed slot 1000), and the "not done" filter shape (the target-keyed states `:in` row — see the `:eq` filter bug note below).

**The `:eq` filter bug**: never filter by a same-type `:eq` row on a reference field (e.g. `["items","status","eq","10 Open"]`) — it 500s or silently matches zero. Use only own-column `lt`/`gte`/`gt`, title `in`, or target-keyed `:in` rows — backlog-api has the detail, and `backlog-slot top` already works around it internally.

### 4. Insert the item

Roles are named on every insert — the API pre-selects nothing. **New items are private by default:** `["backlog-agents", "contributors"]` — no `"public"`. Going public is a deliberate act that follows the publishing review (the Public Backlog showcase item's journal holds the process); an item Donnie wants shown gains `"public"` on its roles then, via `/api/update`. Reference fields submit **display names** (`status: "10 Open"`), list fields submit arrays of names.

```bash
DATA=$(jq -nc --arg title "$TITLE" --arg desc "$DESC" \
  --arg status "10 Open" --argjson tags "$TAGS_JSON" \
  --argjson contribs "$CONTRIBS_JSON" --argjson slot "$SLOT" \
  '{title:$title, description:$desc, status:$status,
    tags:$tags, contributors:$contribs, "queue-slot":$slot}')
$B --name rose insert type=items data="$DATA" \
    roles='["backlog-agents","contributors"]' \
  | jq -c 'if .status == "success" then .result else . end'
# => {"id":"<uuid>","inserted":true}
```

**`inserted` must be `true`.** A duplicate title does not answer `inserted:false` here — that reply needs a byte-identical payload, and a freshly drafted item never is. It answers the **identity 500**: `status: "fail"`, `Database error 23505: duplicate key value violates unique constraint`, naming the items `…_identity` unique index. That is by design (a differing payload stays a loud error, never a silent dedup — the sty-unique-index doctrine): nothing was created, and the response names no id. Run the step 2 title lookup, then stop and tell Donnie which row already holds the title.

### 5. Stamp the Created event

Every item's journal starts with a Created event (the seed pattern). Sequential insert, after the item exists (the event's `item` reference resolves by title):

```bash
NOW=$(date -u +%Y-%m-%dT%H:%M:%S)
DATA=$(jq -nc --arg item "$TITLE" --arg author "Rose" --arg date "$NOW" \
  '{item:$item, kind:"Event", title:"Created",
    author:$author, date:$date}')
$B --name rose insert type=notes data="$DATA" \
    roles='["backlog-agents","contributors"]' \
  | jq -c 'if .status == "success" then .result else . end'
```

### 5b. Insert the Details note (overflow path only)

Only when step 2b split the description. Kind is `Note` (the note-kinds palette is Event / Note / Review / Update — the same palette step 3 of create-note verifies live; Review and Update are the plan-loop skills'). `NOW` comes from step 5. The note lands in the item's journal — the child region under the item's view-form — through its `item` reference.

```bash
DATA=$(jq -nc --arg item "$TITLE" --arg author "Rose" --arg date "$NOW" \
  --arg summary "$NOTE_SUMMARY" --arg desc "$DRAFT" \
  '{title:"Details", item:$item, kind:"Note",
    author:$author, date:$date,
    summary:$summary, description:$desc}')
$B --name rose insert type=notes data="$DATA" \
    roles='["backlog-agents","contributors"]' \
  | jq -c 'if .status == "success" then .result else . end'
# => {"id":"<uuid>","inserted":true}
```

**`inserted` must be `true`.** Anything else — the identity 500, or `inserted:false` — would mean a note titled "Details" already exists on the item, which is impossible on a fresh one (its only journal row is the Created event): treat it as an anomaly — stop, find the row with the step 2 title lookup applied to `type=notes`, and tell Donnie.

### 6. Verify and report

Read the rows back with the `item` verb. Pass no `form` argument: record `roles` ride `/api/item` in its default `update-form` alone — `view-form` and `list` carry none by design, so a `null` from either says nothing. The command:

```bash
$B --name rose item type=items id=$ITEM_ID \
  | jq '.result.record | {title, status, "queue-slot", tags,
      contributors, roles, "public-url"}'
```

Check: `public-url` is null (the app attaches the key only to rows a guest can read, so a value means the item is public — report it); `roles` contains backlog-agents and contributors but **not** public (new items are private by default — admin and your own exclusive role are hidden from your view, which is expected); slot/status/tags/contributors match what you submitted. Verify the event the same way (`type=notes`): title, kind, author, and date match what you submitted. When the overflow path ran, verify the Details note the same way: every field matches what you submitted (title Details, kind Note, your summary, the full body).

Report to Donnie: the title, the slot with its neighbors (the items before and after), a hash link to the item (`https://backlog.demo.data-ui.com/#/app?type=items&id=<uuid>` — a new item is private and has no `public-url`), and confirmation of the Created event. When the overflow path ran, also report that the description was filed as a summary with the full details in the Details note — give the body's word count. If anything failed mid-way, say exactly what landed and what didn't (no transactions — the item insert stands even if the event or Details-note insert fails).

## Inputs

- **Item content** (required) — from session context: the ask, its context, tags, deadline if any.
- **Oversized description** — no parameter: the step 2b split fires automatically whenever the drafted description exceeds ~300 words. Donnie never has to ask for it, and an explicit in-session instruction to keep everything in the description overrides it (note the size in the report).
- **Positioning argument** (optional) — an existing item's title or queue-slot number; the new item lands immediately before it (`backlog-slot before <X>`). A prose "after X" runs `backlog-slot after <X>`; "top" and "bottom" / "at the end" run their verbs. When omitted, ask Donnie where the item should land before filing — never default to appending.
- **mvp parameter** (optional) — the literal word `mvp`, independent of the positioning argument. When present, the item carries the `mvp` tag. When absent, ask Donnie whether it should carry `mvp` before inserting (a forgotten mvp tag means a later update, not a guess). If the positioning question is also pending, ask both in one message.

## Notes

- Agents **create** and **update** but never **delete** (role spelling omits it); this skill only inserts.
- **Duplicates are the identity 500, not `inserted:false`.** `/api/insert` answers `inserted:false` only for a byte-identical payload; the same title with any other content is a loud error by design (the sty-unique-index doctrine), and it names no id — hence the read-first title check in step 2. The insert lines print the whole error envelope on failure (`jq -c 'if .status == "success" then .result else . end'`); a bare `jq '.result'` would reduce the 500 to `null`.
- **Child items.** When Donnie files an item as a child of another (an umbrella item such as "Blog project"), the child's description carries a marker line on its own, at the bottom: `Parent: [<parent title>](https://backlog.demo.data-ui.com/#/app?type=items&id=<parent uuid>)` — spelled exactly `Parent:`, then the parent's exact title as a markdown link to it (a hash link, not the public URL — decided 2026-12-02; look the parent's id up before writing the line). implement-plan and change-item-state read that line — the title inside the brackets — to stamp a `Land: <child title>` tally note on the parent when the child reaches code complete; without the marker, the parent gets no note. Then add the child to the parent's dependency list, as a markdown link to the child in the same hash form.
- Insert order is sequential (item, then Created event, then the overflow Details note) — never parallel writes.
- The birth "Details" note is this skill's overflow valve, not a create-note call: fixed title, kind Note, and a verbatim body of any length — note descriptions are not sortable and carry no index, so nothing needs trimming (create-note's compactness craft governs standalone notes; the report carries the word count).
- JSON wire keys are hyphenated (`queue-slot`) — the `data=` payloads carry them; the server upper-cases and keywordizes them.
- The next-item rule (not needed here, but context): "next" = lowest queue-slot among non-"60 Done" items.
