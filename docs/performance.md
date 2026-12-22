# Hydration benchmark

Second Take v0.1, isolated `prd-second-take-dc` snapshot (2026-12-22, 528 content records), guest, evo-x2, Chrome 159.0.8154.107. The before measurements are from Donnie's isolated planning run on `d95fc97`; after measurements are from the item's app. Times in ms from click to usable content, not until the last image downloads. The first four timing columns use 8 GiB. The old ordinary process exhausted its heap on the first repeat, so only **before repeats** required full GC between loops. The new runs used no forced collections during navigation.

| Click | Before first | Before repeat median | After first | After repeat median | 2 GiB first | 2 GiB repeat median |
|---|---:|---:|---:|---:|---:|---:|
| Characters (20 of 30) | 18162.8 | 18396.2 | 114.2 | 80.5 | 114.2 | 80.8 |
| Barbra | 26193.6 | 25879.8 | 146.7 | 95.3 | 114.2 | 79.4 |
| Back | 13.6 | 15.6 | 15 | 15.4 | 14.9 | 14.0 |
| Story Days (2 of 2) | 30596.4 | 29979.3 | 97.5 | 47.2 | 130.3 | 63.6 |
| Day 01 | 24755 | 24264.1 | 64.9 | 63.7 | 64.1 | 64.1 |

The isolated Backlog Items reference took 146.4 / 213.2 / 15 ms on repeats. Both lists and details now beat it. Back paints retained rows; the 8 GiB median was 0.4 ms above the reference. Worst click: 179.5 ms over six loops at 8 GiB, 195.7 ms over 50 loops at 2 GiB. Neither trace reported errors. All 42 and 350 navigation API reads respectively missed cache. The first 8 GiB waterfall still shows Characters twice (65.6 ms then `name:asc` 79.5 ms), Barbra starting 63.9 ms into the second read (112.7 ms), Back refreshing Characters (74.7 ms), Story Days starting 48.8 ms into that refresh (75.3 ms then `label:asc` 33.0 ms), and Day 01 (46.8 ms). Separate list/item probes took 60.1/58.6 and 34.2/41.7 ms; Characters update-form limit 1 offset 0 took 49.7 ms vs 8698 ms before.

At 8 GiB (PID 291224), observed dynamic usage peaked at 536,797,264 bytes over 628 samples, with one collection and 208,051,600 bytes allocated. At 2 GiB (PID 295169 throughout), peak was 223,366,960 bytes over 2,396 samples, 1,144,836,144 allocated. Eleven after-GC readings ranged from 112,023,280 to 116,722,512 bytes. Even the largest post-GC reading plus a full observed inter-GC allocation interval (~108 MB) is far below 1.5 GiB. These are nominal 10 ms samples including launch and probes, not exact pre-GC maxima. Final Linux VmHWM readings were 627,324 and 265,476 KiB respectively, not heap sizes. The controlled baseline peaked at 5.72 GiB dynamic and allocated about 41.49 GiB per traversal.

## Fetch comparison

The planning comparison timed full fetch and Lisp reconstruction, not just PostgreSQL execution. The batched prototype and preaggregated arrays both passed value parity. Arrays did not win by 20% on **all** four sets (Barbra was slower), and neither page approached a second batched. Native batched cells avoid a second decoding contract. Byte figures below are the planning SQL text proxy `sum(octet_length(t::text))`, not wire or heap bytes.

| Set | Flat → segmented rows | Statements | Flat → batched bytes | Flat / batch / arrays ms | Implemented ms | Reordered cells |
|---|---:|---:|---:|---:|---:|---:|
| Characters | 65097 → 430 | 8 | 231594574 → 28954 | 18238 / 2.50 / 1.96 | 2 | 26 |
| Barbra | 43776 → 71 | 8 | 157380992 → 4943 | 8467 / 1.28 / 1.29 | 1 | 4 |
| Story Days | 132952 → 199 | 4 | 211422510 → 14605 | 12254 / 0.97 / 0.54 | 1 | 4 |
| Day 01 | 132392 → 170 | 4 | 210594626 → 12774 | 11906 / 0.96 / 0.52 | 1 | 2 |

Implemented counts and widths matched the prototype: Characters 20×5 plus 20, 208, 31, 27, 29, 26 two-column rows and 69×3 (365 links plus 45 empty arms); Story Days 2×6 plus 90×2, 36×2 and 71×3. Barbra's 38×4×4×4×18 and Day 01's 76×26×67 no longer cross. All six list/view/update plans selected segments. Once per set at 8 GiB after full GC, forced flat and segmented results matched on ordered roots, keys, scalars, nulls, value sets and whole caption pairs. The number of reordered cells can vary with the SQL plan. Timings are medians of 21 further segmented reads at millisecond clock resolution, including planning, collapse, caption pairing and restoring input order. The median-time Characters trial allocated 949,376 bytes vs 6,678,491,664 flat in planning.

## Reproduce

Use only a restored, isolated item app (see [CLI](cli.md)), with the heap selected before restart. Verify `(sb-ext:dynamic-space-size)` via `data-ui-eval`. Do not replay the legacy workload at small heaps. Use a fresh app process and browser each run; leave the cache enabled and don't look up targets first. Run from the clone root, with Chrome installed. Keep the private output directory, especially `ids.json`, out of git.

```sh
npm ci --prefix scripts/crowd
URL=$(scripts/data-ui item status | sed -n 's/^URL=//p')
PID=$(~/r/backlog-driver/data-ui-eval '(sb-unix:unix-getpid)' | jq -r .values)
OUT=$(mktemp -d)
HOME="$OUT" XDG_CONFIG_HOME="$OUT/config" XDG_CACHE_HOME="$OUT/cache" \
  node scripts/crowd/bench-hydration.mjs --base "$URL" --pid "$PID" \
  --out "$OUT" --start home --type characters --label Barbra \
  --second story-days --second-label 'Day 01' --drain --loops 6
```

Use `--loops 50` at 2 GiB. Check `trace.json` actions, HTTP waterfall, probes, problems and PID. In the measured image sample `sb-kernel:dynamic-usage` on a separate thread every 10 ms, record after-GC samples with `sb-ext:*after-gc-hooks*`, and difference `sb-ext:get-bytes-consed` around the run. For SQL diagnostics separately take the IDs from guest `be-list` limit 20, then the first ID alone. Pass them to `hydrate` with `form-field-keys` for list or view respectively. Inspect `hydration-mode`, `hydration-reason` and `hydration-stats`; compare `hydration-values` and `decorate-record-with-captions` with `*hydration-mode*` bound to `:legacy` only on the large heap. A flat fallback can still be expensive, as can joined Phase A filters and unpaged reads.
