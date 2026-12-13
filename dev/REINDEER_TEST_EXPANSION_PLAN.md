# Test suite expansion plan

Baseline (2026-12-12, S7 1.0.1, `covr` on `tests/`): **73.9 %** line coverage,
63 test files, ~512 `test_that` blocks, 80 EQL golden cases. CI floor is 69 %.

Rules carried over from `CLAUDE.md` / WAY_FORWARD_3.2: emuR is the oracle and
stays test-only; a skip names the WP that removes it; no fake SSFF bytes; one
WP per commit; a confirmed reindeer bug gets a golden case first, then a fix.

## Where the gaps are

| Area | Now | Gap |
|---|---|---|
| `R/eql_parser.R` | 95 % (lines 76, 93, 130, 144, 158, 167-168, 185 uncovered) | Error paths of the tokenizer: empty query, unexpected end, missing `]`, stray text, unexpected token |
| `R/query_parser.R` | 90 % | Legacy `parse_simple_query` / `parse_function_query` branches (176-180, 223-232, 253-258), `extract_*_from_query` (675-757), dominance edge cases (1437-1473) |
| `R/query_executor.R` | 85 % | Lines 111-133 (a whole branch), error and empty-result paths (416-442, 524-528) |
| `R/reindeer_sequence_ops_optimized.R` | 89 % | `scout()`/`move_to()` rarely-used options (240-248, 565-610) |
| EQL parity goldens | 80 cases | No disjunction, no `Num` with `!=`/`<=`/`>=` on all level pairs, no `Medial`, no attribute queries (`Word:Text`), no `Session`/`Bundle` filters, no quoted values, no regex corner cases, no multi-corpus |
| `R/reindeer_serve.R`, `artic_*.R` | 32-49 % | Server/protocol: needs httpuv-gated tests with a fake client |
| `corpus_methods.R` 55 %, `corpus_listing.R` 50 %, `reindeer_corpus_config.R` 31 %, `segment_list_classes.R` 50 %, `conditions.R` 47 %, `zzz.R` 4 % | | Core plumbing, cheap to cover |
| `reindeer_signal_extensions_dt.R` 3 %, `annotation_io.R` 0 % | | Dead or untested: decide delete vs test |
| `addin_*.R` 0-36 % | | Low value; test the pure helpers only |

## Work packages

Target: **>= 85 %** overall, **>= 95 %** for `eql_parser.R`, `query_parser.R`,
`query_executor.R`. Raise the CI floor to 82 % at the end (not before).

### T1. EQL grammar and error contract (no emuR needed, fast)
Extend `test_eql_grammar.R` / `test_eql_parse_caret.R`.
- Table-driven cases (`{query, expected AST}`) for every production in the
  grammar header: simple, attribute (`Level:Attr`), projection `#`, the four
  functions, `Session`/`Bundle` filters, bare level, bracketed and unbracketed
  n-ary `&`/`|`, `->`, `^`.
- Operators: all of `==`, `!=`, `=~`, `!~`, and bare `=`; all comparison
  operators on `Num()` including `!=`, `<=`, `>=`, and the optional third
  argument.
- Precedence and associativity matrix: every pair of the four operators, both
  orders, with and without brackets.
- Values: label lists `a|b|c`, regexes containing `|`, `&`, `^`, `->`, `[ ]`,
  quoted values with spaces and operators, empty value, unicode (IPA, `@`,
  `H*`, `L+H*`), whitespace and tabs, newline in query.
- Every `.query_abort()` site (lines 76, 93, 110, 130, 144, 158, 167, 175,
  185, 198, 214): one case each, asserting class `reindeer_query_error`, the
  message and the caret position. A test fails if a site loses its case
  (script greps `.query_abort(` count against a numbered ledger in the test).
- Property tests (base R, seeded; no new dependency): generate random valid
  ASTs, deparse to EQL, parse back, compare (round-trip); random garbage and
  truncations of valid queries must either parse or abort with the classed
  error, never any other condition.

### T2. EQL parity expansion (needs emuR to regenerate; CI replays fixture)
Append to `tools/make-eql-golden.R`, regenerate `eql_golden.rds`, review the
diff. Target 80 → ~300 cases.
- Generate the cross product programmatically rather than by hand: for every
  hierarchy pair in `ae` (`Word>Syllable`, `Syllable>Phonetic`, `Word>Phonetic`,
  `Foot>Syllable`, `Intonational>Word`, `Utterance>Phonetic`, `Text>Phonetic`)
  × `^` direction × projection position (`#` left / right / none).
- `Start/End/Medial/Num` × every pair × `0/1` and `==,!=,<,<=,>,>=`.
- Disjunction, nested bracket depth 3, sequences of dominance results,
  dominance of sequence results, conjunction inside sequence.
- Label edge cases: labels not present, empty label `''`, regex anchors, case
  sensitivity, `!~` with alternatives, labels with `+`, `*`, `@`.
- Attribute queries (`Text`, `Accent`, `Phoneme` attributes) and
  attribute-vs-level resolution (documented reindeer extension; mark the
  emuR-aborting ones in the ledger as deliberate divergences, as in
  `EQL_FUZZ_TRIAGE.md`).
- `Session`/`Bundle` filters combined with each query family.
- Zero-result queries must still match emuR's empty-frame column set and types.
- Second fixture corpus: build a small synthetic corpus with
  `tools/make-synthetic-corpus.R` exercising what `ae` lacks (EVENT and ITEM
  levels, many-to-many links, multiple sessions, labels with duplicates,
  unlabelled items). Golden cases run on it too, so parity is not an `ae`
  artefact.
- Run `tools/fuzz-eql.R` with 5+ seeds × 1000 queries once per release; extend
  the fuzzer with disjunction, `Medial`, `Num` operators, attribute levels and
  `Session`/`Bundle` filters; every confirmed mismatch becomes a golden case.
- CI: keep fixture-only. Add a weekly job with emuR installed that regenerates
  the goldens and fails on diff (catches emuR drift, like the S7 drift just hit).

### T3. Executor and navigation internals
- `query_executor.R` lines 111-133, 416-442, 524-528: identify the branch
  (likely options/worker plan), add direct tests, delete if dead.
- `lazy_segment_list`: query composition (`query_parts`), laziness (no SQL
  before `collect`), `collect(lazy = FALSE)`, `dim`/`nrow`/`names` without
  materialising, cache hit/miss, fork independence (extend `test_lazy_*.R`).
- `scout()` / `move_to()`: every direction × options × empty/NULL result ×
  `loss_warn` threshold; compare with the EQL equivalent where one exists.
- Hierarchy functions: `find_dominance_path` on cyclic-looking and
  many-to-many schemas, `can_dominate` negatives.
- Result invariants as expectations (helper `expect_valid_segment_list()`):
  required columns and types, `start <= end`, items exist, `sample_*`
  consistent with `sample_rate`, provenance appended exactly once.

### T4. Storage and corpus plumbing
- `reindeer_corpus_config.R`, `corpus_listing.R`, `corpus_methods.R`: load/store
  `_DBconfig.json` round trip, unknown fields preserved, corrupt/missing JSON
  gives classed errors, cache rebuild after JSON edit ("JSON first, then cache").
- Cache consistency property: for random edits via `write_annotations`/
  `set_metadata`, JSON ground truth and sqlite cache agree after refresh.
- `conditions.R`: every classed helper signals the documented class and fields.
- `segment_list_classes.R`: validators (each failure message), construction
  from `data.frame`/tibble, S7 version guard (the 1.0 `new_object` break would
  have been caught here: assert construction works with no named parent).
- `zzz.R` `.onLoad` registrations: S3 methods and vctrs/dplyr hooks present.

### T5. Quantify and DSP (superassp-gated)
Not EQL, but the other large untested surface. Keep the "real output, no fakes"
rule. Add parity with `emuR::get_trackdata()` for the remaining registered
tracks, `.mode = "window"` vs `"bundle"` equivalence, `.at` positions at
boundaries, cache invalidation on `.cache_schema` bump and file stamp change,
`.use_metadata` with missing Age/Gender, parallel band on 1 vs N workers equal.

### T6. Server / Artic and import-export
- `reindeer_serve.R`, `artic_*.R`: httpuv-gated tests with a scripted client:
  every protocol command, unknown command, malformed JSON, port in use,
  shutdown. Use the recent `fix/artic-protocol-replies` behaviour as the model.
- `import_eaf.R`, `export_eaf_bundle.R`, TextGrid: round trip over random
  corpora (generated with the synthetic builder), not only `ae`.
- Delete or test: `reindeer_signal_extensions_dt.R`, `annotation_io.R`.
  Anything unreachable from the public surface goes (ponytail: deletion beats
  coverage).

### T7. Infrastructure
- `covr` per-file report as a CI artefact; floor raised in steps
  (69 → 78 after T1/T3, → 82 after T4/T6).
- Matrix: add one job with S7 **0.2.2** (min supported) alongside latest; the
  current matrix only ever sees latest S7. Same for dplyr/vctrs min versions.
- Speed: suite is ~2 min. Tag slow files (`skip_on_cran()` is not enough);
  keep T1 unit tests under 5 s so they run on every save.
- `lintr` on `tests/` (config in `.lintr`).
- Test-ledger test: fail if any `skip("WP...")` names a WP marked done.

## Status

| WP | State |
|---|---|
| T1 | done (`test/eql-grammar`, merged): grammar tables, error ledger, round trip; 3 parser bugs fixed |
| T2 | done 2026-12-13: 1,198 golden cases (ae 699, synthetic 499, was 80); synthetic corpus built at test time (`helper-synthetic.R`); weekly emuR drift job (`eql-golden.yaml`). Found and fixed: nested sequences dropped their right operand, sequences of events had no start/end, `Num()` matched childless parents, `Start/End/Medial` used per-path ranks instead of emuR's position range. Documented emuR quirks: `a|b` row order, duplicate rows from M:N ranges, dominance through a common ancestor. Open: extend `tools/fuzz-eql.R` (disjunction, Medial, Num operators, attribute levels) |
| T3 | done 2026-12-13: `query()` input forms and error paths, `scout()` argument validation (fix), scout/move_to edge options, hierarchy path finding, `expect_valid_segment_list()` invariants, Collate guard. Lazy/`collect` behaviour was already covered by `test_lazy_*.R`. Not done: `lines 524-528` of `query_executor.R` not re-measured; coverage re-run deferred to T7 |
| T7 | partly done 2026-12-13: CI job with S7 0.2.2 (DESCRIPTION now `S7 (>= 0.2.2)`, was untested at 0.1.0), per-file coverage CSV artifact, skip-ledger test. Open: raise the coverage floor (needs a measured run on CI), lintr on tests, tagging slow files. Found: the `bind_rows` skip (`WP5.1`) is still real, WP5.1 was marked done wrongly |
| T4 | done 2026-12-13: conditions, `segment_list` validator/constructor (S7 guard), DBconfig load/store, `.onLoad` registrations, session/bundle listing. Fixed: zero-row `db_uuid` NA, empty bundle listing columns. `corpus_methods.R` selection/lifecycle; JSON-vs-cache rebuild consistency for metadata and queries. T4 done |
| T6 | partly done 2026-12-13: EAF archive round trip on the synthetic corpus (counts, times, hierarchy queries), DSPP table; the two files named dead are used (`dspp_metadataParameters_dt`, `.load_bundle_annot`), so nothing to delete. Server helper edges and TextGrid round trip (SEGMENT, EVENT, unlabelled items) on the synthetic corpus added. Open: live httpuv/websocket protocol tests (existing `test_annotate_review.R` covers session open/replace and unknown commands) |
| T5 | partly done 2026-12-13: cache invalidation on file-stamp change and `.cache_schema` bump. Existing: trackdata parity for `fm`, `.at` parity, parallel band. Open: other registered tracks, `.use_metadata` with missing Age/Gender, 1 vs N workers equality. `.mode` window vs bundle equivalence dropped: they legitimately differ at segment edges |

## Order and effort

| Step | WP | Effort | Gain |
|---|---|---|---|
| 1 | T1 | 1 day | parser to ~100 %, error contract frozen |
| 2 | T2 (generated cross product + synthetic corpus) | 2 days | parity 80 → ~300, finds real bugs |
| 3 | T3 | 1.5 days | executor/navigation ~95 % |
| 4 | T7 (S7 min job, weekly emuR job) | 0.5 day | catches dependency drift early |
| 5 | T4 | 1 day | plumbing ~85 % |
| 6 | T6 | 1.5 days | server + IO |
| 7 | T5 | 1 day | DSP breadth |

Do T2 right after T1: parity cases are where the earlier fuzz run found real
bugs (`Num` distinct count), so expect a few fixes; each is its own `fix:`
commit with the golden case first.

## Open questions

1. Is the synthetic second corpus acceptable as a checked-in fixture (size)?
   Alternative: build it in `helper-corpus.R` at test time.
2. Weekly emuR-regenerating CI job: OK to add `emuR` to that job only?
3. Raise the CI floor now to lock gains, or after each WP lands?

## Findings to decide

- `data(DSPP)` does not reproduce from `data-raw/default_parameters.xlsx` via `dspp_metadataParameters_dt(recompute = TRUE)`: same columns and Age x Gender grid, but values differ by a few Hz (e.g. `maxF` 466 vs 460). Either the shipped table came from another xlsx or the processing changed. Decide which is the reference, then regenerate or document. `test_dspp_table.R` asserts structure only.
- `dplyr::bind_rows(segs, segs)` still errors (skip `WP5.1` in `test_provenance_safety.R`); WP5.1 was marked done in the 3.2 plan.
