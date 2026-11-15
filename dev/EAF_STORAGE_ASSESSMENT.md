# EAF storage assessment

Date: 2026-11-15. Scope: `R/interop_elan.R`, `R/import_eaf.R`,
`write_annotations()` / `read_annotations()` / `import_media(annotations =)`.

EAF here is an **archive format** (good specification), not a format for
working in ELAN alongside reindeer. Ground truth stays `_annot.json`; the EAF
is an exchange copy that must validate and must import back without loss.
Reference: `EAF_Annotation_Format_3.0_and_ELAN.pdf` (schema 3.0, Jan 2017).

## Findings (state before the work)

| # | Finding | Status |
|---|---|---|
| 1 | `read_eaf` dropped every `REF_ANNOTATION` (symbolic tiers) silently | fixed `40edbc3`: refs inherit the parent's interval, `seq` from `PREVIOUS_ANNOTATION` |
| 2 | ms rounding on write lost sample precision silently | warned `a62a56f`; exact samples carried in header properties `a51562c` |
| 3 | `do.call(rbind.data.frame)` row by row | fixed `40edbc3` (vectorised per tier) |
| 4 | flat tiers only | `parents` / derived from DBconfig `a23e1a5` |
| 5 | one TIME_SLOT shared by independent annotations (spec §2.8 forbids) | fixed `76a8efe`: two slots per annotation |
| 6 | multi-bundle lists written to one tier (overlaps across recordings) | abort `8f6659e`; `write_annotations(segs, dir, format =)` splits `a23e1a5` |
| 7 | `DATE` not an `xs:dateTime` (`+0100`) | fixed `76a8efe`, found by the XSD test |
| 8 | unaligned slots gave NA times | interpolated like ELAN, flagged `time_source`, warned `e2d11c5` |
| 9 | no import | `import_media(annotations = <.eaf>)` `2a37cff` |

## Import mapping (EAF -> emuDB)

| EAF | emuDB |
|---|---|
| alignable tier | SEGMENT level (EVENT if all points); nesting implicit, no links |
| ref tier, <= 1 child per parent | extra attribute of the parent's level |
| ref tier, several children per parent | ITEM level, ONE_TO_MANY from the parent |

emuR loads the imported bundles (test). Sample positions: `round(ms * sr / 1000)`,
segment `[s0, s1 - 1]`; with the `reindeer:samples` header map (JSON, annotation
id -> first/last sample) positions are restored exactly, only where they agree
with the ms times (+-0.5 ms) and the sample rate matches.

## Archive round trip (E6-E10)

| WP | Result |
|---|---|
| E6 | TextGrids are read by pladdrr (Praat's reader: long/short, UTF-8/16, binary); the native parser is gone. The native writer's output reads back through Praat's parser unchanged. |
| E7 | TextGrid import (interval tier -> SEGMENT, point tier -> EVENT, empty intervals dropped). ms -> sample conversion now inverts the emuDB convention `(first - 0.5)/sr`; emuDB -> TextGrid -> emuDB is sample-exact. |
| E8 | `corpus@config` is computed from `_DBconfig.json` (mtime-cached), no longer a stale snapshot. |
| E9 | `write_annotations(<corpus>, dir, format = "eaf")` writes every level of a bundle from `_annot.json`: ITEM levels as alignable tiers spanning their descendants (overlaps go to `Level.2`, ...), extra attributes as `Symbolic_Association` tiers. Header properties `reindeer:levels/links/samples/sample_rate/dbconfig` and ids `a<item id>` let `import_media(annotations = )` restore items, ids, labels, links, samples and label groups exactly; they are checked against the visible tiers and ignored with a warning if they disagree. |
| E10 | `import_media(corp, session, annotations = <files>)`: audio from the EAF media descriptor (relative to the EAF) or `<name>.wav` beside a TextGrid; a bundle that exists without levels is annotated in place. |

Checked: the archive EAF validates against the EAF 3.0 XSD and reads in
pympi-ling 1.71 (17 tiers, 116 annotations on `ae/msajc003`, overflow and
attribute tiers intact).

## Known limits

- The segment_list writer (`write_eaf(segs, ...)`) still aborts on overlapping
  tiers and on a level with several attributes (the message points to the
  corpus export, which handles both).
- ITEM items without a time-bearing descendant are written with unaligned time
  slots (EAF-valid); other EAF readers see no time for them, and reading the
  file warns once.
- Writing a corpus as TextGrid keeps SEGMENT and EVENT levels only (no hierarchy).
- Checked with the XSD, pympi-ling, and the parsers of ELAN 7.1 and Simple-ELAN 1.5 (their bundled jars, headless, via `TranscriptionImpl`): all 7 `ae` archive files load, and per-tier annotation counts equal reindeer's own read. The GUI was not driven.
- TextGrid import drops empty intervals: an empty-labelled segment in a corpus
  does not survive a TextGrid round trip (it does survive EAF). A TextGrid
  cannot tell a gap from an empty segment.
