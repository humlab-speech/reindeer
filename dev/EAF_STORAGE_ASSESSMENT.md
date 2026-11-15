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

## Known limits

- ITEM levels in a `segment_list` carry times deduced from descendants and can
  overlap (ae `Word`, many-to-many `Phoneme`-`Phonetic`). `write_eaf` aborts on
  an overlapping tier. Writing ITEM levels as symbolic tiers needs item links
  from `_annot.json` and is not done.
- A level with several attributes in one `segment_list` puts them on one tier
  (abort). Writing extra attributes as `Symbolic_Association` tiers is not done.
- Import: `.eaf` only (TextGrid import is not done); the bundle must be new;
  EVENT and ITEM times do not use the sample map; a corpus object's cached
  `@config` is stale until it is reopened.
- Unverified in ELAN itself: output checked against the 3.0 XSD and the
  spec's rules, not opened in ELAN.
