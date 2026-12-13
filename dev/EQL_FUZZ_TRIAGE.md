# EQL fuzzer triage

`Rscript tools/fuzz-eql.R [n] [seed]` generates random simple, sequence,
dominance, conjunction, projection and `Num()` queries over `ae` and compares
reindeer with emuR (row count, labels, start, end). Local only: it needs emuR.
Workflow: a mismatch that is a reindeer bug gets a case in
`tools/make-eql-golden.R` (then regenerate the golden file) and a fix; an emuR
quirk is listed here and not "fixed".

## Fixed

- `Num(parent, child)` counted link paths, not distinct children. In `ae`
  two Phonemes of one Syllable link to the same Phonetic (msajc010, item 111),
  so reindeer reported 2 where emuR reports 1. Now `COUNT(DISTINCT ...)`;
  three golden cases added. (Seeds 1, 2; 300-400 queries each.)

## emuR quirks (not reindeer bugs)

- `Num(Word, Text)`: `Text` is an attribute of `Word`, not a level. emuR
  aborts; reindeer resolves the attribute to its level and returns rows.
  Kept deliberately (attribute-to-level resolution is documented).

## Syntax divergences from emuR (found by the T1 probes, 2026-12-12)

Fixed (reindeer now aborts like emuR): unterminated quote, unquoted label
containing `==`/`!=`/`=~`/`!~` or ending in a dangling operator, empty label
alternative (`== |t`). Pinned in `test_eql_strictness.R`.

Deliberate differences, kept:

- `[A == a | B == b]` (disjunction of terms): emuR has no such operator;
  reindeer extension.
- `Phonetic == ''`: emuR returns 0 rows, reindeer aborts (empty value).
- `Phonetic == "t"`: emuR searches for the literal `"t"` (0 rows), reindeer
  aborts and asks for single quotes.
- `Phonetic == t|` (trailing `|`): emuR returns the `t` rows, reindeer aborts
  ("operator is missing an operand").

- Row order of `Level == a|b`: emuR groups the rows by alternative, in query
  order (`C|F` gives all C, then all F; `F|C` the reverse) when there are two
  alternatives, and returns position order with three or more. That is an
  SQLite query-plan artefact, not a contract; reindeer always returns position
  order. The parity helper compares such queries as sets of rows.

- `Start/End/Medial(A, B) == 0|1` with many-to-many links: emuR lists a `B`
  item once for every `A` range it falls in, so it can return duplicate rows
  (`End(Phoneme, Phonetic) == 1` gives 223 rows for 218 distinct). reindeer
  returns each item once; the parity helper drops exact duplicates from the
  golden rows of these queries.

- `[A == a ^ #B == b]` where `B` is a descendant of `A`'s level on one path
  only: emuR also returns `B` items that are reachable from `A` solely by
  going up to a common ancestor and down another branch. In `ae`, Syllable 111
  of msajc010 hangs under a Foot and has no Word, yet
  `[Intermediate == L- ^ #Syllable == W]` returns it. reindeer returns only
  items that `A` really dominates. Five generated cases show it
  (`Intermediate`/`Intonational` ^ `#Phoneme|Syllable|Phonetic`); they are
  dropped from the golden file in `tools/make-eql-golden.R` (`emur_quirks`).
