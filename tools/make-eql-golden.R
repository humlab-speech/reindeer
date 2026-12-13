# Generate tests/testthat/fixtures/eql_golden.rds from emuR (emuR is test-only).
# Run from package root: Rscript tools/make-eql-golden.R
suppressMessages({library(emuR)})
source("tests/testthat/helper-synthetic.R")
d <- tempfile(); dir.create(d)
suppressMessages(create_emuRdemoData(dir = d))
ae <- suppressMessages(load_emuDB(file.path(d, "emuR_demoData", "ae_emuDB"), verbose = FALSE))
syn_path <- make_synthetic_emudb(file.path(d, "syn"))
syn <- suppressMessages(load_emuDB(syn_path, verbose = FALSE))

# Generated cases: for every (ancestor, descendant) level pair of a database,
# dominance (plain and both projections), Start/End/Medial and Num with every
# comparison operator; per level, sequences, conjunctions and label edge cases.
# Labels come from the data itself (the two most frequent per level).
gen_cases <- function(h) {
  cfg <- jsonlite::read_json(list.files(h$basePath, "_DBconfig.json$", full.names = TRUE))
  lv <- vapply(cfg$levelDefinitions, function(l) l$name, "")
  edges <- do.call(rbind, lapply(cfg$linkDefinitions, function(l)
    data.frame(p = l$superlevelName, c = l$sublevelName)))
  reach <- function(a) { out <- character(); fr <- a
    while (length(fr)) { nx <- unique(edges$c[edges$p %in% fr]); nx <- setdiff(nx, out); out <- c(out, nx); fr <- nx }
    out }
  pairs <- do.call(rbind, lapply(lv, function(a) { r <- reach(a); if (length(r)) data.frame(p = a, c = r) }))
  labs <- lapply(setNames(lv, lv), function(l) {
    x <- suppressMessages(emuR::query(h, paste0(l, " =~ .*"), verbose = FALSE))$labels
    x <- x[nzchar(x)]; names(sort(table(x), decreasing = TRUE))[seq_len(min(2, length(unique(x))))]
  })
  q <- character()
  for (i in seq_len(nrow(pairs))) {
    P <- pairs$p[i]; C <- pairs$c[i]
    lp <- if (length(labs[[P]])) labs[[P]][1] else NA_character_
    lc <- if (length(labs[[C]])) labs[[C]][1] else NA_character_
    q <- c(q,
      sprintf("[%s =~ .* ^ %s =~ .*]", P, C),
      if (!is.na(lp) && !is.na(lc)) c(
        sprintf("[%s == %s ^ %s == %s]", P, lp, C, lc),
        sprintf("[#%s == %s ^ %s == %s]", P, lp, C, lc),
        sprintf("[%s == %s ^ #%s == %s]", P, lp, C, lc)),
      sprintf("[%s =~ .* & Start(%s, %s) == %d]", C, P, C, 0:1),
      sprintf("[%s =~ .* & End(%s, %s) == 1]", C, P, C),
      sprintf("[%s =~ .* & Medial(%s, %s) == 1]", C, P, C),
      sprintf("[%s =~ .* & Num(%s, %s) %s 1]", P, P, C, c("==", "!=", "<", "<=", ">", ">=")),
      sprintf("[%s =~ .* & Num(%s, %s) %s 2]", P, P, C, c("==", ">")))
  }
  for (l in lv) {
    a <- labs[[l]]
    q <- c(q, sprintf("%s =~ .*", l), sprintf("#%s =~ .*", l),
      sprintf("%s == nosuchlabel", l), sprintf("%s != nosuchlabel", l),
      sprintf("%s =~ '^.$'", l), sprintf("%s !~ '.'", l), sprintf("%s =~ 'zzz'", l))
    if (length(a)) q <- c(q, sprintf("%s == %s", l, a[1]), sprintf("%s != %s", l, a[1]),
      sprintf("%s == '%s'", l, a[1]),
      sprintf("[%s == %s -> %s =~ .*]", l, a[1], l), sprintf("[%s =~ .* -> %s == %s]", l, l, a[1]),
      sprintf("[%s =~ .* -> %s =~ .*]", l, l), sprintf("[%s == %s & %s != %s]", l, a[1], l, a[1]),
      sprintf("[%s == %s & %s =~ .*]", l, a[1], l))
    if (length(a) == 2) q <- c(q, sprintf("%s == %s|%s", l, a[1], a[2]),
      sprintf("%s != %s|%s", l, a[1], a[2]),
      sprintf("[%s == %s -> %s == %s]", l, a[1], l, a[2]),
      sprintf("[[%s == %s -> %s == %s] -> %s =~ .*]", l, a[1], l, a[2], l))
  }
  q
}

queries <- c(
  # simple
  "Phonetic == t", "Phonetic != t", "Phonetic =~ '[ptk]'", "Phonetic !~ '[ptk]'",
  "Phonetic == t|k|p", "Phonetic == @", "Phonetic == V", "Phonetic == n",
  "Text == the", "Text =~ '.*'", "Syllable == S", "Syllable == W", "Intonational == L",
  "Tone == H*", "Word == C", "Word == F", "Foot == S", "Utterance =~ '.*'",
  "Accent == L+H*", "Accent == H*", "Intermediate =~ '.*'", "Intonational =~ '.*'",
  # sequences
  "[Phonetic == n -> Phonetic == t]", "[Phonetic == m -> Phonetic == @]",
  "[Phonetic == @ -> Phonetic == n]", "[Text == the -> Text =~ '.*']",
  "[Syllable == S -> Syllable == W]", "[Syllable == W -> Syllable == S]",
  "[Phonetic == V -> Phonetic == n]", "[Phonetic =~ '[ptk]' -> Phonetic == @]",
  "[Phonetic == s -> Phonetic == t]", "[Word == C -> Word == F]",
  # dominance
  "[Syllable == S ^ Phonetic == @]", "[Syllable == W ^ Phonetic == @]",
  "[Syllable == S ^ Phonetic == t]", "[Word == C ^ Syllable == S]",
  "[Word == F ^ Syllable == W]", "[Text == the ^ Phonetic == @]",
  "[Text =~ '.*' ^ Phonetic == t]", "[Foot == S ^ Syllable == S]",
  "[Intonational == L ^ Word == C]", "[Utterance =~ '.*' ^ Phonetic == t]",
  "[Phonetic == @ ^ Syllable == W]", "[Phonetic == t ^ Word == C]",
  "[Syllable == S ^ Text == the]",
  # projection
  "[#Syllable == S ^ Phonetic == @]", "[Syllable == S ^ #Phonetic == @]",
  "[#Word == C ^ Syllable == S]", "[Word == C ^ #Syllable == S]",
  "[#Text == the ^ Phonetic == @]", "[Text == the ^ #Phonetic == @]",
  "[#Phonetic == t ^ Word == C]", "[Phonetic == t ^ #Word == C]",
  "[[#Phonetic == n -> Phonetic == t] ^ Syllable == W]",
  # conjunction
  "[Text == the & Word == F]", "[Syllable == S & Text == the]",
  "[Phonetic == @ & Syllable == W]", "[Text =~ '.*' & Word == C]",
  # nested
  "[[Syllable == S ^ Phonetic == @] -> Syllable == W]",
  "[[Word == C ^ Syllable == S] ^ Phonetic == @]",
  "[[Syllable == S -> Syllable == W] ^ Phonetic == @]",
  "[Syllable == S ^ [Phonetic == @ -> Phonetic == n]]",
  # position functions
  "[Syllable == S & Start(Word, Syllable) == 1]",
  "[Syllable == S & End(Word, Syllable) == 1]",
  "[Syllable == W & Medial(Word, Syllable) == 1]",
  "[Syllable =~ .* & Start(Word, Syllable) == 0]",
  "[Phonetic =~ .* & Start(Syllable, Phonetic) == 1]",
  "[Phonetic =~ .* & End(Syllable, Phonetic) == 1]",
  "[Phonetic == t & Start(Word, Phonetic) == 1]",
  "[Word =~ .* & Num(Word, Syllable) == 2]",
  "[Word =~ .* & Num(Word, Syllable) > 1]",
  "[Word =~ .* & Num(Word, Syllable) == 1]",
  "[Syllable =~ .* & Num(Syllable, Phonetic) >= 3]",
  "[Syllable =~ .* & Num(Syllable, Phonetic) < 3]",
  "[Foot =~ .* & Num(Foot, Syllable) == 2]",
  # fuzzer finds: two Phonemes link to one Phonetic, which Num counts once
  "[Syllable =~ .* & Num(Syllable, Phonetic) == 1]",
  "[Syllable =~ .* & Num(Syllable, Phonetic) == 2]",
  "[Syllable =~ .* & Num(Syllable, Phonetic) > 1]",
  "[Phonetic == n -> Phonetic == t] ",
  # sequence with Start/End functions / num on sequences
  "[#Phonetic == n -> Phonetic == t]",
  "[Phonetic =~ .* -> Phonetic == @]",
  "[Text == a -> Text == the]", "[Text =~ .* -> Text == the]",
  "[Text == the -> Text == the]"
)

run_emur <- function(h, qs) {
  qs <- unique(trimws(qs))
  res <- lapply(qs, function(q) {
    r <- tryCatch(suppressWarnings(suppressMessages(emuR::query(h, q, verbose = FALSE))),
                  error = function(e) structure(conditionMessage(e), class = "emu_error"))
    if (inherits(r, "emu_error")) return(list(error = unclass(r)))
    df <- as.data.frame(r, stringsAsFactors = FALSE)
    keep <- intersect(c("labels","start","end","start_item_id","end_item_id","level",
                        "attribute","start_item_seq_idx","end_item_seq_idx",
                        "type","sample_start","sample_end","sample_rate","session","bundle"), names(df))
    list(rows = df[, keep, drop = FALSE])
  })
  names(res) <- qs
  res
}
ok <- function(res) res[vapply(res, function(x) !is.null(x$rows), TRUE)]
report <- function(nm, res) cat(sprintf("%s: %d ok, %d emuR-error of %d\n", nm,
  length(ok(res)), length(res) - length(ok(res)), length(res)))

# emuR quirks, dropped from the fixture (reasons: dev/EQL_FUZZ_TRIAGE.md).
# Projecting a dominated level through a common ancestor: Syllable 111 of
# msajc010 hangs under a Foot only, yet emuR returns it for
# `Intermediate ^ #Syllable` (up to Intonational, down through Foot).
emur_quirks <- c("[Intermediate == L- ^ #Phoneme == @]", "[Intermediate == L- ^ #Syllable == W]",
                 "[Intonational == L% ^ #Phoneme == @]", "[Intonational == L% ^ #Phonetic == @]",
                 "[Intonational == L% ^ #Syllable == W]")
res <- run_emur(ae, c(queries, gen_cases(ae)))
res <- res[!names(res) %in% emur_quirks]
syn_res <- run_emur(syn, gen_cases(syn))
report("ae", res); report("syn", syn_res)
# emuR errors are not golden cases; list them so a human can triage them.
errs <- c(res[!names(res) %in% names(ok(res))], syn_res[!names(syn_res) %in% names(ok(syn_res))])
if (length(errs)) { cat("emuR errors (dropped):\n"); for (q in names(errs)) cat("  ", q, "->", substr(errs[[q]]$error, 1, 70), "\n") }

# The synthetic corpus is rebuilt at test time; this digest detects a builder change.
syn_digest <- function(path) {
  f <- sort(list.files(path, "(_annot|_DBconfig)\\.json$", recursive = TRUE, full.names = TRUE))
  paste(unname(tools::md5sum(f)), collapse = "")
}
saveRDS(list(emuR_version = as.character(packageVersion("emuR")),
             queries = ok(res), syn = ok(syn_res), syn_digest = digest::digest(syn_digest(syn_path))),
        "tests/testthat/fixtures/eql_golden.rds", version = 2, compress = "xz")
cat("fixture:", round(file.size("tests/testthat/fixtures/eql_golden.rds") / 1024), "KB\n")
