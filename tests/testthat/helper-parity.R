# emuR parity harness. Golden outputs come from tools/make-eql-golden.R.
# Rows are compared UNSORTED: emuR row order is part of the contract.
#
# Maintaining the ledger
#   * Add a case: append the query to `queries` in tools/make-eql-golden.R, run
#     `Rscript tools/make-eql-golden.R` (needs emuR; it rewrites the fixture
#     from the installed emuR). No test edit is needed: test_eql_parity.R
#     iterates the whole fixture.
#   * A skip names the work package that fixes it; there are none now. Do not
#     add skips to silence a failure: fix reindeer, or record an emuR quirk in
#     dev/EQL_FUZZ_TRIAGE.md and drop the query.
#   * tools/fuzz-eql.R finds new cases; confirmed bugs become golden cases.
#   * The fixture records the emuR version it was made with; regenerate (and
#     review the diff) when emuR is upgraded.

# `set` = "queries" (the ae demo corpus) or "syn" (the synthetic corpus that
# helper-synthetic.R builds at test time).
eql_golden <- function(set = "queries") {
  readRDS(testthat::test_path("fixtures", "eql_golden.rds"))[[set]]
}

eql_golden_syn_digest <- function() {
  readRDS(testthat::test_path("fixtures", "eql_golden.rds"))$syn_digest
}

# Digest of the synthetic corpus's JSON, as tools/make-eql-golden.R records it.
syn_corpus_digest <- function(path) {
  f <- sort(list.files(path, "(_annot|_DBconfig)\\.json$", recursive = TRUE, full.names = TRUE))
  digest::digest(paste(unname(tools::md5sum(f)), collapse = ""))
}

.syn_cache <- new.env()
create_shared_syn_corpus <- function() {
  if (is.null(.syn_cache$path) || !dir.exists(.syn_cache$path)) {
    d <- tempfile("reindeer_syn_"); dir.create(d)
    .syn_cache$path <- make_synthetic_emudb(d)
  }
  reindeer::corpus(.syn_cache$path, verbose = FALSE)
}

# emuR returns `Level == a|b` rows grouped by alternative, in query order, for
# two alternatives and in position order for three or more: an SQLite plan
# artefact (dev/EQL_FUZZ_TRIAGE.md). Such queries are compared as sets of rows.
eql_order_free <- function(eql) {
  grepl("(==|!=|=) *[^ '\\]]+\\|", eql, perl = TRUE)
}

# Character vector of mismatching columns ("rows" = row-count mismatch,
# "error" = reindeer errored); character(0) means parity.
eql_parity_problems <- function(corp, eql, tol = 1e-9, set = "queries") {
  exp <- eql_golden(set)[[eql]]$rows
  got <- tryCatch(as.data.frame(reindeer::collect(reindeer::query(corp, eql))),
                  error = function(e) NULL)
  if (is.null(got)) return("error")
  if (nrow(exp) == 0 && nrow(got) == 0) return(character())
  # emuR lists a level2 item once per parent range it falls in (a duplicate
  # row for M:N links); reindeer lists it once (dev/EQL_FUZZ_TRIAGE.md).
  if (grepl("(Start|End|Medial)\\(", eql)) exp <- exp[!duplicated(exp), , drop = FALSE]
  if (nrow(got) != nrow(exp)) return("rows")
  if (eql_order_free(eql)) {
    srt <- function(x) x[order(x$session, x$bundle, x$start_item_id, x$end_item_id, x$labels), , drop = FALSE]
    got <- srt(got); exp <- srt(exp)
  }
  bad <- character()
  for (col in c("session", "bundle", "labels")) {
    if (!identical(as.character(got[[col]]), as.character(exp[[col]]))) bad <- c(bad, col)
  }
  for (col in c("start", "end")) {
    if (!isTRUE(all.equal(as.numeric(got[[col]]), as.numeric(exp[[col]]), tolerance = tol)))
      bad <- c(bad, col)
  }
  for (col in c("start_item_id", "end_item_id")) {
    if (!isTRUE(all.equal(as.integer(got[[col]]), as.integer(exp[[col]])))) bad <- c(bad, col)
  }
  bad
}

expect_eql_parity <- function(corp, eql, tol = 1e-9, set = "queries") {
  testthat::expect_identical(eql_parity_problems(corp, eql, tol, set), character(), info = eql)
}
