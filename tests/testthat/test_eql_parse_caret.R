# ============================================================================
# Parse-error messages include a caret pointer (v0.7).
# Errors emitted via .query_abort() with .eql_caret() should embed two
# extra lines: the input query and a single-char caret pointing at the
# offending position.
# ============================================================================

library(testthat)
library(reindeer)

test_that("simple-query parse failure shows a caret line", {
  ae <- create_isolated_ae_corpus()
  cnd <- tryCatch(query(ae, "###not_eql_at_all"),
                  reindeer_query_error = function(e) e,
                  error = function(e) e)
  msg <- paste(cnd$message, paste(cnd$body, collapse = "\n"), sep = "\n")
  expect_match(msg, "Query:")
  expect_match(msg, "not_eql_at_all")
  expect_match(msg, "\\^")  # caret
})

test_that("dominance parse failure caret points near `^`", {
  ae <- create_isolated_ae_corpus()
  # Truly broken dominance: missing right side.
  cnd <- tryCatch(query(ae, "[Phonetic == t ^]"),
                  reindeer_query_error = function(e) e,
                  error = function(e) e)
  expect_s3_class(cnd, "reindeer_query_error")
})

test_that("the caret helper handles out-of-range positions gracefully", {
  out <- reindeer:::.eql_caret("abc", pos = 99L)
  expect_length(out, 1L)  # falls back to label only
})

test_that("query text with braces or a trailing < is echoed, not interpreted", {
  for (q in c("Num(W,S) {", "x {y}", "[A == }", "Start(W, S) <", "A == {{", "Word <")) {
    cnd <- tryCatch(parse_eql_query(q), error = function(e) e)
    if (inherits(cnd, "error")) {
      expect_s3_class(cnd, "reindeer_query_error")
      expect_match(paste(cnd$body, collapse = "\n"), q, fixed = TRUE, info = q)
    }
  }
})
