# T4: every classed helper signals its documented class, keeps the base
# "reindeer_error"/"reindeer_warning" parent, and formats like cli.

abort_classes <- list(
  .query_abort  = "reindeer_query_error",
  .schema_abort = "reindeer_schema_error",
  .cache_abort  = "reindeer_cache_error",
  .eaf_abort    = "reindeer_eaf_error",
  .import_abort = "reindeer_import_error"
)

test_that("each abort helper signals its class and the reindeer_error parent", {
  for (nm in names(abort_classes)) {
    f <- get(nm, envir = asNamespace("reindeer"))
    e <- tryCatch(f("boom {.val x}"), error = identity)
    expect_s3_class(e, abort_classes[[nm]])
    expect_s3_class(e, "reindeer_error")
    expect_match(conditionMessage(e), "boom", info = nm)
  }
})

test_that("abort helpers interpolate from the caller's environment", {
  f <- function() { what <- "thing"; .query_abort("bad {what}") }
  expect_match(conditionMessage(tryCatch(f(), error = identity)), "bad thing")
})

test_that("warning helpers signal classed warnings", {
  w <- tryCatch(.query_warn("careful"), warning = identity)
  expect_s3_class(w, "reindeer_query_warning"); expect_s3_class(w, "reindeer_warning")
  w <- tryCatch(.eaf_warn("careful"), warning = identity)
  expect_s3_class(w, "reindeer_eaf_warning"); expect_s3_class(w, "reindeer_warning")
})

test_that("a single reindeer_error handler catches every abort", {
  for (nm in names(abort_classes)) {
    f <- get(nm, envir = asNamespace("reindeer"))
    hit <- tryCatch(f("x"), reindeer_error = function(e) TRUE)
    expect_true(hit, info = nm)
  }
})

test_that(".companion_abort names the package and an install hint", {
  e <- tryCatch(.companion_abort("superassp", "DSP"), error = identity)
  expect_s3_class(e, "reindeer_missing_companion_error")
  expect_s3_class(e, "reindeer_error")
  expect_match(conditionMessage(e), "superassp")
  expect_match(conditionMessage(e), "for DSP")
  expect_match(conditionMessage(e), "humlab-speech/superassp")
  e2 <- tryCatch(.companion_abort("jsonlite"), error = identity)
  expect_match(conditionMessage(e2), "install.packages")
  expect_no_match(conditionMessage(e2), " for ")
})

test_that(".eql_caret points at the right column and survives awkward text", {
  c1 <- .eql_caret("Phonetic == n", 5L)
  expect_equal(names(c1), c("i", " "))
  expect_match(c1[[2]], "^ {7} {4}\\^$")
  expect_equal(names(.eql_caret("abc", NA)), "i")
  expect_equal(names(.eql_caret("abc", 0L)), "i")
  expect_equal(names(.eql_caret("abc", 99L)), "i")
  expect_equal(names(.eql_caret("abc", 4L)), c("i", " "))   # one past the end is allowed
  expect_match(.eql_caret("a", NA, label = "Query:")[[1]], "^Query:")
  e <- tryCatch(.query_abort(c("bad", .eql_caret("{x} <y>", 2L))), error = identity)
  expect_s3_class(e, "reindeer_query_error")
})
