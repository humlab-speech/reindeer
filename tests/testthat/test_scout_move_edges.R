# T3: scout()/move_to() edge options and argument errors.

corp_ae <- function() create_shared_ae_corpus()
phones <- function() collect(query(corp_ae(), "Phonetic == n"))

test_that("scout() rejects malformed arguments before doing any work", {
  s <- phones()
  expect_error(scout(s, "a"), "steps_forward")
  expect_error(scout(s, c(1, 2)), "steps_forward")
  expect_error(scout(s, NA_real_), "steps_forward")
  expect_error(scout(s, 1.5), "steps_forward")
  expect_error(scout(s, 1, count_from = "MID"), "count_from")
  expect_error(scout(s, 1, capture = 0), "capture")
  expect_error(scout(s, 1, capture = 1.5), "capture")
  expect_error(scout(s), "steps_forward")
  lz <- query(corp_ae(), "Phonetic == n")
  expect_error(scout(lz, 1, count_from = "x", collect = FALSE), "count_from")
})

test_that("stepping past the end of a bundle drops the row unless bundles are chained", {
  s <- phones()
  expect_warning(far <- scout(s, 1000), "rows lost")
  expect_equal(nrow(far), 0)
  expect_true(all(c("start", "end", "level") %in% names(far)))
})

test_that("loss warning follows options(reindeer.loss_warn)", {
  s <- phones()
  withr::local_options(reindeer.loss_warn = 1.1)
  expect_no_warning(scout(s, 1000))
})

test_that("scout(0) returns the input items themselves", {
  s <- phones()
  z <- scout(s, 0)
  expect_equal(nrow(z), nrow(s))
  expect_equal(sort(z$start_item_id), sort(s$start_item_id))
})

test_that("forward then backward lands on the start item", {
  s <- phones()
  fwd <- scout(s, 1)
  back <- scout(fwd, -1)
  expect_setequal(back$start_item_id, s$start_item_id[s$start_item_id %in% back$start_item_id])
  expect_gt(nrow(back), 0)
})

test_that("count_from END and START agree for single-item segments", {
  s <- phones()
  expect_equal(scout(s, 1, count_from = "END")$start_item_id,
               scout(s, 1, count_from = "START")$start_item_id)
})

test_that("capture = k returns k consecutive items per input where they exist", {
  s <- phones()
  one <- scout(s, 1)
  three <- scout(s, 1, capture = 3)
  expect_gte(nrow(three), nrow(one))
  expect_lte(nrow(three), 3 * nrow(one))
})

test_that("empty input gives an empty result with the same columns", {
  s <- phones()
  e <- scout(s[0, ], 1)
  expect_equal(nrow(e), 0)
})

test_that("ignore_bundle_boundaries can only add rows", {
  s <- phones()
  expect_gte(nrow(scout(s, 1, ignore_bundle_boundaries = TRUE)), nrow(scout(s, 1)))
})

test_that("move_to() errors are specific", {
  corp <- corp_ae()
  s <- phones()
  expect_error(move_to(1, "Word"), "segment_list")
  expect_error(move_to(s, "Nope"), "No hierarchy path")
  mixed <- rbind(s, collect(query(corp, "Word == C")))
  expect_error(move_to(mixed, "Utterance"), "one level")
  expect_error(move_to(collect(query(corp, "Syllable == S")), "Text"), "No hierarchy path")
})

test_that("move_to() on a lazy list matches the eager result", {
  corp <- corp_ae()
  lz <- query(corp, "Phonetic == n")
  expect_equal(nrow(move_to(lz, "Word")), nrow(move_to(collect(lz), "Word")))
})
