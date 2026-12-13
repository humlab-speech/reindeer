# T4: segment_list constructor and validator. Pure data, no corpus needed.

mk <- function(n = 2, ...) {
  d <- tibble::tibble(
    labels = rep(c("a", "b"), length.out = n), start = seq_len(n) * 10, end = seq_len(n) * 10 + 5,
    db_uuid = "u1", session = "s", bundle = "b",
    start_item_id = seq_len(n), end_item_id = seq_len(n), level = "L", attribute = "L",
    start_item_seq_idx = seq_len(n), end_item_seq_idx = seq_len(n), type = "SEGMENT",
    sample_start = seq_len(n) * 100L, sample_end = seq_len(n) * 100L + 50L, sample_rate = 20000)
  modifyList(as.list(d), list(...)) |> tibble::as_tibble()
}

test_that("construction works without naming the S7 parent argument (S7 1.0 guard)", {
  s <- segment_list(mk())
  expect_true(S7::S7_inherits(s, segment_list))
  expect_s3_class(s, "tbl_df")
  expect_equal(nrow(s), 2)
})

test_that("plain data.frame input is wrapped as a tibble", {
  s <- segment_list(as.data.frame(mk()))
  expect_s3_class(s, "tbl_df")
})

test_that("db_uuid is taken from the data, or defaults to empty", {
  expect_equal(segment_list(mk())@db_uuid, "u1")
  expect_equal(segment_list(mk(), db_uuid = "given")@db_uuid, "given")
  expect_equal(segment_list(mk(), db_path = "/x")@db_path, "/x")
  expect_equal(segment_list(mk())@db_path, "")
  expect_equal(segment_list(mk(0))@db_uuid, "")  # zero rows: "", not NA
})

test_that("several db_uuids warn and keep the first", {
  d <- mk(); d$db_uuid <- c("u1", "u2")
  expect_warning(s <- segment_list(d), "Multiple db_uuids")
  expect_equal(s@db_uuid, "u1")
})

test_that("each missing required column is reported by name", {
  for (col in c("labels", "start", "end", "db_uuid", "session", "bundle", "level", "type", "sample_rate")) {
    d <- mk(); d[[col]] <- NULL
    expect_error(segment_list(d), paste0("missing required columns: .*", col), info = col)
  }
  d <- mk(); d$start <- NULL; d$end <- NULL
  expect_error(segment_list(d), "start, end")
})

test_that("column types are enforced", {
  expect_error(segment_list(mk(labels = c(1, 2))), "'labels' must be character")
  expect_error(segment_list(mk(start = c("a", "b"))), "'start' and 'end' must be numeric")
  expect_error(segment_list(mk(end = c("a", "b"))), "'start' and 'end' must be numeric")
  expect_error(segment_list(mk(session = c(1, 2))), "must be character")
  expect_error(segment_list(mk(bundle = c(1, 2))), "must be character")
  expect_error(segment_list(mk(db_uuid = c(1, 1))), "must be character")
})

test_that("as_segment_list is idempotent; is_segment_list covers lazy lists", {
  s <- segment_list(mk())
  expect_identical(as_segment_list(s), s)
  expect_true(S7::S7_inherits(as_segment_list(mk()), segment_list))
  expect_true(is_segment_list(s))
  expect_false(is_segment_list(mk()))
  expect_false(is_segment_list(NULL))
})

test_that("dsp properties default to empty and mark an extended list", {
  s <- segment_list(mk())
  expect_equal(s@dsp_function, ""); expect_length(s@dsp_columns, 0)
  expect_false(is_extended_segment_list(s))
  e <- extended_segment_list(mk(), dsp_function = "f0", dsp_columns = "f0_mean")
  expect_true(is_extended_segment_list(e))
  expect_equal(e@dsp_function, "f0")
  expect_false(is_extended_segment_list(mk()))
})

test_that("dropping a required column through [ downcasts to a plain tibble", {
  s <- segment_list(mk())
  out <- s[, setdiff(names(s), "labels")]
  expect_false(S7::S7_inherits(out, segment_list))
  expect_s3_class(out, "tbl_df")
})
