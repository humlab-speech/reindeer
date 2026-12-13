# Structural invariants every query()/scout()/move_to() result must satisfy.
# Used instead of eyeballing columns in each test.
expect_valid_segment_list <- function(x, label = "result") {
  testthat::expect_true(S7::S7_inherits(x, reindeer::segment_list), info = label)
  need <- c("labels", "start", "end", "db_uuid", "session", "bundle",
            "start_item_id", "end_item_id", "level", "type",
            "sample_start", "sample_end", "sample_rate")
  testthat::expect_true(all(need %in% names(x)), info = paste(label, ": missing",
                        paste(setdiff(need, names(x)), collapse = ",")))
  if (!all(need %in% names(x))) return(invisible(FALSE))
  testthat::expect_type(x$start, "double"); testthat::expect_type(x$end, "double")
  testthat::expect_type(x$labels, "character")
  testthat::expect_false(anyNA(x$session), info = label)
  testthat::expect_false(anyNA(x$bundle), info = label)
  testthat::expect_false(anyNA(x$level), info = label)
  if (nrow(x) == 0) return(invisible(TRUE))
  timed <- !is.na(x$start) & !is.na(x$end)
  # Events follow emuR: a point in time, so `end` is 0 and carries no duration.
  seg <- timed & x$type != "EVENT"
  testthat::expect_true(all(x$end[seg] >= x$start[seg]), info = paste(label, ": end < start"))
  testthat::expect_true(all(x$end[timed & x$type == "EVENT"] == 0), info = paste(label, ": event end != 0"))
  testthat::expect_true(all(x$start[timed] >= 0), info = paste(label, ": negative start"))
  sr <- !is.na(x$sample_rate) & timed & !is.na(x$sample_start)
  if (any(sr)) {
    ms <- x$sample_start[sr] / x$sample_rate[sr] * 1000
    testthat::expect_true(all(abs(ms - x$start[sr]) < 1), info = paste(label, ": sample_start/rate != start"))
  }
  testthat::expect_true(all(x$sample_rate[!is.na(x$sample_rate)] > 0), info = label)
  invisible(TRUE)
}
