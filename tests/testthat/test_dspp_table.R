# T6: the shipped DSPP norm table and the recompute path that produced it.

test_that("the shipped DSPP table has the expected shape", {
  d <- dspp_metadataParameters_dt()
  expect_gt(nrow(d), 0)
  expect_true(all(c("Age", "Gender") %in% names(d)))
  expect_false(anyNA(d$Age))
  expect_setequal(setdiff(levels(factor(d$Gender)), NA), c("Female", "Male", "Unspecified"))
  expect_equal(anyDuplicated(d[, c("Age", "Gender")]), 0L)
})

# Known drift: the shipped table was not built from the current xlsx (values differ
# by a few Hz, e.g. maxF 466 vs 460). Only structure is asserted until the
# maintainers decide which one is the reference; see dev/REINDEER_TEST_EXPANSION_PLAN.md.
test_that("recomputing from data-raw gives the same columns and the same Age x Gender grid", {
  skip_if_not_installed("openxlsx")
  src <- test_path("..", "..", "data-raw", "default_parameters.xlsx")
  skip_if_not(file.exists(src), "data-raw not available (installed package)")
  old <- setwd(test_path("..", ".."))
  on.exit(setwd(old))
  fresh <- as.data.frame(dspp_metadataParameters_dt(recompute = TRUE))
  shipped <- as.data.frame(dspp_metadataParameters_dt())
  expect_setequal(names(fresh), names(shipped))
  key <- function(x) sort(paste(x$Age, x$Gender))
  expect_equal(key(fresh), key(shipped))
})

test_that("recompute from outside the source root aborts clearly", {
  skip_if_not_installed("openxlsx")
  old <- setwd(withr::local_tempdir()); on.exit(setwd(old))
  expect_error(dspp_metadataParameters_dt(recompute = TRUE), "not found")
})
