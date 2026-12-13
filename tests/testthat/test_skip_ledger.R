test_that("no skip() names a work package that a status table marks done", {
  root <- test_path("..", "..")
  plans <- file.path(root, "dev", c("REINDEER_TEST_EXPANSION_PLAN.md", "REINDEER_WAY_FORWARD_3.2.md"))
  skip_if_not(all(file.exists(plans)), "dev/ plans not available (installed package)")
  ids <- function(x) unlist(regmatches(x, gregexpr("\\b[A-Z][0-9]+(\\.[0-9]+)?\\b", x)))
  done <- character()
  for (p in plans) {
    rows <- grep("^\\|[^|]*\\|\\s*done", readLines(p), value = TRUE)
    done <- c(done, ids(sub("^\\|([^|]*)\\|.*", "\\1", rows)))
  }
  # a "T1" row done covers "T1.x" skips
  tests <- list.files(test_path(), pattern = "^test.*\\.R$", full.names = TRUE)
  offenders <- character()
  for (f in tests) {
    if (basename(f) == "test_skip_ledger.R") next
    sk <- grep("\\bskip\\(\\s*\"", readLines(f), value = TRUE)
    for (w in ids(sub(".*skip\\(\\s*\"([^\"]*)\".*", "\\1", sk)))
      if (w %in% done || sub("\\..*", "", w) %in% done) offenders <- c(offenders, paste(basename(f), w))
  }
  expect_equal(offenders, character())
})
