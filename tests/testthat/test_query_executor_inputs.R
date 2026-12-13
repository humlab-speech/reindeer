# T3: query() input handling (corpus object, path, legacy attrs), error paths
# and the laziness contract. No emuR needed.

# the sqlite cache exists only once the corpus has been loaded
ae_path <- function() { create_shared_ae_corpus(); get_shared_ae_path() }

test_that("query() accepts a path to the emuDB directory", {
  p <- ae_path()
  res <- query(p, "Phonetic == n", lazy = FALSE)
  expect_gt(nrow(res), 0)
  expect_equal(nrow(res), nrow(query(create_shared_ae_corpus(), "Phonetic == n", lazy = FALSE)))
})

test_that("query() accepts a legacy object carrying basePath/dbName attributes", {
  p <- ae_path()
  h <- structure(list(), basePath = dirname(p), dbName = sub("_emuDB$", "", basename(p)))
  # basePath here is the parent of the db dir; cache lives inside the db dir
  h2 <- structure(list(), basePath = p, dbName = sub("_emuDB$", "", basename(p)))
  res <- query(h2, "Phonetic == n", lazy = FALSE)
  expect_gt(nrow(res), 0)
  expect_error(query(h, "Phonetic == n"), class = "reindeer_query_error")
})

test_that("legacy attribute object without basePath/dbName aborts classed", {
  expect_error(query(structure(list(), basePath = NULL), "Phonetic == n"),
               "missing basePath", class = "reindeer_query_error")
})

test_that("missing sqlite cache aborts classed, for path and corpus", {
  d <- file.path(withr::local_tempdir(), "nope_emuDB"); dir.create(d)
  expect_error(query(d, "A == b"), "SQLite database not found", class = "reindeer_query_error")
  h <- structure(list(), basePath = d, dbName = "nope")
  expect_error(query(h, "A == b"), "SQLite database not found", class = "reindeer_query_error")
})

test_that("legacy <name>_emuDB.sqlite file name is found", {
  p <- ae_path()
  tmp <- file.path(withr::local_tempdir(), "ae_emuDB"); dir.create(tmp)
  file.copy(file.path(p, "ae_emuDBcache.sqlite"), file.path(tmp, "ae_emuDB.sqlite"))
  res <- query(tmp, "Phonetic == n", lazy = FALSE)
  expect_gt(nrow(res), 0)
})

test_that("lazy query runs no SQL until collect()", {
  corp <- create_shared_ae_corpus()
  lz <- query(corp, "Phonetic == n")
  expect_true(S7::S7_inherits(lz, lazy_segment_list))
  expect_false(lz@.state$materialized)
  seg <- collect(lz)
  expect_true(S7::S7_inherits(seg, segment_list))
  expect_gt(nrow(seg), 0)
})

test_that("session_pattern / bundle_pattern restrict results; unknown option aborts", {
  corp <- create_shared_ae_corpus()
  all <- collect(query(corp, "Phonetic == n"))
  one <- collect(query(corp, "Phonetic == n", bundle_pattern = "^msajc003$"))
  expect_true(all(one$bundle == "msajc003"))
  expect_lt(nrow(one), nrow(all))
  none <- collect(query(corp, "Phonetic == n", session_pattern = "^zzz$"))
  expect_equal(nrow(none), 0)
  expect_error(query(corp, "Phonetic == n", bogus = 1), class = "reindeer_query_error")
})

test_that("unknown level gives an empty result, not a crash", {
  corp <- create_shared_ae_corpus()
  expect_equal(nrow(query(corp, "NoSuchLevel == x", lazy = FALSE)), 0)
})
