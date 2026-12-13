# T4: corp[i, j] selection semantics, `[<-`, connection lifecycle.

test_that(".full_match anchors names but leaves the wildcard alone", {
  expect_equal(.full_match(".*"), ".*")
  expect_equal(.full_match("0000"), "^(0000)$")
  expect_true(grepl(.full_match("00.*"), "0001"))
  expect_false(grepl(.full_match("000"), "0000"))
})

test_that("corp[session, ] and corp[, bundle] select by full name", {
  corp <- create_shared_ae_corpus()
  all <- corp[, ]
  expect_equal(nrow(all), 7)
  one <- corp["0000", ]
  expect_equal(nrow(one), 7)
  expect_equal(nrow(corp[, "msajc003"]), 1)
  expect_equal(nrow(corp["0000", "msajc0.*"]), nrow(corp[, "msajc0.*"]))
  expect_equal(nrow(corp[, "msajc00"]), 0)   # anchored: no prefix match
})

test_that("a single index is a session if one matches, otherwise a bundle", {
  corp <- create_shared_ae_corpus()
  expect_equal(nrow(corp["0000"]), 7)
  expect_equal(nrow(corp["msajc003"]), 1)
})

test_that("no match warns and returns an empty bundle_list", {
  corp <- create_shared_ae_corpus()
  expect_message(r <- corp[, "nope"], "No bundles match")
  expect_equal(nrow(r), 0)
})

test_that("`[<-` rejects values that are neither metadata nor media", {
  corp <- create_isolated_ae_corpus()
  expect_error(corp["0000", "msajc003"] <- 1, "named list")
  expect_error(corp["0000", "msajc003"] <- NULL, "named list")
  expect_silent(corp["0000", ] <- list())          # explicit no-op
})

test_that("metadata assigned through `[<-` is readable and scoped to the selection", {
  corp <- create_isolated_ae_corpus()
  corp["0000", "msajc003"] <- list(Age = 31, Gender = "F")
  m <- get_metadata(corp)
  expect_equal(m$Age[m$bundle == "msajc003"], 31)
  expect_true(all(is.na(m$Age[m$bundle != "msajc003"])))
})

test_that("connection is reused, closed on request, and reopened lazily", {
  corp <- create_isolated_ae_corpus()
  c1 <- get_or_create_connection(corp)
  expect_true(DBI::dbIsValid(c1))
  expect_identical(get_or_create_connection(corp), c1)
  expect_identical(get_corpus_connection(corp), c1)
  close_connection(corp)
  expect_false(DBI::dbIsValid(c1))
  c2 <- get_or_create_connection(corp)
  expect_true(DBI::dbIsValid(c2))
  close_connection(corp); close_connection(corp)   # idempotent
})

test_that("a missing cache file aborts with a rebuild hint", {
  corp <- create_isolated_ae_corpus()
  close_connection(corp)
  unlink(file.path(corp@basePath, "ae_emuDBcache.sqlite"))
  expect_error(get_or_create_connection(corp), "Cache file not found")
})

test_that("get_handle builds an emuDBhandle with the live connection", {
  corp <- create_shared_ae_corpus()
  h <- get_handle(corp)
  expect_s3_class(h, "emuDBhandle")
  expect_equal(h$dbName, "ae")
  expect_true(DBI::dbIsValid(h$connection))
})

test_that("summary and glimpse of a corpus run", {
  corp <- create_shared_ae_corpus()
  expect_no_error(suppressMessages(utils::capture.output(summary(corp))))
  expect_no_error(suppressMessages(utils::capture.output(dplyr::glimpse(corp))))
})
