# T4: session/bundle listing from the cache and from the filesystem fallback
# must agree, including when there is nothing to list.

handle <- function(path) list(basePath = path, dbName = "ae")

test_that("cache and filesystem listings agree", {
  corp <- create_isolated_ae_corpus()
  from_cache <- list(s = .list_sessions(corp), b = .list_bundles(corp))
  nocache <- withr::local_tempdir()
  file.copy(corp@basePath, nocache, recursive = TRUE)
  copy <- file.path(nocache, basename(corp@basePath))
  unlink(list.files(copy, pattern = "cache", full.names = TRUE))
  h <- handle(copy)
  expect_equal(.list_sessions(h)$name, from_cache$s$name)
  fb <- .list_bundles(h)
  expect_equal(sort(paste(fb$session, fb$name)), sort(paste(from_cache$b$session, from_cache$b$name)))
})

test_that("session filter works on the cache and on the filesystem", {
  corp <- create_isolated_ae_corpus()
  ses <- .list_sessions(corp)$name[1]
  b <- .list_bundles(corp, session = ses)
  expect_true(all(b$session == ses)); expect_gt(nrow(b), 0)
  expect_equal(nrow(.list_bundles(corp, session = "nope")), 0)
  expect_equal(names(.list_bundles(corp, session = "nope")), c("session", "name"))
  h <- handle(corp@basePath)   # cache exists: handle path through sqlite
  expect_equal(.list_bundles(h, session = ses)$name, b$name)
})

test_that("an empty filesystem listing still has session and name columns", {
  d <- file.path(withr::local_tempdir(), "x_emuDB"); dir.create(d)
  h <- list(basePath = d, dbName = "x")
  expect_equal(nrow(.list_sessions(h)), 0)
  expect_equal(names(.list_sessions(h)), "name")
  expect_equal(names(.list_bundles(h)), c("session", "name"))
})

test_that("perspectives and track definitions come from the DBconfig", {
  corp <- create_shared_ae_corpus()
  expect_true("default" %in% .list_perspectives(corp)$name)
  tr <- .list_ssffTrackDefinitions(corp)
  expect_equal(names(tr), c("name", "columnName", "fileExtension"))
  expect_equal(.get_ssff_tracks_in_use(list()), character(0))
  expect_equal(.get_ssff_tracks_in_use(list(ssffTrackDefinitions = list(list(name = "fm")))), "fm")
})

test_that(".check_db_handle accepts corpus and handle-likes, rejects others", {
  corp <- create_shared_ae_corpus()
  expect_true(.check_db_handle(corp))
  expect_true(.check_db_handle(handle("/x")))
  expect_error(.check_db_handle(1), "Expected a corpus")
  expect_error(.check_db_handle(list(a = 1)), "Expected a corpus")
  expect_error(.extract_basePath_dbName(1), "corpus or emuDBhandle")
})

test_that("peek_signals lists existing media files only", {
  corp <- create_isolated_ae_corpus()
  sig <- peek_signals(corp)
  expect_equal(names(sig), c("session", "bundle", "name", "extension", "full_path"))
  expect_true(all(file.exists(sig$full_path)))
  expect_equal(nrow(sig), nrow(.list_bundles(corp)))
  expect_equal(nrow(peek_signals(corp, extension = "nonexistent")), 0)
  expect_error(peek_signals("x"), "must be a")
  file.remove(sig$full_path[1])
  expect_equal(nrow(peek_signals(corp)), nrow(sig) - 1L)
})
