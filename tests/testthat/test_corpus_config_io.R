# T4: _DBconfig.json load/store, cache invalidation and the level/link helpers.

iso_cfg <- function() {
  corp <- create_isolated_ae_corpus()
  list(corp = corp, path = file.path(corp@basePath, "ae_DBconfig.json"))
}

test_that("load_DBconfig accepts a path, a corpus and a handle-like list", {
  x <- iso_cfg()
  a <- load_DBconfig(x$corp@basePath)
  b <- load_DBconfig(x$corp)
  c <- load_DBconfig(list(basePath = x$corp@basePath))
  expect_equal(a$name, "ae"); expect_equal(b$name, "ae"); expect_equal(c$name, "ae")
  expect_error(load_DBconfig(42), "basePath")
})

test_that("load_DBconfig aborts when there is no config file", {
  expect_error(load_DBconfig(withr::local_tempdir()), "No DBconfig file")
})

test_that("an edit on disk is picked up (cache keyed on mtime)", {
  x <- iso_cfg()
  expect_equal(load_DBconfig(x$corp)$name, "ae")
  cfg <- jsonlite::read_json(x$path)
  cfg$name <- "ae"; cfg$mediafileExtension <- "xyz"
  jsonlite::write_json(cfg, x$path, auto_unbox = TRUE, pretty = TRUE, null = "null")
  Sys.setFileTime(x$path, Sys.time() + 5)
  expect_equal(load_DBconfig(x$corp)$mediafileExtension, "xyz")
})

test_that("store_DBconfig round-trips and preserves unknown top-level fields", {
  x <- iso_cfg()
  cfg <- load_DBconfig(x$corp); attr(cfg, "mtime") <- NULL
  cfg$myExtension <- list(note = "keep me", n = 3)
  store_DBconfig(x$corp, cfg)
  back <- load_DBconfig(x$corp)
  expect_equal(back$myExtension$note, "keep me")
  expect_equal(back$myExtension$n, 3)
  expect_equal(length(back$levelDefinitions), length(cfg$levelDefinitions))
  expect_equal(back$linkDefinitions, cfg$linkDefinitions)
})

test_that("store_DBconfig invalidates the cache without needing an mtime change", {
  x <- iso_cfg()
  cfg <- load_DBconfig(x$corp); attr(cfg, "mtime") <- NULL
  cfg$mediafileExtension <- "flac"
  store_DBconfig(x$corp, cfg)
  expect_equal(load_DBconfig(x$corp)$mediafileExtension, "flac")
})

test_that("store_DBconfig refuses a config that breaks the schema and leaves the file alone", {
  x <- iso_cfg()
  before <- readLines(x$path)
  cfg <- load_DBconfig(x$corp); attr(cfg, "mtime") <- NULL
  cfg$levelDefinitions <- "not a list"
  expect_error(store_DBconfig(x$corp, cfg))
  expect_identical(readLines(x$path), before)
})

test_that("store_DBconfig with an explicit basePath derives the name from the folder", {
  x <- iso_cfg()
  cfg <- load_DBconfig(x$corp); attr(cfg, "mtime") <- NULL
  store_DBconfig(NULL, cfg, basePath = x$corp@basePath)
  expect_true(file.exists(x$path))
  expect_error(store_DBconfig(1, cfg), "Cannot extract basePath")
})

test_that("level and attribute lookups", {
  corp <- create_shared_ae_corpus()
  # ae has an attribute `Text` on Word and a level `Text`; first definition wins, as in emuR
  expect_equal(get_levelNameForAttributeName(corp, "Text"), "Word")
  expect_equal(get_levelNameForAttributeName(corp, "Phonetic"), "Phonetic")
  expect_null(get_levelNameForAttributeName(corp, "NoSuchAttr"))
  expect_true(all(c("Phonetic", "Word", "Syllable") %in% get_allAttributeNames(corp)))
  expect_equal(get_levelDefinition(corp, "Phonetic")$type, "SEGMENT")
  expect_null(get_levelDefinition(corp, "Nope"))
})

test_that("link helpers", {
  corp <- create_shared_ae_corpus()
  schema <- load_DBconfig(corp)
  expect_true("Syllable" %in% get_linkLevelChildrenNames(schema, "Word"))
  expect_length(get_linkLevelChildrenNames(schema, "Phonetic"), 0)
  expect_length(get_linkLevelChildrenNames(list(linkDefinitions = list()), "Word"), 0)
  expect_equal(expand_linkPath("A"), list())
  expect_equal(expand_linkPath(c("A", "B", "C")), list(c("A", "B", "C"), c("A", "B")))
})

test_that("paths connecting levels work in both directions", {
  corp <- create_shared_ae_corpus()
  down <- get_hierPathsConnectingLevels(corp, "Word", "Phonetic")
  up <- get_hierPathsConnectingLevels(corp, "Phonetic", "Word")
  expect_gt(length(down), 0)
  expect_equal(length(down), length(up))
  expect_length(get_hierPathsConnectingLevels(corp, "Word", "Nope"), 0)
})

test_that("find_segmentLevels returns the time-bearing levels below an attribute", {
  corp <- create_shared_ae_corpus()
  expect_true("Phonetic" %in% find_segmentLevels(corp, "Word"))
  expect_length(find_segmentLevels(corp, "Phonetic"), 0)
})
