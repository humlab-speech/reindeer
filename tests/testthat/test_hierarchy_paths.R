# T3: hierarchy path finding on pure link lists (no corpus needed). The shapes
# mirror the synthetic corpus: a diamond (Syl has two parents), a many-to-many
# link and a branch.
H <- function(...) {
  l <- list(...)
  list(links = lapply(l, function(x) list(type = x[1], super = x[2], sub = x[3])))
}
hier <- H(c("ONE_TO_MANY", "Utt", "Phrase"), c("ONE_TO_MANY", "Phrase", "Word"),
          c("ONE_TO_MANY", "Word", "Syl"), c("ONE_TO_MANY", "Syl", "Seg"),
          c("MANY_TO_MANY", "Seg", "Phon"), c("ONE_TO_MANY", "Syl", "Tone"),
          c("ONE_TO_MANY", "Utt", "Foot"), c("ONE_TO_MANY", "Foot", "Syl"))

test_that("same level is a trivial path", {
  p <- find_dominance_path(hier, "Word", "Word")
  expect_equal(p$path, "Word")
  expect_length(p$directions, 0)
  expect_true(can_dominate(hier, "Word", "Word"))
})

test_that("direct links give a one-hop path in the right direction", {
  expect_equal(find_dominance_path(hier, "Word", "Syl")$directions, "down")
  expect_equal(find_dominance_path(hier, "Syl", "Word")$directions, "up")
  expect_equal(find_dominance_path(hier, "Seg", "Phon")$directions, "down")  # M:N
  expect_equal(find_dominance_path(hier, "Phon", "Seg")$directions, "up")
})

test_that("the diamond takes a shortest route, and every hop is a real link", {
  p <- find_dominance_path(hier, "Utt", "Syl")
  expect_equal(p$path, c("Utt", "Foot", "Syl"))   # 2 hops via Foot beats 3 via Word
  expect_equal(p$directions, c("down", "down"))
  expect_length(p$directions, length(p$path) - 1L)
})

test_that("multi-hop paths are consistent for every pair of levels", {
  lv <- unique(unlist(lapply(hier$links, function(l) c(l$super, l$sub))))
  for (a in lv) for (b in lv) {
    p <- find_dominance_path(hier, a, b)
    expect_gt(length(p$path), 0)                          # connected graph
    expect_equal(p$path[1], a)
    expect_equal(p$path[length(p$path)], b)
    expect_length(p$directions, length(p$path) - 1L)
    expect_equal(length(find_dominance_path(hier, b, a)$path), length(p$path))  # symmetric length
  }
})

test_that("siblings are connected through a mixed up/down path", {
  p <- find_dominance_path(hier, "Tone", "Seg")
  expect_equal(p$path, c("Tone", "Syl", "Seg"))
  expect_equal(p$directions, c("up", "down"))
  expect_equal(length(unique(p$directions)), 2L)   # why move_to() refuses these
})

test_that("unknown level or disconnected graph: empty path, can_dominate FALSE", {
  expect_length(find_dominance_path(hier, "Utt", "Nope")$path, 0)
  expect_false(can_dominate(hier, "Utt", "Nope"))
  expect_false(can_dominate(hier, "Nope", "Utt"))
  iso <- H(c("ONE_TO_MANY", "A", "B"), c("ONE_TO_MANY", "C", "D"))
  expect_false(can_dominate(iso, "A", "D"))
  expect_true(can_dominate(iso, "A", "B"))
})

test_that("a cyclic link list terminates", {
  cyc <- H(c("ONE_TO_MANY", "A", "B"), c("ONE_TO_MANY", "B", "C"), c("ONE_TO_MANY", "C", "A"))
  p <- find_dominance_path(cyc, "A", "C")
  expect_equal(p$path[c(1, length(p$path))], c("A", "C"))
  expect_false(can_dominate(cyc, "A", "Z"))
})

test_that("get_hierarchy_info reads links from _DBconfig.json and aborts when there are none", {
  corp <- create_shared_ae_corpus()
  h <- get_hierarchy_info(corp@basePath)
  expect_true(all(vapply(h$links, function(l) all(c("type", "super", "sub") %in% names(l)), TRUE)))
  expect_true(can_dominate(h, "Word", "Phonetic"))
  d <- withr::local_tempdir()
  cfg <- jsonlite::read_json(file.path(corp@basePath, "ae_DBconfig.json"))
  cfg$linkDefinitions <- list()
  jsonlite::write_json(cfg, file.path(d, "x_DBconfig.json"), auto_unbox = TRUE)
  expect_error(get_hierarchy_info(d), "No linkDefinitions", class = "reindeer_query_error")
})
