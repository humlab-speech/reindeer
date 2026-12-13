# T4: "JSON first, then cache". After edits, a cache rebuilt from the JSON
# ground truth must give the same metadata and the same query results as the
# live (incrementally updated) cache.

rebuild <- function(corp) {
  close_connection(corp)
  unlink(file.path(corp@basePath, "ae_emuDBcache.sqlite"))
  corpus(corp@basePath)
}

test_that("metadata survives a cache rebuild, for random edits", {
  corp <- create_isolated_ae_corpus()
  set.seed(7)
  bundles <- get_metadata(corp)$bundle
  ses <- get_metadata(corp)$session
  for (k in 1:4) {
    i <- sample(seq_along(bundles), 1)
    corp[ses[i], bundles[i]] <- list(Age = sample(20:60, 1), Gender = sample(c("F", "M"), 1),
                                     Note = paste0("n", k))
  }
  live <- get_metadata(corp)
  fresh <- get_metadata(rebuild(corp))
  cols <- intersect(c("session", "bundle", "Age", "Gender", "Note"), names(live))
  expect_gt(length(cols), 3)
  expect_equal(fresh[order(fresh$session, fresh$bundle), cols],
               live[order(live$session, live$bundle), cols], ignore_attr = TRUE)
})

test_that("metadata is in METADATA.json at bundle level", {
  corp <- create_isolated_ae_corpus()
  corp["0000", "msajc003"] <- list(Age = 44)
  f <- file.path(corp@basePath, "0000_ses", "msajc003_bndl", "METADATA.json")
  expect_true(file.exists(f))
  expect_equal(jsonlite::read_json(f)$Age, 44)
})

test_that("queries give identical results before and after a cache rebuild", {
  corp <- create_isolated_ae_corpus()
  qs <- c("Phonetic == n", "[Phonetic == t -> Phonetic =~ [aeiou]]", "Syllable == S ^ Phonetic == n",
          "Num(Word, Syllable) == 2")
  before <- lapply(qs, function(q) as.data.frame(collect(query(corp, q))))
  fresh <- rebuild(corp)
  after <- lapply(qs, function(q) as.data.frame(collect(query(fresh, q))))
  for (k in seq_along(qs)) {
    expect_equal(after[[k]][, c("labels", "start", "end", "session", "bundle", "level")],
                 before[[k]][, c("labels", "start", "end", "session", "bundle", "level")],
                 info = qs[k])
  }
})

test_that("a rebuilt cache picks up metadata from the JSON files", {
  corp <- create_isolated_ae_corpus()
  corp["0000", "msajc003"] <- list(Age = 40)
  fresh <- rebuild(corp)
  m <- get_metadata(fresh)
  expect_equal(m$Age[m$bundle == "msajc003"], 40)
})
