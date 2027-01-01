# Parity with emuR::query(), on the `ae` demo corpus and on the synthetic
# corpus (helper-synthetic.R). Known mismatches are rows of
# fixtures/eql_known_failures.csv (set, query, work package); they are skipped
# by name, never dropped, and a fix deletes its rows (dev/REINDEER_TEST_EXPANSION_PLAN.md).
known_failures <- function() {
  utils::read.csv(testthat::test_path("fixtures", "eql_known_failures.csv"),
                  stringsAsFactors = FALSE)
}

run_parity <- function(corp, set) {
  kf <- known_failures()
  skip <- kf$q[kf$set == set]
  for (q in setdiff(names(eql_golden(set)), skip)) expect_eql_parity(corp, q, set = set)
}

test_that("EQL results match emuR on ae (unsorted, 1e-9)", {
  skip_if_no_emuR()
  run_parity(create_shared_ae_corpus(), "queries")
})

test_that("EQL results match emuR on the synthetic corpus", {
  skip_if_no_emuR()
  skip_if_not_installed("digest")
  skip_on_os("windows")  # md5 of JSON differs by line endings; golden is generated on unix
  corp <- create_shared_syn_corpus()
  expect_identical(syn_corpus_digest(corp@basePath), eql_golden_syn_digest(),
                   info = "synthetic corpus builder changed: rerun tools/make-eql-golden.R")
  run_parity(corp, "syn")
})

test_that("every known failure still fails, and names a golden case", {
  skip_if_no_emuR()
  kf <- known_failures()
  for (set in c("queries", "syn")) {
    corp <- if (set == "queries") create_shared_ae_corpus() else create_shared_syn_corpus()
    ks <- kf[kf$set == set, ]
    expect_true(all(ks$q %in% names(eql_golden(set))))
    # A fixed bug must leave the ledger: this fails when a listed query passes.
    for (q in ks$q) {
      expect_gt(length(eql_parity_problems(corp, q, set = set)), 0L, label = q)
    }
  }
})

for (w in unique(known_failures()$wp)) {
  local({
    w <- w
    test_that(paste("parity:", w), {
      skip(sprintf("%s (%d queries, fixtures/eql_known_failures.csv)", w,
                   sum(known_failures()$wp == w)))
    })
  })
}
