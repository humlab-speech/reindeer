# T4: .onLoad registers the S3 hooks the S7 classes rely on. Each is a
# separate regression: a missing one shows up as a silent fall-through to the
# tibble/data.frame method, not as an error.

has_s3 <- function(generic, cls, pkg = NULL) {
  !is.null(utils::getS3method(generic, cls, optional = TRUE,
                              envir = if (is.null(pkg)) asNamespace("reindeer") else asNamespace(pkg)))
}

test_that("lazy_segment_list data-access methods are registered", {
  for (g in c("dim", "length", "names", "[", "[[", "$", "head", "tail", "as.data.frame"))
    expect_true(has_s3(g, "reindeer::lazy_segment_list"), info = g)
})

test_that("dplyr verbs on lazy_segment_list are registered", {
  for (g in c("filter", "mutate", "select", "arrange", "slice", "rename", "distinct", "transmute"))
    expect_true(has_s3(g, "reindeer::lazy_segment_list", "dplyr"), info = g)
  expect_true(has_s3("collect", "reindeer::lazy_segment_list", "dplyr"))
})

test_that("pillar glimpse and vctrs hooks are registered", {
  for (cls in c("reindeer::corpus", "reindeer::segment_list", "reindeer::lazy_segment_list"))
    expect_true(has_s3("glimpse", cls, "pillar"), info = cls)
  expect_true(has_s3("vec_proxy", "reindeer::segment_list", "vctrs"))
  expect_true(has_s3("vec_restore", "reindeer::segment_list", "vctrs"))
  expect_true(has_s3("[", "reindeer::segment_list"))
})

test_that("print/summary of the S7 classes reach the reindeer methods, not the tibble ones", {
  corp <- create_shared_ae_corpus()
  seg <- collect(query(corp, "Phonetic == n"))
  # the reindeer headers go through cli, i.e. messages
  msgs <- function(x) paste(testthat::capture_messages(suppressWarnings(utils::capture.output(print(x)))), collapse = "")
  expect_match(msgs(corp), "corpus")
  expect_match(msgs(seg), "segment_list")
  expect_match(msgs(query(corp, "Phonetic == n")), "lazy", ignore.case = TRUE)
})

test_that("dplyr verbs keep the segment_list class end to end", {
  seg <- collect(query(create_shared_ae_corpus(), "Phonetic == n"))
  out <- dplyr::filter(seg, end - start > 0)
  expect_true(S7::S7_inherits(out, segment_list))
  expect_true(S7::S7_inherits(dplyr::arrange(seg, start), segment_list))
})
