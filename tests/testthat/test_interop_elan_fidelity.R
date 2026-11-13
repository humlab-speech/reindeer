# ELAN read/write: loss must be loud (WP: EAF fidelity).

eaf_fixture <- function() {
  f <- tempfile(fileext = ".eaf")
  writeLines(c(
    '<ANNOTATION_DOCUMENT><HEADER TIME_UNITS="milliseconds"/><TIME_ORDER>',
    '<TIME_SLOT TIME_SLOT_ID="ts1" TIME_VALUE="0"/>',
    '<TIME_SLOT TIME_SLOT_ID="ts2" TIME_VALUE="1000"/>',
    '<TIME_SLOT TIME_SLOT_ID="ts3"/></TIME_ORDER>',
    '<TIER TIER_ID="word" LINGUISTIC_TYPE_REF="lt">',
    '<ANNOTATION><ALIGNABLE_ANNOTATION ANNOTATION_ID="a1" TIME_SLOT_REF1="ts1" TIME_SLOT_REF2="ts2">',
    '<ANNOTATION_VALUE>hello</ANNOTATION_VALUE></ALIGNABLE_ANNOTATION></ANNOTATION>',
    '<ANNOTATION><ALIGNABLE_ANNOTATION ANNOTATION_ID="a3" TIME_SLOT_REF1="ts2" TIME_SLOT_REF2="ts3">',
    '<ANNOTATION_VALUE>world</ANNOTATION_VALUE></ALIGNABLE_ANNOTATION></ANNOTATION></TIER>',
    '<TIER TIER_ID="gloss" PARENT_REF="word" LINGUISTIC_TYPE_REF="sym">',
    '<ANNOTATION><REF_ANNOTATION ANNOTATION_ID="a2" ANNOTATION_REF="a1">',
    '<ANNOTATION_VALUE>greeting</ANNOTATION_VALUE></REF_ANNOTATION></ANNOTATION></TIER>',
    '</ANNOTATION_DOCUMENT>'), f)
  f
}

test_that("read_eaf warns about dropped REF_ANNOTATIONs", {
  f <- eaf_fixture(); on.exit(unlink(f))
  w <- testthat::capture_warnings(read_eaf(f))
  expect_true(any(grepl("REF_ANNOTATION", w)))
})

test_that("read_eaf warns about unaligned time slots", {
  f <- eaf_fixture(); on.exit(unlink(f))
  w <- testthat::capture_warnings(read_eaf(f))
  expect_true(any(grepl("TIME_VALUE", w)))
})

test_that("write_eaf warns when ms rounding changes boundaries", {
  segs <- tibble::tibble(level = "Phonetic", labels = c("a", "b"),
                         start = c(0, 100.4), end = c(100.4, 200))
  out <- tempfile(fileext = ".eaf"); on.exit(unlink(out))
  expect_warning(write_eaf(segs, out), "rounded", class = "reindeer_eaf_warning")
})

test_that("write_eaf is silent for whole-ms boundaries", {
  segs <- tibble::tibble(level = "Phonetic", labels = "a", start = 0, end = 100)
  out <- tempfile(fileext = ".eaf"); on.exit(unlink(out))
  expect_no_warning(write_eaf(segs, out))
})
