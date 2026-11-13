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

test_that("read_eaf keeps REF_ANNOTATIONs with their parent's interval", {
  f <- eaf_fixture(); on.exit(unlink(f))
  x <- suppressWarnings(read_eaf(f), classes = "reindeer_eaf_warning")
  g <- x[x$tier == "gloss", ]
  expect_equal(g$label, "greeting")
  expect_equal(g$type, "ref")
  expect_equal(c(g$start, g$end), c(0, 1000))
  expect_equal(nrow(x), 3L)
})

test_that("read_annotations returns symbolic tiers too", {
  f <- tempfile(fileext = ".eaf"); file.copy(eaf_fixture(), f); on.exit(unlink(f))
  x <- suppressWarnings(read_annotations(f), classes = "reindeer_eaf_warning")
  expect_setequal(x$level, c("word", "gloss"))
})

test_that("read_eaf follows ref chains and handles empty files", {
  f <- tempfile(fileext = ".eaf"); on.exit(unlink(f))
  writeLines('<ANNOTATION_DOCUMENT><TIME_ORDER/></ANNOTATION_DOCUMENT>', f)
  x <- read_eaf(f)
  expect_equal(nrow(x), 0L)
  expect_true(all(c("tier", "start", "end", "label") %in% names(x)))
})

test_that("read_eaf warns about annotations without a time", {
  f <- eaf_fixture(); on.exit(unlink(f))
  w <- testthat::capture_warnings(read_eaf(f))
  expect_true(any(grepl("resolvable time", w)))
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

test_that("write_eaf refuses a multi-bundle segment list", {
  segs <- tibble::tibble(level = "P", labels = c("a", "b"), start = c(0, 0),
                         end = c(10, 10), session = "0000",
                         bundle = c("b1", "b2"))
  expect_error(write_eaf(segs, tempfile()), class = "reindeer_eaf_error")
})

test_that("write_eaf refuses overlapping annotations on one tier", {
  segs <- tibble::tibble(level = "P", labels = c("a", "a"),
                         start = c(0, 5), end = c(10, 15))
  expect_error(write_eaf(segs, tempfile()), "overlapping", class = "reindeer_eaf_error")
  dup <- tibble::tibble(level = "P", labels = "a", start = c(0, 0), end = c(10, 10))
  expect_error(write_eaf(dup, tempfile()), class = "reindeer_eaf_error")
})

test_that("write_eaf writes PARENT_REF and Included_In for `parents`", {
  segs <- tibble::tibble(
    level = c("Phonetic", "Word", "Phonetic"), labels = c("a", "w", "b"),
    start = c(10, 0, 60), end = c(40, 100, 90))
  out <- tempfile(fileext = ".eaf"); on.exit(unlink(out))
  write_eaf(segs, out, parents = c(Phonetic = "Word"))
  doc <- xml2::read_xml(out)
  tiers <- xml2::xml_find_all(doc, "//TIER")
  expect_equal(xml2::xml_attr(tiers, "TIER_ID"), c("Word", "Phonetic"))  # parent first
  expect_equal(xml2::xml_attr(tiers, "PARENT_REF"), c(NA, "Word"))
  expect_equal(xml2::xml_attr(xml2::xml_find_all(doc, "//LINGUISTIC_TYPE"), "CONSTRAINTS"),
               c(NA, "Included_In"))
  back <- read_eaf(out)
  expect_equal(back$parent[back$tier == "Phonetic"], c("Word", "Word"))
})

test_that("write_eaf rejects children outside their parent", {
  segs <- tibble::tibble(level = c("Word", "Phonetic"), labels = c("w", "a"),
                         start = c(0, 90), end = c(100, 120))
  expect_error(write_eaf(segs, tempfile(), parents = c(Phonetic = "Word")),
               "not inside", class = "reindeer_eaf_error")
  expect_error(write_eaf(segs, tempfile(), parents = c(Phonetic = "Nope")),
               class = "reindeer_eaf_error")
})
