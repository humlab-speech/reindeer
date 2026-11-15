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

test_that("read_eaf interpolates unaligned slots, flags them, and orders siblings", {
  f <- tempfile(fileext = ".eaf"); on.exit(unlink(f))
  writeLines(c(
    '<ANNOTATION_DOCUMENT><HEADER/><TIME_ORDER>',
    '<TIME_SLOT TIME_SLOT_ID="t1" TIME_VALUE="0"/><TIME_SLOT TIME_SLOT_ID="t2"/>',
    '<TIME_SLOT TIME_SLOT_ID="t3" TIME_VALUE="100"/></TIME_ORDER>',
    '<TIER TIER_ID="w" LINGUISTIC_TYPE_REF="l">',
    '<ANNOTATION><ALIGNABLE_ANNOTATION ANNOTATION_ID="a1" TIME_SLOT_REF1="t1" TIME_SLOT_REF2="t2"><ANNOTATION_VALUE>x</ANNOTATION_VALUE></ALIGNABLE_ANNOTATION></ANNOTATION>',
    '<ANNOTATION><ALIGNABLE_ANNOTATION ANNOTATION_ID="a2" TIME_SLOT_REF1="t2" TIME_SLOT_REF2="t3"><ANNOTATION_VALUE>y</ANNOTATION_VALUE></ALIGNABLE_ANNOTATION></ANNOTATION></TIER>',
    '<TIER TIER_ID="s" PARENT_REF="w" LINGUISTIC_TYPE_REF="sym">',
    '<ANNOTATION><REF_ANNOTATION ANNOTATION_ID="r2" ANNOTATION_REF="a1" PREVIOUS_ANNOTATION="r1"><ANNOTATION_VALUE>B</ANNOTATION_VALUE></REF_ANNOTATION></ANNOTATION>',
    '<ANNOTATION><REF_ANNOTATION ANNOTATION_ID="r1" ANNOTATION_REF="a1"><ANNOTATION_VALUE>A</ANNOTATION_VALUE></REF_ANNOTATION></ANNOTATION></TIER>',
    '</ANNOTATION_DOCUMENT>'), f)
  expect_warning(x <- read_eaf(f), "interpolated", class = "reindeer_eaf_warning")
  w <- x[x$tier == "w", ]
  expect_equal(w$end[1], 50)
  expect_equal(w$time_source, c("interpolated", "interpolated"))
  s <- x[x$tier == "s", ]
  expect_equal(s$seq[match(c("A", "B"), s$label)], 1:2)
  expect_equal(s$time_source, c("interpolated", "interpolated"))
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

test_that("write_eaf informs once about ms rounding, warns on collapse", {
  segs <- tibble::tibble(level = "Phonetic", labels = c("a", "b"),
                         start = c(0, 100.4), end = c(100.4, 200))
  out <- tempfile(fileext = ".eaf"); on.exit(unlink(out))
  rlang::reset_message_verbosity("reindeer_eaf_rounding")
  expect_message(write_eaf(segs, out), "rounded")
  expect_no_message(write_eaf(segs, out))
  tiny <- tibble::tibble(level = "P", labels = "a", start = 10.1, end = 10.3)
  expect_warning(write_eaf(tiny, out), "collapsed", class = "reindeer_eaf_warning")
})

test_that("write_eaf gives every annotation its own time slots", {
  segs <- tibble::tibble(level = c("A", "A", "B"), labels = c("x", "y", "z"),
                         start = c(0, 100, 0), end = c(100, 200, 100))
  out <- tempfile(fileext = ".eaf"); on.exit(unlink(out))
  write_eaf(segs, out)
  doc <- xml2::read_xml(out)
  anns <- xml2::xml_find_all(doc, "//ALIGNABLE_ANNOTATION")
  refs <- c(xml2::xml_attr(anns, "TIME_SLOT_REF1"), xml2::xml_attr(anns, "TIME_SLOT_REF2"))
  expect_false(anyDuplicated(refs) > 0)
  vals <- as.numeric(xml2::xml_attr(xml2::xml_find_all(doc, "//TIME_SLOT"), "TIME_VALUE"))
  expect_false(is.unsorted(vals))
  expect_equal(length(xml2::xml_find_all(doc, "//CONSTRAINT")), 4L)
})

test_that("write_eaf drops duplicate rows from many-to-many results", {
  segs <- tibble::tibble(level = "P", labels = c("a", "a", "b"),
                         start = c(0, 0, 50), end = c(50, 50, 90))
  out <- tempfile(fileext = ".eaf"); on.exit(unlink(out))
  write_eaf(segs, out)
  expect_equal(nrow(read_eaf(out)), 2L)
})

test_that("write_eaf output validates against the EAF 3.0 schema", {
  skip_on_cran()
  xsd <- tempfile(fileext = ".xsd"); on.exit(unlink(xsd), add = TRUE)
  ok <- tryCatch({
    suppressWarnings(utils::download.file(
      "https://www.mpi.nl/tools/elan/EAFv3.0.xsd", xsd, quiet = TRUE))
    TRUE
  }, error = function(e) FALSE)
  skip_if_not(ok, "EAF XSD not reachable")
  segs <- tibble::tibble(
    level = c("Word", "Phonetic"), labels = c("w", "a"),
    start = c(0, 10), end = c(100, 40))
  out <- tempfile(fileext = ".eaf"); on.exit(unlink(out), add = TRUE)
  write_eaf(segs, out, media_url = "a.wav", parents = c(Phonetic = "Word"))
  res <- xml2::xml_validate(xml2::read_xml(out), xml2::read_xml(xsd))
  expect_true(res, info = paste(attr(res, "errors"), collapse = "; "))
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

test_that(".eaf_derive_parents follows DBconfig links to the nearest written level", {
  skip_if_no_emuR()
  db <- demo_corpus()@basePath
  p <- .eaf_derive_parents(db, c("Word", "Syllable", "Phonetic", "Foot"))
  expect_equal(p, c(Syllable = "Word", Phonetic = "Syllable"))
  expect_equal(.eaf_derive_parents(db, "Phonetic"), character())
})

test_that("write_eaf takes the hierarchy from a segment_list's corpus", {
  skip_if_no_emuR()
  p <- collect(query(demo_corpus(), "Phonetic =~ .*"))
  p <- p[p$bundle == p$bundle[1], ]
  par <- p[1, ]
  par$level <- "Syllable"; par$labels <- "S"
  par$start <- min(p$start) - 1; par$end <- max(p$end) + 1
  both <- rbind(par, p)
  expect_true(S7::S7_inherits(both, segment_list))
  out <- tempfile(fileext = ".eaf"); on.exit(unlink(out))
  suppressMessages(write_eaf(both, out))
  back <- read_eaf(out)
  expect_equal(unique(back$parent[back$tier == "Phonetic"]), "Syllable")
  # an explicit empty `parents` forces flat tiers
  suppressMessages(write_eaf(both, out, parents = character()))
  expect_true(all(is.na(read_eaf(out)$parent)))
})

test_that("write_annotations splits a multi-bundle list into one file per bundle", {
  segs <- tibble::tibble(level = "P", labels = c("a", "b"), start = c(0, 0),
                         end = c(10, 10), session = "0000", bundle = c("b1", "b2"))
  d <- tempfile(); dir.create(d); on.exit(unlink(d, recursive = TRUE))
  expect_error(write_annotations(segs, d), "format")
  f <- write_annotations(segs, d, format = "eaf")
  expect_equal(basename(f), c("b1.eaf", "b2.eaf"))
  expect_equal(read_eaf(f[2])$label, "b")
  g <- write_annotations(segs, d, format = "TextGrid")
  expect_equal(basename(g), c("b1.TextGrid", "b2.TextGrid"))
  segs$session[2] <- "0001"; segs$bundle[2] <- "b1"
  expect_error(write_annotations(segs, d, format = "eaf"), "repeat")
})

test_that("an EAF carrying sample properties validates against the schema", {
  skip_on_cran(); skip_if_no_emuR()
  xsd <- tempfile(fileext = ".xsd"); on.exit(unlink(xsd), add = TRUE)
  ok <- tryCatch({
    suppressWarnings(utils::download.file(
      "https://www.mpi.nl/tools/elan/EAFv3.0.xsd", xsd, quiet = TRUE)); TRUE
  }, error = function(e) FALSE)
  skip_if_not(ok, "EAF XSD not reachable")
  src <- collect(query(demo_corpus(), "Phonetic =~ .*"))
  src <- src[src$bundle == src$bundle[1], ]
  out <- tempfile(fileext = ".eaf"); on.exit(unlink(out), add = TRUE)
  suppressMessages(write_eaf(src, out, media_url = "a.wav"))
  expect_true(any(grepl("reindeer:samples", readLines(out), fixed = TRUE)))
  res <- xml2::xml_validate(xml2::read_xml(out), xml2::read_xml(xsd))
  expect_true(res, info = paste(attr(res, "errors"), collapse = "; "))
})

test_that("a whole-bundle archive EAF validates against the schema", {
  skip_on_cran(); skip_if_no_emuR()
  xsd <- tempfile(fileext = ".xsd"); on.exit(unlink(xsd), add = TRUE)
  ok <- tryCatch({
    suppressWarnings(utils::download.file(
      "https://www.mpi.nl/tools/elan/EAFv3.0.xsd", xsd, quiet = TRUE)); TRUE
  }, error = function(e) FALSE)
  skip_if_not(ok, "EAF XSD not reachable")
  d <- withr::local_tempdir()
  f <- write_annotations(demo_corpus(), d, format = "eaf", bundle = "msajc003")
  res <- xml2::xml_validate(xml2::read_xml(f), xml2::read_xml(xsd))
  expect_true(res, info = paste(attr(res, "errors"), collapse = "; "))
})
