# Tests for Praat TextGrid round-trip.

skip_if_no_emuR()
skip_if_not_installed("pladdrr")

make_segs <- function() {
  ae <- create_shared_ae_corpus()
  collect(query(ae, "Phonetic == V"))
}

test_that("write_textgrid writes a long-format file with one tier per level", {
  segs <- make_segs()
  out <- file.path(tempdir(), "phonetic.TextGrid")
  on.exit(unlink(out), add = TRUE)
  write_textgrid(segs, out)
  expect_true(file.exists(out))
  txt <- readLines(out)
  expect_match(txt[1], 'ooTextFile', fixed = FALSE)
  expect_true(any(grepl('class = "IntervalTier"', txt)))
})

test_that("write_textgrid round-trips via read_textgrid (long format)", {
  segs <- make_segs()
  out <- file.path(tempdir(), "phonetic_long.TextGrid")
  on.exit(unlink(out), add = TRUE)
  write_textgrid(segs, out)
  back <- read_textgrid(out)
  expect_true(all(c("tier", "type", "start", "end", "label") %in% names(back)))
  # All input segments should reappear after round-trip
  expect_equal(nrow(back), nrow(segs))
  # Start times in TextGrid are seconds; segment_list is ms.
  expect_equal(sort(back$start), sort(segs$start / 1000),
               tolerance = 1e-6)
  expect_setequal(unique(back$label), unique(segs$labels))
})

test_that("write_textgrid short format round-trips", {
  segs <- make_segs()
  out <- file.path(tempdir(), "phonetic_short.TextGrid")
  on.exit(unlink(out), add = TRUE)
  write_textgrid(segs, out, short = TRUE)
  back <- read_textgrid(out)
  expect_equal(nrow(back), nrow(segs))
  expect_setequal(unique(back$label), unique(segs$labels))
})

test_that("write_textgrid errors on missing required columns", {
  expect_error(
    write_textgrid(tibble::tibble(start = 0, end = 1, labels = "x"),
                    tempfile()),
    "level"
  )
})

test_that("write_textgrid escapes embedded quotes", {
  df <- tibble::tibble(
    start = c(0, 100), end = c(100, 200),
    labels = c('say "hi"', "plain"),
    level = c("Word", "Word")
  )
  out <- file.path(tempdir(), "quoted.TextGrid")
  on.exit(unlink(out), add = TRUE)
  write_textgrid(df, out)
  back <- read_textgrid(out)
  expect_true(any(grepl('hi', back$label, fixed = TRUE)))
  # Quotes should round-trip as proper quote characters
  has_quoted <- any(grepl('say "hi"', back$label, fixed = TRUE))
  expect_true(has_quoted)
})

test_that("read/write_annotations dispatch on extension and share one schema", {
  skip_if_no_emuR()
  corp <- create_shared_ae_corpus()
  segs <- collect(query(corp, "Phonetic == t"))
  segs <- utils::head(segs[segs$bundle == segs$bundle[1], ], 5)  # one file = one bundle
  for (ext in c("TextGrid", "eaf")) {
    f <- withr::local_tempfile(fileext = paste0(".", ext))
    suppressWarnings(write_annotations(segs, f), classes = "reindeer_eaf_warning")
    back <- read_annotations(f)
    expect_named(back, c("level", "labels", "start", "end"))
    expect_equal(back$labels, segs$labels)
    expect_equal(back$start, segs$start, tolerance = 1)    # ms (EAF rounds to 1 ms)
  }
  expect_error(read_annotations("x.csv"), "Unsupported")
  expect_error(write_annotations(segs, "x.csv"), "Unsupported")
})

test_that("read_textgrid keeps file tier order, point tiers and empty intervals", {
  skip_if_not_installed("pladdrr")
  g <- pladdrr::textgrid_create(0, 2, "zeta alpha tones", "tones")
  g$insert_boundary(1, 0.5)
  g$set_interval_text(1, 2, 'say "hi" é')
  g$insert_point(3, 0.7, "H*")
  f <- withr::local_tempfile(fileext = ".TextGrid")
  g$save(f)
  x <- read_textgrid(f)
  expect_equal(unique(x$tier), c("zeta", "alpha", "tones"))
  expect_equal(x$label[x$tier == "zeta"], c("", 'say "hi" é'))
  tone <- x[x$tier == "tones", ]
  expect_equal(tone$type, "TextTier")
  expect_equal(c(tone$start, tone$end), c(0.7, 0.7))
})

test_that("read_textgrid reads UTF-16 files and rejects corrupt ones", {
  skip_if_not_installed("pladdrr")
  g <- pladdrr::textgrid_create(0, 1, "a")
  g$insert_boundary(1, 0.3)
  g$set_interval_text(1, 1, "å")
  f <- withr::local_tempfile(fileext = ".TextGrid")
  g$save(f)
  txt <- paste(readLines(f, encoding = "UTF-8"), collapse = "\n")
  u16 <- withr::local_tempfile(fileext = ".TextGrid")
  writeBin(c(as.raw(c(0xFF, 0xFE)), iconv(txt, "UTF-8", "UTF-16LE", toRaw = TRUE)[[1]]), u16)
  expect_equal(read_textgrid(u16)$label[1], "å")
  bad <- withr::local_tempfile(fileext = ".TextGrid")
  writeLines("not a textgrid", bad)
  expect_error(read_textgrid(bad), class = "reindeer_import_error")
  expect_error(read_textgrid("nope.TextGrid"), "not found")
})
