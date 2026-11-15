# EAF -> corpus bundle import (import_media(annotations = )).

new_corpus <- function() {
  root <- withr::local_tempdir(.local_envir = parent.frame())
  corpus(file.path(root, "pilot_emuDB"), create = TRUE)
}
ae_wav <- function(bundle = "msajc003") {
  list.files(demo_corpus()@basePath, pattern = paste0(bundle, "\\.wav$"),
             recursive = TRUE, full.names = TRUE)[1]
}

test_that("an EAF written from a corpus imports back with the same labels and times", {
  skip_if_no_emuR()
  src <- collect(query(demo_corpus(), "Phonetic =~ .*"))
  src <- src[src$bundle == "msajc003", ]
  eaf <- withr::local_tempfile(fileext = ".eaf")
  suppressMessages(write_eaf(src, eaf))
  corp <- new_corpus()
  import_media(corp, ae_wav(), session = "S1", annotations = eaf)
  back <- collect(query(corp, "Phonetic =~ .*"))
  expect_equal(nrow(back), nrow(src))
  expect_equal(back$labels, src$labels)
  expect_lt(max(abs(back$start - src$start)), 1)
  expect_lt(max(abs(back$end - src$end)), 1)
  expect_true("Phonetic" %in% vapply(load_DBconfig(corp)$levelDefinitions, `[[`, "", "name"))
})

test_that("sample positions survive an EAF round trip exactly", {
  skip_if_no_emuR()
  src <- collect(query(demo_corpus(), "Phonetic =~ .*"))
  src <- src[src$bundle == "msajc003", ]
  eaf <- withr::local_tempfile(fileext = ".eaf")
  suppressMessages(write_eaf(src, eaf))
  corp <- new_corpus()
  import_media(corp, ae_wav(), session = "S1", annotations = eaf)
  back <- collect(query(corp, "Phonetic =~ .*"))
  expect_equal(back$sample_start, src$sample_start)
  expect_equal(back$sample_end, src$sample_end)
  expect_equal(back$start, src$start)
})

test_that("header samples that disagree with the ms times are ignored", {
  skip_if_no_emuR()
  src <- collect(query(demo_corpus(), "Phonetic =~ .*"))
  src <- src[src$bundle == "msajc003", ]
  eaf <- withr::local_tempfile(fileext = ".eaf")
  suppressMessages(write_eaf(src, eaf))
  x <- read_eaf(eaf)
  attr(x, "properties")[["reindeer:samples"]] <- "{\"a1\":[5,9]}"
  it <- .emu_from_tiers(x, 20000)$levels[[1]]$items[[1]]
  expect_false(identical(it$sampleStart, 5))
})

hand_eaf <- function() {
  f <- withr::local_tempfile(fileext = ".eaf", .local_envir = parent.frame())
  writeLines(c(
    '<ANNOTATION_DOCUMENT><HEADER/><TIME_ORDER>',
    '<TIME_SLOT TIME_SLOT_ID="t1" TIME_VALUE="100"/><TIME_SLOT TIME_SLOT_ID="t2" TIME_VALUE="600"/>',
    '<TIME_SLOT TIME_SLOT_ID="t3" TIME_VALUE="700"/><TIME_SLOT TIME_SLOT_ID="t4" TIME_VALUE="900"/></TIME_ORDER>',
    '<TIER TIER_ID="word" LINGUISTIC_TYPE_REF="l">',
    '<ANNOTATION><ALIGNABLE_ANNOTATION ANNOTATION_ID="a1" TIME_SLOT_REF1="t1" TIME_SLOT_REF2="t2"><ANNOTATION_VALUE>hello</ANNOTATION_VALUE></ALIGNABLE_ANNOTATION></ANNOTATION>',
    '<ANNOTATION><ALIGNABLE_ANNOTATION ANNOTATION_ID="a2" TIME_SLOT_REF1="t3" TIME_SLOT_REF2="t4"><ANNOTATION_VALUE>world</ANNOTATION_VALUE></ALIGNABLE_ANNOTATION></ANNOTATION></TIER>',
    '<TIER TIER_ID="gloss" PARENT_REF="word" LINGUISTIC_TYPE_REF="assoc">',
    '<ANNOTATION><REF_ANNOTATION ANNOTATION_ID="g1" ANNOTATION_REF="a1"><ANNOTATION_VALUE>greeting</ANNOTATION_VALUE></REF_ANNOTATION></ANNOTATION>',
    '<ANNOTATION><REF_ANNOTATION ANNOTATION_ID="g2" ANNOTATION_REF="a2"><ANNOTATION_VALUE>planet</ANNOTATION_VALUE></REF_ANNOTATION></ANNOTATION></TIER>',
    '<TIER TIER_ID="morph" PARENT_REF="word" LINGUISTIC_TYPE_REF="sub">',
    '<ANNOTATION><REF_ANNOTATION ANNOTATION_ID="m1" ANNOTATION_REF="a1"><ANNOTATION_VALUE>hel</ANNOTATION_VALUE></REF_ANNOTATION></ANNOTATION>',
    '<ANNOTATION><REF_ANNOTATION ANNOTATION_ID="m2" ANNOTATION_REF="a1" PREVIOUS_ANNOTATION="m1"><ANNOTATION_VALUE>lo</ANNOTATION_VALUE></REF_ANNOTATION></ANNOTATION></TIER>',
    '</ANNOTATION_DOCUMENT>'), f)
  f
}

test_that("symbolic tiers import as attributes and ITEM levels", {
  skip_if_no_emuR()
  corp <- new_corpus()
  import_media(corp, ae_wav(), session = "S1", annotations = hand_eaf())
  defs <- load_DBconfig(corp)
  lv <- stats::setNames(defs$levelDefinitions, vapply(defs$levelDefinitions, `[[`, "", "name"))
  expect_equal(lv$word$type, "SEGMENT")
  expect_equal(lv$morph$type, "ITEM")
  expect_setequal(vapply(lv$word$attributeDefinitions, `[[`, "", "name"), c("word", "gloss"))
  expect_equal(defs$linkDefinitions[[1]]$sublevelName, "morph")
  w <- collect(query(corp, "gloss == planet"))
  expect_equal(w$labels, "planet")
  expect_equal(collect(query(corp, "word == hello"))$start, 100, tolerance = 0.1)
})

test_that("imported bundle loads in emuR", {
  skip_if_no_emuR()
  corp <- new_corpus()
  import_media(corp, ae_wav(), session = "S1", annotations = hand_eaf())
  expect_no_error(suppressMessages(
    emuR::load_emuDB(corp@basePath, inMemoryCache = TRUE, verbose = FALSE)))
})

test_that("import_media checks annotations before writing anything", {
  skip_if_no_emuR()
  corp <- new_corpus()
  expect_error(import_media(corp, ae_wav(), session = "S1", annotations = "x.csv"),
               class = "reindeer_import_error")
  expect_error(import_media(corp, ae_wav(), session = "S1", annotations = c("a.eaf", "b.eaf")),
               class = "reindeer_import_error")
  expect_equal(nrow(list_bundles_from_cache(get_corpus_connection(corp), corp@.uuid)), 0L)
})

test_that("a TextGrid imports sample-exactly, with events and without gap intervals", {
  skip_if_no_emuR(); skip_if_not_installed("pladdrr")
  ae <- demo_corpus()
  ph <- collect(query(ae, "Phonetic =~ .*")); ph <- ph[ph$bundle == "msajc003", ]
  tn <- collect(query(ae, "Tone =~ .*")); tn <- tn[tn$bundle == "msajc003", ]
  expect_gt(nrow(tn), 0L)
  tg <- withr::local_tempfile(fileext = ".TextGrid")
  write_textgrid(rbind(ph, tn), tg)
  corp <- new_corpus()
  import_media(corp, ae_wav(), session = "S1", annotations = tg)
  back <- collect(query(corp, "Phonetic =~ .*"))
  expect_equal(back$labels, ph$labels)
  expect_equal(back$sample_start, ph$sample_start)
  expect_equal(back$sample_end, ph$sample_end)
  t2 <- collect(query(corp, "Tone =~ .*"))
  expect_equal(t2$labels, tn$labels)
  expect_equal(t2$start, tn$start, tolerance = 1e-6)
  defs <- load_DBconfig(corp)$levelDefinitions
  expect_equal(vapply(defs, `[[`, "", "type")[vapply(defs, `[[`, "", "name") == "Tone"], "EVENT")
})

test_that("corp@config sees levels added by an import", {
  skip_if_no_emuR()
  corp <- new_corpus()
  expect_length(corp@config$levelDefinitions, 0L)
  import_media(corp, ae_wav(), session = "S1", annotations = hand_eaf())
  expect_true("word" %in% vapply(corp@config$levelDefinitions, `[[`, "", "name"))
})
