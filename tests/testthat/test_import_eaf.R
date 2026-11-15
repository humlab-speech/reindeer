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

# --- whole-bundle archive round trip ----------------------------------------

annot_tables <- function(corp, session, bundle) {
  f <- file.path(corp@basePath, paste0(session, "_ses"), paste0(bundle, "_bndl"),
                 paste0(bundle, "_annot.json"))
  a <- parse_annot_json(paste(readLines(f, warn = FALSE), collapse = "\n"), "u", session, bundle)
  list(items = as.data.frame(a$items)[, c("item_id", "level", "type", "seq_idx",
                                          "sample_point", "sample_start", "sample_dur")],
       labels = as.data.frame(a$labels)[, c("item_id", "label_idx", "name", "label")],
       links = as.data.frame(a$links)[, c("from_id", "to_id")])
}
sorted <- function(d, by) { d <- d[do.call(order, d[by]), , drop = FALSE]; rownames(d) <- NULL; d }

test_that("a whole bundle survives an EAF archive round trip exactly", {
  skip_if_no_emuR()
  src <- demo_corpus()
  d <- withr::local_tempdir()
  f <- write_annotations(src, d, format = "eaf", bundle = "msajc003")
  expect_equal(basename(f), "msajc003.eaf")
  corp <- new_corpus()
  import_media(corp, ae_wav(), session = "0000", annotations = f)
  a <- annot_tables(src, "0000", "msajc003")
  b <- annot_tables(corp, "0000", "msajc003")
  expect_equal(sorted(b$items, c("level", "item_id")), sorted(a$items, c("level", "item_id")))
  expect_equal(sorted(b$labels, c("item_id", "label_idx")), sorted(a$labels, c("item_id", "label_idx")))
  expect_equal(sorted(b$links, c("from_id", "to_id")), sorted(a$links, c("from_id", "to_id")))
  # level definitions, with label groups, come across
  ph <- Filter(function(l) l$name == "Phonetic", load_DBconfig(corp)$levelDefinitions)[[1]]
  expect_gt(length(ph$attributeDefinitions[[1]]$labelGroups), 0L)
  expect_gt(length(load_DBconfig(corp)$linkDefinitions), 0L)
})

test_that("the archive EAF is plain tiers: overflow tiers and attribute tiers", {
  skip_if_no_emuR()
  d <- withr::local_tempdir()
  f <- write_annotations(demo_corpus(), d, format = "eaf", bundle = "msajc003")
  x <- read_eaf(f)
  expect_true(all(c("Word", "Word.2") %in% x$tier))   # overlapping Word items
  expect_true("ref" %in% x$type)                      # extra attributes
  # no overlaps on any tier (the EAF rule)
  for (t in unique(x$tier[x$type == "alignable"])) {
    r <- x[x$tier == t, ]; r <- r[order(r$start, r$end), ]
    expect_true(all(r$start[-1] >= r$end[-nrow(r)]), info = t)
  }
})

test_that("tampered reindeer properties fall back to the visible tiers with a warning", {
  skip_if_no_emuR()
  d <- withr::local_tempdir()
  f <- write_annotations(demo_corpus(), d, format = "eaf", bundle = "msajc003")
  x <- read_eaf(f)
  attr(x, "properties")[["reindeer:levels"]] <- sub('"ids":\\[', '"ids":[999999,', attr(x, "properties")[["reindeer:levels"]])
  expect_warning(built <- .emu_from_tiers(x, 20000), "do not match", class = "reindeer_eaf_warning")
  expect_true(length(built$levels) > 0L)
})

# --- import without files (E10) ----------------------------------------------

test_that("an archive directory (EAF + audio) imports with no files argument", {
  skip_if_no_emuR()
  d <- withr::local_tempdir()
  f <- write_annotations(demo_corpus(), d, format = "eaf", bundle = "msajc003")
  file.copy(ae_wav(), d)
  corp <- new_corpus()
  res <- import_media(corp, session = "S1", annotations = f)
  expect_equal(res$bundle, "msajc003")
  src <- collect(query(demo_corpus(), "Phonetic == V"))
  expect_equal(nrow(collect(query(corp, "Phonetic == V"))), sum(src$bundle == "msajc003"))
})

test_that("a missing audio file is reported before anything is written", {
  skip_if_no_emuR()
  d <- withr::local_tempdir()
  f <- write_annotations(demo_corpus(), d, format = "eaf", bundle = "msajc003")
  corp <- new_corpus()
  expect_error(import_media(corp, session = "S1", annotations = f), "No audio", class = "reindeer_import_error")
  expect_equal(nrow(list_bundles_from_cache(get_corpus_connection(corp), corp@.uuid)), 0L)
})

test_that("annotations go into an existing bundle without levels, once", {
  skip_if_no_emuR()
  corp <- new_corpus()
  import_media(corp, ae_wav(), session = "S1")
  f <- hand_eaf()
  g <- file.path(dirname(f), "msajc003.eaf"); file.copy(f, g)
  res <- import_media(corp, session = "S1", annotations = g)
  expect_true(is.na(res$file))
  expect_equal(collect(query(corp, "gloss == planet"))$labels, "planet")
  expect_error(import_media(corp, session = "S1", annotations = g), "already have", class = "reindeer_import_error")
})

test_that("a TextGrid takes its audio from <name>.wav beside it", {
  skip_if_no_emuR(); skip_if_not_installed("pladdrr")
  d <- withr::local_tempdir()
  ph <- collect(query(demo_corpus(), "Phonetic =~ .*")); ph <- ph[ph$bundle == "msajc003", ]
  write_textgrid(ph, file.path(d, "msajc003.TextGrid"))
  file.copy(ae_wav(), d)
  corp <- new_corpus()
  import_media(corp, session = "S1", annotations = file.path(d, "msajc003.TextGrid"))
  expect_equal(nrow(collect(query(corp, "Phonetic =~ .*"))), nrow(ph))
})

test_that("items without any time-bearing descendant get unaligned slots and survive", {
  skip_if_no_emuR()
  src <- create_isolated_ae_corpus()
  bdir <- file.path(src@basePath, "0000_ses", "msajc003_bndl")
  f <- file.path(bdir, "msajc003_annot.json")
  a <- jsonlite::read_json(f)
  a$levels[[length(a$levels) + 1L]] <- list(
    name = "Orphan", type = "ITEM",
    items = list(list(id = 9001L, labels = list(list(name = "Orphan", value = "x"))),
                 list(id = 9002L, labels = list(list(name = "Orphan", value = "y")))))
  jsonlite::write_json(a, f, auto_unbox = TRUE, pretty = TRUE)
  cfg <- load_DBconfig(src)
  cfg$levelDefinitions[[length(cfg$levelDefinitions) + 1L]] <- list(
    name = "Orphan", type = "ITEM", attributeDefinitions = list(list(name = "Orphan", type = "STRING")))
  store_DBconfig(src, cfg)
  sync_emuDB_cache(src@basePath)
  d <- withr::local_tempdir()
  expect_message(eaf <- write_annotations(src, d, format = "eaf", bundle = "msajc003"), "unaligned")
  expect_true(any(!grepl("TIME_VALUE", grep("<TIME_SLOT ", readLines(eaf), value = TRUE))))
  corp <- new_corpus()
  expect_warning(import_media(corp, ae_wav(), session = "0000", annotations = eaf),
                 "resolvable time", class = "reindeer_eaf_warning")
  b <- annot_tables(corp, "0000", "msajc003")
  expect_equal(sort(b$items$item_id[b$items$level == "Orphan"]), c(9001L, 9002L))
  expect_equal(sorted(b$items, c("level", "item_id")),
               sorted(annot_tables(src, "0000", "msajc003")$items, c("level", "item_id")))
})

test_that("an archive imports without spurious warnings", {
  skip_if_no_emuR()
  d <- withr::local_tempdir()
  f <- write_annotations(demo_corpus(), d, format = "eaf", bundle = "msajc003")
  corp <- new_corpus()
  expect_no_warning(import_media(corp, ae_wav(), session = "0000", annotations = f))
})

test_that("a corpus bundle can be written as a TextGrid (time levels only)", {
  skip_if_no_emuR(); skip_if_not_installed("pladdrr")
  d <- withr::local_tempdir()
  expect_message(f <- write_annotations(demo_corpus(), d, format = "TextGrid", bundle = "msajc003"),
                 "no hierarchy")
  expect_equal(basename(f), "msajc003.TextGrid")
  tg <- read_textgrid(f)
  expect_setequal(unique(tg$tier), c("Phonetic", "Tone"))
  ph <- collect(query(demo_corpus(), "Phonetic =~ .*")); ph <- ph[ph$bundle == "msajc003", ]
  expect_equal(tg$label[tg$tier == "Phonetic" & nzchar(tg$label)], ph$labels)
})
