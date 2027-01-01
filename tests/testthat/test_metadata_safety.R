# A8 / §3.5: metadata write and type safety.

meta_fixture <- function() {
  corp <- create_isolated_ae_corpus()
  list(corp = corp, ses = "0000", bndl = "msajc003")
}
bundle_dir <- function(fx) {
  file.path(fx$corp@basePath, paste0(fx$ses, "_ses"), paste0(fx$bndl, "_bndl"))
}
bundle_meta <- function(fx) {
  as.data.frame(get_metadata(fx$corp))[
    as.data.frame(get_metadata(fx$corp))$bundle == fx$bndl, , drop = FALSE]
}

test_that("first write to a legacy-only level keeps the legacy fields", {
  skip_if_no_emuR()
  fx <- meta_fixture()
  legacy <- file.path(bundle_dir(fx), paste0(fx$bndl, ".meta_json"))
  jsonlite::write_json(list(Speaker = "P9"), legacy, auto_unbox = TRUE)
  expect_false(file.exists(file.path(bundle_dir(fx), "METADATA.json")))
  gather_metadata(fx$corp, verbose = FALSE)
  add_metadata(fx$corp, list(Age = 5), session = fx$ses, bundle = fx$bndl)
  written <- jsonlite::read_json(file.path(bundle_dir(fx), "METADATA.json"))
  expect_equal(written$Speaker, "P9")
  expect_equal(written$Age, 5)
  gather_metadata(fx$corp, verbose = FALSE)
  expect_equal(bundle_meta(fx)$Speaker, "P9")
})

test_that("Date and POSIXct metadata are written as ISO-8601 strings", {
  skip_if_no_emuR()
  fx <- meta_fixture()
  d <- as.Date("2024-03-05")
  tm <- as.POSIXct("2024-03-05 10:11:12", tz = "UTC")
  expect_no_error(add_metadata(fx$corp, list(Recorded = d, Stamp = tm),
                               session = fx$ses, bundle = fx$bndl))
  written <- jsonlite::read_json(file.path(bundle_dir(fx), "METADATA.json"))
  expect_equal(written$Recorded, "2024-03-05")
  expect_match(written$Stamp, "^2024-03-05T10:11:12")
  gather_metadata(fx$corp, verbose = FALSE)
  expect_equal(as.character(bundle_meta(fx)$Recorded), "2024-03-05")
})

test_that("a field with integer and double values is a double, not truncated", {
  skip_if_no_emuR()
  fx <- meta_fixture()
  add_metadata(fx$corp, list(Score = 25L), session = fx$ses, bundle = "msajc003")
  add_metadata(fx$corp, list(Score = 25.5), session = fx$ses, bundle = "msajc010")
  gather_metadata(fx$corp, verbose = FALSE)
  m <- as.data.frame(get_metadata(fx$corp))
  expect_type(m$Score, "double")
  expect_equal(m$Score[m$bundle == "msajc010"], 25.5)
})

test_that("a field mixing numbers and text becomes character", {
  skip_if_no_emuR()
  fx <- meta_fixture()
  add_metadata(fx$corp, list(Grade = 3L), session = fx$ses, bundle = "msajc003")
  add_metadata(fx$corp, list(Grade = "n/a"), session = fx$ses, bundle = "msajc010")
  gather_metadata(fx$corp, verbose = FALSE)
  m <- as.data.frame(get_metadata(fx$corp))
  expect_type(m$Grade, "character")
  expect_equal(m$Grade[m$bundle == "msajc010"], "n/a")
})

test_that("reopening a corpus sees external METADATA.json edits", {
  skip_if_no_emuR()
  fx <- meta_fixture()
  add_metadata(fx$corp, list(Speaker = "old"), session = fx$ses, bundle = fx$bndl)
  path <- fx$corp@basePath
  f <- file.path(bundle_dir(fx), "METADATA.json")
  jsonlite::write_json(list(Speaker = "new"), f, auto_unbox = TRUE)
  Sys.setFileTime(f, Sys.time() + 10)
  rm(fx); gc()
  again <- corpus(path, verbose = FALSE)
  m <- as.data.frame(get_metadata(again))
  expect_equal(m$Speaker[m$bundle == "msajc003"], "new")
})

test_that("our own writes do not trigger a needless rescan", {
  skip_if_no_emuR()
  fx <- meta_fixture()
  add_metadata(fx$corp, list(Speaker = "x"), session = fx$ses, bundle = fx$bndl)
  con <- get_corpus_connection(fx$corp)
  expect_false(reindeer:::.metadata_needs_refresh(con, fx$corp@basePath, fx$corp@.uuid))
})

test_that("an external edit made after our write is still detected", {
  skip_if_no_emuR()
  fx <- meta_fixture()
  add_metadata(fx$corp, list(Speaker = "x"), session = fx$ses, bundle = fx$bndl)
  f <- file.path(bundle_dir(fx), "METADATA.json")
  jsonlite::write_json(list(Speaker = "ext"), f, auto_unbox = TRUE)
  Sys.setFileTime(f, Sys.time() + 10)
  con <- get_corpus_connection(fx$corp)
  expect_true(reindeer:::.metadata_needs_refresh(con, fx$corp@basePath, fx$corp@.uuid))
})

test_that("a malformed metadata file aborts, names the file, keeps the cache", {
  skip_if_no_emuR()
  fx <- meta_fixture()
  add_metadata(fx$corp, list(Speaker = "good"), session = fx$ses, bundle = fx$bndl)
  f <- file.path(bundle_dir(fx), "METADATA.json")
  writeLines("{ not json", f)
  Sys.setFileTime(f, Sys.time() + 10)
  err <- tryCatch(gather_metadata(fx$corp, verbose = FALSE),
                  reindeer_metadata_error = function(e) e)
  expect_s3_class(err, "reindeer_metadata_error")
  expect_match(conditionMessage(err), "METADATA.json")
  m <- as.data.frame(get_metadata(fx$corp))
  expect_equal(m$Speaker[m$bundle == fx$bndl], "good")
})

test_that("reset.before.add refreshes the cache, not only the file", {
  skip_if_no_emuR()
  fx <- meta_fixture()
  add_metadata(fx$corp, list(Old = "yes"), session = fx$ses, bundle = fx$bndl)
  add_metadata(fx$corp, list(New = "yes"), session = fx$ses, bundle = fx$bndl,
               reset.before.add = TRUE)
  m <- as.data.frame(get_metadata(fx$corp))
  row <- m[m$bundle == fx$bndl, ]
  expect_false("Old" %in% names(m) && !is.na(row$Old))
  expect_equal(row$New, "yes")
})

test_that("bracket selectors match whole names and accept empty assignment", {
  skip_if_no_emuR()
  fx <- meta_fixture()
  # Add a second session whose name starts with the first's.
  extra <- file.path(fx$corp@basePath, "00001_ses")
  dir.create(file.path(extra, "x_bndl"), recursive = TRUE)
  expect_equal(unique(reindeer:::get_metadata_for_patterns(
    fx$corp, reindeer:::.full_match("0000"), ".*")$session), "0000")
  expect_no_error(fx$corp["0000", ] <- list())
  fx$corp["0000", ] <- list(Tag = "t")
  m <- as.data.frame(get_metadata(fx$corp))
  expect_true(all(m$Tag[m$session == "0000"] == "t"))
})

test_that("Excel import is all-or-nothing and keeps numeric types", {
  skip_if_no_emuR()
  skip_if_not_installed("openxlsx"); skip_if_not_installed("readxl")
  fx <- meta_fixture()
  mk <- function(bundles) {
    f <- tempfile(fileext = ".xlsx")
    openxlsx::write.xlsx(list(bundles = bundles,
                              sessions = data.frame(session = character()),
                              database = data.frame()), f)
    f
  }
  bad <- mk(data.frame(session = c("0000", "0000"), bundle = c("msajc003", "nope"),
                       Age = c(31, 32)))
  expect_error(import_metadata(fx$corp, bad), class = "reindeer_metadata_error")
  expect_false(file.exists(file.path(bundle_dir(fx), "METADATA.json")))

  good <- mk(data.frame(session = "0000", bundle = "msajc003", Age = 31.5))
  import_metadata(fx$corp, good)
  written <- jsonlite::read_json(file.path(bundle_dir(fx), "METADATA.json"))
  expect_equal(written$Age, 31.5)
})

test_that("biographize() needs no corpus argument and keeps input row order", {
  skip_if_no_emuR()
  corp <- create_isolated_ae_corpus()
  add_metadata(corp, list(Gender = "f"))
  segs <- collect(query(corp, "Phonetic == t"))
  rev_segs <- segs[rev(seq_len(nrow(segs))), ]
  out <- biographize(rev_segs)
  expect_equal(out$start, rev_segs$start)
  expect_true(all(out$Gender == "f"))
  lz <- biographize(query(corp, "Phonetic == t"))
  expect_equal(nrow(collect(lz)), nrow(segs))
})

test_that("set_metadata() takes a list, a data.frame or a workbook path", {
  skip_if_no_emuR()
  corp <- create_isolated_ae_corpus()
  set_metadata(corp, list(Project = "p"))
  set_metadata(corp, data.frame(session = "0000", bundle = c("msajc003", "msajc010"),
                                Quality = c("good", "poor")))
  m <- as.data.frame(get_metadata(corp))
  expect_equal(m$Quality[m$bundle == "msajc010"], "poor")
  # all-or-nothing: an unknown bundle aborts before anything is written
  expect_error(set_metadata(corp, data.frame(session = "0000", bundle = c("msajc012", "nope"),
                                             Rating = 1:2)),
               class = "reindeer_metadata_error")
  expect_false("Rating" %in% names(as.data.frame(get_metadata(corp))))
  # database level from a one-row table
  set_metadata(corp, data.frame(Funder = "F"))
  expect_true(all(as.data.frame(get_metadata(corp))$Funder == "F"))
})

test_that("export_metadata() writes raw per-level values and round-trips", {
  skip_if_no_emuR(); skip_if_not_installed("openxlsx"); skip_if_not_installed("readxl")
  a <- create_isolated_ae_corpus()
  add_metadata(a, list(Project = "P"))
  add_metadata(a, list(Age = 31.5, Gender = "f"), session = "0000")
  add_metadata(a, list(Quality = "good"), session = "0000", bundle = "msajc003")
  f <- tempfile(fileext = ".xlsx")
  export_metadata(a, f)
  sheets <- openxlsx::getSheetNames(f)
  expect_setequal(sheets, c("bundles", "sessions", "database"))
  b <- openxlsx::read.xlsx(f, "bundles")
  expect_false("Age" %in% names(b) && any(!is.na(b$Age)))     # inherited, not copied down
  expect_equal(b$Quality[b$bundle == "msajc003"], "good")

  b2 <- create_isolated_ae_corpus()
  import_metadata(b2, f)
  m1 <- as.data.frame(get_metadata(a)); m2 <- as.data.frame(get_metadata(b2))
  expect_equal(m2[order(m2$bundle), sort(names(m2))], m1[order(m1$bundle), sort(names(m1))],
               ignore_attr = TRUE)
  expect_equal(unique(m2$Age), 31.5)
})

test_that("export_metadata() refuses to overwrite without overwrite = TRUE", {
  skip_if_no_emuR(); skip_if_not_installed("openxlsx")
  corp <- create_isolated_ae_corpus()
  f <- tempfile(fileext = ".xlsx")
  export_metadata(corp, f)
  expect_error(export_metadata(corp, f), "overwrite")
  expect_no_error(export_metadata(corp, f, overwrite = TRUE))
})

test_that("export_metadata() aborts when openxlsx is unavailable", {
  skip_if_no_emuR()
  corp <- create_isolated_ae_corpus()
  f <- tempfile(fileext = ".xlsx")
  expect_error(
    with_mocked_bindings(
      export_metadata(corp, f),
      requireNamespace = function(...) FALSE,
      .package = "base"
    ),
    "openxlsx"
  )
})

test_that("mtime snapshot works when basePath holds regex metacharacters", {
  skip_if_no_emuR()
  src <- create_isolated_ae_db(verbose = FALSE)
  parent <- file.path(tempfile("rx+(1)_"), "x.y")
  dir.create(parent, recursive = TRUE)
  file.copy(src, parent, recursive = TRUE)
  corp <- reindeer::corpus(file.path(parent, basename(src)), verbose = FALSE)
  con <- get_corpus_connection(corp)
  snap <- reindeer:::.metadata_files_mtime(con, corp@basePath, corp@.uuid)
  expect_false(any(grepl(":|\\\\|^/", snap$rel_path)))
})

cache_rows <- function(corp) {
  con <- get_corpus_connection(corp)
  q <- function(table, keys) {
    DBI::dbGetQuery(con, sprintf(
      "SELECT %s, field_value, field_type FROM %s WHERE db_uuid = ? ORDER BY %s",
      keys, table, keys), params = list(corp@.uuid))
  }
  list(database = q("metadata_database", "field_name"),
       session = q("metadata_session", "session, field_name"),
       bundle = q("metadata_bundle", "session, bundle, field_name"))
}
rescan <- function(corp) {
  DBI::dbExecute(get_corpus_connection(corp),
                 "DELETE FROM metadata_mtime WHERE db_uuid = ?",
                 params = list(corp@.uuid))
  gather_metadata(corp, verbose = FALSE)
}
levels_of <- function(fx) {
  list(database = list(),
       session = list(session = fx$ses),
       bundle = list(session = fx$ses, bundle = fx$bndl))
}

test_that("a second write to a nested object keeps the first in the cache", {
  skip_if_no_emuR()
  for (scope in levels_of(meta_fixture())) {
    fx <- meta_fixture()
    write <- function(x) do.call(set_metadata, c(list(fx$corp, x), scope))
    write(list(recording = list(location = "A")))
    write(list(recording = list(equipment = "mic")))
    expect_equal(bundle_meta(fx)$recording[[1]],
                 list(location = "A", equipment = "mic"))
    written <- cache_rows(fx$corp)
    rescan(fx$corp)
    expect_equal(cache_rows(fx$corp), written)
  }
})

test_that("NULL removes a value, and old NULL cache rows are ignored", {
  skip_if_no_emuR()
  fx <- meta_fixture()
  set_metadata(fx$corp, list(Environment = "field"), session = fx$ses)
  set_metadata(fx$corp, list(Environment = "vehicle"),
               session = fx$ses, bundle = fx$bndl)
  set_metadata(fx$corp, list(Environment = NULL),
               session = fx$ses, bundle = fx$bndl)
  expect_equal(bundle_meta(fx)$Environment, "field")
  expect_false("NULL" %in% cache_rows(fx$corp)$bundle$field_type)

  # a cache written by an earlier version holds "NULL" rows
  con <- get_corpus_connection(fx$corp)
  DBI::dbExecute(con,
    "INSERT OR REPLACE INTO metadata_bundle VALUES (?, ?, ?, ?, 'NULL', 'NULL')",
    params = list(fx$corp@.uuid, fx$ses, fx$bndl, "Environment"))
  DBI::dbExecute(con,
    "INSERT OR REPLACE INTO metadata_database VALUES (?, 'Ghost', 'NULL', 'NULL')",
    params = list(fx$corp@.uuid))
  expect_equal(bundle_meta(fx)$Environment, "field")
  expect_false("Ghost" %in% names(bundle_meta(fx)))
  expect_equal(reindeer:::get_metadata_field_values(
    con, fx$corp@.uuid, "Environment", fx$ses, fx$bndl), "field")
  expect_equal(reindeer:::.speaker_metadata(
    fx$corp, data.frame(session = fx$ses, bundle = fx$bndl),
    "Environment")$Environment, "field")
})

test_that("a null in a metadata file is not cached by a rescan", {
  skip_if_no_emuR()
  fx <- meta_fixture()
  set_metadata(fx$corp, list(Environment = "field"), session = fx$ses)
  writeLines('{"Environment": null, "Age": 3}',
             file.path(bundle_dir(fx), "METADATA.json"))
  rescan(fx$corp)
  expect_equal(bundle_meta(fx)$Environment, "field")
  expect_equal(cache_rows(fx$corp)$bundle$field_name, "Age")
})

test_that("reset with an empty list empties each level", {
  skip_if_no_emuR()
  for (scope in levels_of(meta_fixture())) {
    fx <- meta_fixture()
    do.call(set_metadata, c(list(fx$corp, list(Old = "yes")), scope))
    expect_no_error(
      do.call(set_metadata, c(list(fx$corp, list(), reset = TRUE), scope)))
    expect_false("Old" %in% names(bundle_meta(fx)))
    rescan(fx$corp)
    expect_false("Old" %in% names(bundle_meta(fx)))
  }
})

test_that("reset does not bring back a legacy .meta_json", {
  skip_if_no_emuR()
  fx <- meta_fixture()
  jsonlite::write_json(
    list(Speaker = "P9"),
    file.path(bundle_dir(fx), paste0(fx$bndl, ".meta_json")), auto_unbox = TRUE)
  set_metadata(fx$corp, list(Age = 5), session = fx$ses, bundle = fx$bndl,
               reset = TRUE)
  expect_false("Speaker" %in% names(bundle_meta(fx)))
  rescan(fx$corp)
  expect_false("Speaker" %in% names(bundle_meta(fx)))
})

test_that("numbers keep their digits in the file and the cache", {
  skip_if_no_emuR()
  values <- list(small = 0.123456789, large = 5214.5678,
                 both = c(0.123456789, 5214.5678))
  for (scope in levels_of(meta_fixture())) {
    fx <- meta_fixture()
    do.call(set_metadata, c(list(fx$corp, values), scope))
    # an unrelated write must not round what is already there
    do.call(set_metadata, c(list(fx$corp, list(Note = "x")), scope))
    dir <- do.call(file.path, as.list(c(
      fx$corp@basePath,
      if (!is.null(scope$session)) paste0(scope$session, "_ses"),
      if (!is.null(scope$bundle)) paste0(scope$bundle, "_bndl"))))
    written <- jsonlite::read_json(file.path(dir, "METADATA.json"),
                                   simplifyVector = TRUE)
    expect_identical(written[names(values)], values)
    m <- bundle_meta(fx)
    expect_identical(m$small, values$small)
    expect_identical(m$large, values$large)
    expect_identical(m$both[[1]], values$both)
    before <- cache_rows(fx$corp)
    rescan(fx$corp)
    expect_equal(cache_rows(fx$corp), before)
  }
})

# A cache as the old bug left it: the file holds both keys, the cache only the
# last one written, and the recorded mtimes are up to date.
damaged_cache <- function(mark_sql) {
  fx <- meta_fixture()
  set_metadata(fx$corp, list(recording = list(location = "A")),
               session = fx$ses, bundle = fx$bndl)
  set_metadata(fx$corp, list(recording = list(equipment = "mic")),
               session = fx$ses, bundle = fx$bndl)
  con <- get_corpus_connection(fx$corp)
  DBI::dbExecute(con,
    "UPDATE metadata_bundle SET field_value = '{\"equipment\":\"mic\"}'
     WHERE db_uuid = ? AND field_name = 'recording'",
    params = list(fx$corp@.uuid))
  DBI::dbExecute(con, mark_sql)
  fx
}
old_marks <- c(missing = "DROP TABLE IF EXISTS metadata_cache_version",
               older = "UPDATE metadata_cache_version SET version = 1")

test_that("opening a corpus rescans a cache from an older version once", {
  skip_if_no_emuR()
  for (mark_sql in old_marks) {
    fx <- damaged_cache(mark_sql)
    fx$corp <- corpus(fx$corp@basePath, verbose = FALSE)
    expect_equal(bundle_meta(fx)$recording[[1]],
                 list(location = "A", equipment = "mic"))
    expect_false(reindeer:::.metadata_needs_refresh(
      get_corpus_connection(fx$corp), fx$corp@basePath, fx$corp@.uuid))
  }
})

test_that("a malformed file stops that rescan and leaves the cache", {
  skip_if_no_emuR()
  fx <- damaged_cache(old_marks[["missing"]])
  f <- file.path(bundle_dir(fx), "METADATA.json")
  mtime <- file.mtime(f)
  writeLines("{ not json", f)
  Sys.setFileTime(f, mtime)
  before <- cache_rows(fx$corp)
  expect_error(corpus(fx$corp@basePath, verbose = FALSE),
               class = "reindeer_metadata_error")
  expect_equal(cache_rows(fx$corp), before)
  expect_true(reindeer:::.metadata_needs_refresh(
    get_corpus_connection(fx$corp), fx$corp@basePath, fx$corp@.uuid))
})

test_that("whole numbers are written exactly, fractions as short as before", {
  skip_if_no_emuR()
  values <- list(id = 1234567890123456, max = 2^53, tenth = 0.1,
                 mixed = c(1234567890123456, 0.123456789, 5214.5678),
                 Place = "Ume\u00e5 0.10 \"1234567890123456\"")
  for (scope in levels_of(meta_fixture())) {
    fx <- meta_fixture()
    do.call(set_metadata, c(list(fx$corp, values), scope))
    do.call(set_metadata, c(list(fx$corp, list(Note = "x")), scope))
    dir <- do.call(file.path, as.list(c(
      fx$corp@basePath,
      if (!is.null(scope$session)) paste0(scope$session, "_ses"),
      if (!is.null(scope$bundle)) paste0(scope$bundle, "_bndl"))))
    f <- file.path(dir, "METADATA.json")
    text <- paste(readLines(f, encoding = "UTF-8"), collapse = "\n")
    expect_match(text, "\"id\": 1234567890123456,", fixed = TRUE)
    expect_match(text, "\"max\": 9007199254740992,", fixed = TRUE)
    expect_match(text, "\"tenth\": 0.1,", fixed = TRUE)
    expect_match(
      text, "1234567890123456,\\s*0[.]123456789,\\s*5214[.]5678\\s*\\]")
    expect_identical(
      jsonlite::read_json(f, simplifyVector = TRUE)[names(values)], values)
    m <- bundle_meta(fx)
    expect_identical(m$id, values$id)
    expect_identical(m$max, values$max)
    expect_identical(m$mixed[[1]], values$mixed)
    expect_identical(m$Place, values$Place)
    before <- cache_rows(fx$corp)
    cached <- do.call(rbind, lapply(before, function(x) {
      x[, c("field_name", "field_value")]
    }))
    expect_equal(cached$field_value[cached$field_name == "max"],
                 "9007199254740992")
    rescan(fx$corp)
    expect_equal(cache_rows(fx$corp), before)
  }
})

round_trip <- function(x) {
  f <- withr::local_tempfile(fileext = ".json")
  reindeer:::.write_metadata_file(x, f)
  text <- paste(readLines(f), collapse = "\n")
  expect_true(jsonlite::validate(text))
  reindeer:::.read_metadata_file(f)
}

test_that("decimals are written and read back unchanged", {
  withr::local_seed(1)
  values <- c(sample(1e6, 3000) / 100, sample(1e8, 3000) / 1e4,
              9696.0957, 94.47)
  scalars <- stats::setNames(as.list(values),
                             paste0("v", seq_along(values)))
  expect_identical(lapply(round_trip(scalars), as.numeric), scalars)
  expect_identical(round_trip(list(a = values))$a, values)
  # a large whole number in the same array must not change the others
  mixed <- c(2^53, values)
  expect_identical(round_trip(list(a = mixed))$a, mixed)
  cached <- reindeer:::serialize_metadata_value(mixed)$value
  expect_identical(jsonlite::fromJSON(cached), mixed)
})

test_that("large whole numbers stay exact in any structure", {
  x <- list(nested = list(a = list(b = 1234567890123456)),
            negative = -2^53,
            matrix = matrix(c(2^53, 1, 2, 1234567890123456), 2),
            frame = data.frame(id = c(2^53, NA), name = c("a", "b")),
            gap = c(2^53, NA))
  back <- round_trip(x)
  expect_identical(back$nested, x$nested)
  expect_identical(back$negative, x$negative)
  expect_identical(back$matrix, x$matrix)
  expect_identical(back$frame, x$frame)
  expect_identical(back$gap[1], 2^53)
})

test_that("double.xmax gives valid JSON", {
  round_trip(list(big = .Machine$double.xmax))
})

test_that("a string is never written as raw JSON", {
  x <- list(a = structure('{"evil":1}', class = "json"),
            b = list(structure("[1]", class = "json")),
            id = 2^53)
  back <- round_trip(x)
  expect_identical(back$a, '{"evil":1}')
  expect_identical(as.character(back$b), "[1]")
})
