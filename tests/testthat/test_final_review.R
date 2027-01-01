# Findings of the final review of the M0 fixes.

dsp_rms <- function(listOfFiles, toFile = FALSE, verbose = FALSE, ...) {
  wrassp::rmsana(listOfFiles, toFile = toFile, verbose = FALSE)
}
attr(dsp_rms, "ext") <- "rms"
attr(dsp_rms, "tracks") <- "RMS[dB]"
attr(dsp_rms, "outputType") <- "SSFF"

test_that("quantify() identifies the routine once, not once per recording", {
  corp <- create_isolated_ae_corpus()
  calls <- 0L
  identity <- reindeer:::.fn_identity
  testthat::local_mocked_bindings(.fn_identity = function(fn) {
    calls <<- calls + 1L
    identity(fn)
  }, .package = "reindeer")
  quantify(corp, .using = dsp_rms, name = "RMS", file_extension = "rms",
           .use_cache = TRUE, .cache_dir = tempfile("qc_"), .verbose = FALSE)
  expect_identical(calls, 1L)
})

test_that("a stored key holding a dot survives export, edit, import, export", {
  skip_if_not_installed("openxlsx")
  skip_if_not_installed("readxl")
  corp <- create_isolated_ae_corpus()
  stored <- list(`recording.date` = "2024-01-02", `session.notes` = "old")
  set_metadata(corp, stored)
  set_metadata(corp, stored, session = "0000")
  set_metadata(corp, stored, session = "0000", bundle = "msajc003")
  f <- tempfile(fileext = ".xlsx")
  export_metadata(corp, f)

  wb <- openxlsx::loadWorkbook(f)
  for (s in c("bundles", "sessions", "database")) {
    sheet <- openxlsx::read.xlsx(f, sheet = s)
    row <- if (s == "bundles") match("msajc003", sheet$bundle) else 1L
    for (h in names(stored)) {
      openxlsx::writeData(wb, s, "2025-05-05", startCol = match(h, names(sheet)),
                          startRow = row + 1L, colNames = FALSE)
    }
  }
  openxlsx::saveWorkbook(wb, f, overwrite = TRUE)
  set_metadata(corp, f)

  edited <- list(`recording.date` = "2025-05-05", `session.notes` = "2025-05-05")
  for (dir in c("", "0000_ses", "0000_ses/msajc003_bndl")) {
    m <- jsonlite::read_json(file.path(corp@basePath, dir, "METADATA.json"))
    expect_identical(m[names(stored)], edited, info = dir)
    expect_null(m[["recording"]], info = dir)
    expect_null(m[["session"]], info = dir)
  }
  expect_no_error(export_metadata(corp, f, overwrite = TRUE))
})

test_that("reset with an invalid replacement leaves the old file and cache alone", {
  scopes <- list(list(), list(session = "0000"),
                 list(session = "0000", bundle = "msajc003"))
  invalid <- list(list(Age = "about 30"), list("unnamed"))
  state <- function(corp) {
    f <- sort(list.files(corp@basePath, "(^METADATA\\.json|\\.meta_json)$",
                         recursive = TRUE, full.names = TRUE))
    con <- reindeer:::get_corpus_connection(corp)
    list(files = lapply(stats::setNames(f, f), readLines, warn = FALSE),
         cache = lapply(c("database", "session", "bundle"), function(l) {
           DBI::dbGetQuery(con, paste0("SELECT * FROM metadata_", l,
                                       " ORDER BY field_name"))
         }))
  }
  for (legacy in c(FALSE, TRUE)) {
    for (scope in scopes) {
      corp <- create_isolated_ae_corpus()
      do.call(set_metadata, c(list(corp, list(Speaker = "P9")), scope))
      if (legacy) {
        dir <- paste(c(corp@basePath, if (!is.null(scope$session)) "0000_ses",
                       if (!is.null(scope$bundle)) "msajc003_bndl"), collapse = "/")
        name <- c(scope$bundle, scope$session, "ae")[1]
        jsonlite::write_json(list(Old = "x"), file.path(dir, paste0(name, ".meta_json")),
                             auto_unbox = TRUE)
      }
      before <- state(corp)
      for (bad in invalid) {
        expect_error(do.call(set_metadata, c(list(corp, bad, reset = TRUE), scope)))
        expect_identical(state(corp), before)
      }
    }
  }
})

test_that("missing values are written as null and do not change a column's type", {
  corp <- create_isolated_ae_corpus()
  set_metadata(corp, list(Age = 30), session = "0000", bundle = "msajc010")
  set_metadata(corp, list(Age = NA_real_, extra = list(k = NULL, v = c(1, NA))),
               session = "0000", bundle = "msajc003")
  file <- file.path(corp@basePath, "0000_ses", "msajc003_bndl", "METADATA.json")
  m <- jsonlite::read_json(file)
  expect_true("Age" %in% names(m))
  expect_null(m$Age)
  expect_identical(m$extra, list(k = NULL, v = list(1L, NULL)))
  age <- function() get_metadata(corp)$Age
  expect_true(is.numeric(age()))
  cached <- age()
  Sys.setFileTime(file, Sys.time() + 10)
  reindeer:::gather_metadata(corp, verbose = FALSE)
  expect_identical(age(), cached)
  # an unrelated write keeps the null as it is
  set_metadata(corp, list(Other = "y"), session = "0000", bundle = "msajc003")
  expect_identical(jsonlite::read_json(file)[c("Age", "extra")], m[c("Age", "extra")])

  skip_if_not_installed("openxlsx")
  skip_if_not_installed("readxl")
  before <- readLines(file)
  f <- tempfile(fileext = ".xlsx")
  export_metadata(corp, f)
  set_metadata(corp, f)
  expect_identical(readLines(file), before)
})

test_that("import reads no file for a session or bundle the corpus does not have", {
  skip_if_not_installed("openxlsx")
  skip_if_not_installed("readxl")
  corp <- create_isolated_ae_corpus()
  # unparsable files where the unknown names would point: reading one aborts
  # with another message
  for (d in c("../x_ses", "x_bndl")) {
    dir.create(file.path(corp@basePath, d))
    writeLines("{", file.path(corp@basePath, d, "METADATA.json"))
  }
  refuse <- function(bundles, sessions, message) {
    f <- tempfile(fileext = ".xlsx")
    openxlsx::write.xlsx(list(bundles = bundles, sessions = sessions,
                              database = data.frame()), f)
    expect_error(set_metadata(corp, f), message, class = "reindeer_metadata_error")
  }
  none <- data.frame(session = character())
  refuse(data.frame(session = "0000", bundle = "../x", Speaker = "a"), none,
         "Unknown bundle")
  refuse(data.frame(session = character(), bundle = character()),
         data.frame(session = "../x", Speaker = "a"), "Unknown session")
})

test_that("an unrelated write does not add null fields to arrays of objects", {
  corp <- create_isolated_ae_corpus()
  dir <- file.path(corp@basePath, "0000_ses", "msajc003_bndl")
  file <- file.path(dir, "METADATA.json")
  writeLines(paste0(
    '{"team":[{"name":"A","role":"pi"},{"name":"B"}],',
    '"items":[{},{"a":1}],',
    '"deep":{"list":[{"in":{"x":1,"y":2},"sub":[{"p":1},{"q":2}]},{"in":{"x":3}},{"v":[1,2]}]}}'),
    file)
  reindeer:::gather_metadata(corp, verbose = FALSE)
  read <- function() jsonlite::read_json(file)[c("team", "items", "deep")]
  cache <- function() {
    DBI::dbGetQuery(reindeer:::get_corpus_connection(corp),
      "SELECT field_value FROM metadata_bundle WHERE bundle = 'msajc003'
       AND field_name IN ('team', 'items', 'deep') ORDER BY field_name")$field_value
  }
  before <- read()
  set_metadata(corp, list(Other = "y"), session = "0000", bundle = "msajc003")
  expect_identical(read(), before)
  expect_false(any(grepl("null", cache())))
})

test_that("data frames keep row names, one-column matrices and large numbers", {
  corp <- create_isolated_ae_corpus()
  file <- file.path(corp@basePath, "0000_ses", "msajc003_bndl", "METADATA.json")
  writeLines(paste0(
    '{"t":[{"a":1,"_row":"first"}],',
    '"n":[{"v":[1,null]},{"v":[2,3]}],',
    '"big":[{"id":1234567890123456,"in":{"id":1234567890123457}},{"b":0.1}]}'), file)
  reindeer:::gather_metadata(corp, verbose = FALSE)
  read <- function() jsonlite::read_json(file, bigint_as_char = TRUE)
  before <- read()
  write <- function(x) set_metadata(corp, x, session = "0000", bundle = "msajc003")
  write(list(Other = "y"))
  expect_identical(read()[names(before)], before)

  write(list(r = data.frame(a = c(1, NA), row.names = c("x", "y"))))
  expect_identical(read()$r, list(list(a = 1L, `_row` = "x"), list(`_row` = "y")))

  d <- data.frame(n = 1:2)
  d$v <- matrix(1:2)
  write(list(m = d))
  expect_identical(read()$m, list(list(n = 1L, v = list(1L)), list(n = 2L, v = list(2L))))

  text <- structure('{"not":"json"}', class = "json")
  d <- data.frame(n = 1)
  d$s <- text
  write(list(s = d))
  expect_identical(read()$s[[1]]$s, unclass(text))
})
