skip_if_not_installed("openxlsx")
skip_if_not_installed("readxl")

meta_files <- function(corp) {
  f <- sort(list.files(corp@basePath, "^METADATA\\.json$", recursive = TRUE, full.names = TRUE))
  stats::setNames(lapply(f, jsonlite::read_json), f)
}

rich_corpus <- function() {
  corp <- create_isolated_ae_corpus()
  set_metadata(corp, list(Project = "Röst åäö", ratio = 0.1 + 0.2, tags = list("x", "y"),
                          `note.v2` = "a; b", code = "007", flag = TRUE, looks = "[1]",
                          extra = list(deep = list(k = 1)), none = stats::setNames(list(), character(0))))
  set_metadata(corp, list(Age = 30, Speaker = "007"), session = "0000")
  set_metadata(corp, list(recording = list(date = "2024-01-02", time = "10:30", location = "Umeå"),
                          dsp = list(functions = list(trk_pitch_swipe = list(voicing_threshold = 0.45))),
                          Content = list(Genre = list("a", "b"), Task = list("x;y", "z")),
                          Age = "25"),
               session = "0000", bundle = "msajc003")
  set_metadata(corp, list(code = 7), session = "0000", bundle = "msajc010")
  corp
}

test_that("export then import leaves every METADATA.json equal", {
  corp <- rich_corpus()
  before <- meta_files(corp)
  f <- tempfile(fileext = ".xlsx")
  export_metadata(corp, f)
  set_metadata(corp, f)
  expect_identical(meta_files(corp), before)
})

test_that("an exported workbook restores the metadata of a corpus without any", {
  corp <- rich_corpus()
  before <- meta_files(corp)
  f <- tempfile(fileext = ".xlsx")
  export_metadata(corp, f)
  other <- create_isolated_ae_corpus()
  set_metadata(other, f)
  after <- meta_files(other)
  rel <- function(x, corp) stats::setNames(x, sub(corp@basePath, "", names(x), fixed = TRUE))
  before <- rel(before, corp)
  after <- rel(after, other)
  # "note.v2" is one key; "[1]" and 0.1 + 0.2 are limits of the cell format
  for (n in names(before)) {
    for (k in setdiff(names(before[[n]]), c("looks", "ratio", "none"))) {
      expect_equal(after[[n]][[k]], before[[n]][[k]], info = paste(n, k))
    }
  }
})

test_that("a JSON cell in an old export imports as an object", {
  corp <- create_isolated_ae_corpus()
  f <- tempfile(fileext = ".xlsx")
  openxlsx::write.xlsx(list(
    bundles = data.frame(session = "0000", bundle = "msajc003",
                         recording = "{\"date\":\"2024-01-02\",\"location\":\"lab\"}"),
    sessions = data.frame(session = character()),
    database = data.frame()), f)
  set_metadata(corp, f)
  m <- jsonlite::read_json(file.path(corp@basePath, "0000_ses", "msajc003_bndl", "METADATA.json"))
  expect_identical(m$recording, list(date = "2024-01-02", location = "lab"))
})

test_that("edited cells are typed by the field registry and the stored value", {
  corp <- create_isolated_ae_corpus()
  set_metadata(corp, list(Age = 30), session = "0000", bundle = "msajc003")
  f <- tempfile(fileext = ".xlsx")
  openxlsx::write.xlsx(list(
    bundles = data.frame(session = "0000", bundle = "msajc003", Content.Genre = "solo",
                         recording.date = as.Date("2024-03-04"), Age = "41", Speaker = 12, id = "007"),
    sessions = data.frame(session = character()),
    database = data.frame()), f)
  set_metadata(corp, f)
  m <- jsonlite::read_json(file.path(corp@basePath, "0000_ses", "msajc003_bndl", "METADATA.json"))
  expect_identical(m$Content$Genre, list("solo"))
  expect_identical(m$recording$date, "2024-03-04")
  expect_identical(m$Age, 41L)
  expect_identical(m$Speaker, "12")
  expect_identical(m$id, "007")
})

test_that("headers split only for known prefixes", {
  expect_identical(.excel_path("recording.date"), c("recording", "date"))
  expect_identical(.excel_path("dsp.functions.f.p"), c("dsp", "functions", "f", "p"))
  expect_identical(.excel_path("note.v2"), "note.v2")
  expect_identical(.excel_path("session"), "session")
  expect_identical(names(.excel_flatten(list(recording = list(`a.b` = 1)))), "recording")
})
