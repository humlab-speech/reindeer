test_that("every R/ file is listed in DESCRIPTION Collate (unlisted files are not installed)", {
  desc <- test_path("..", "..", "DESCRIPTION")
  skip_if_not(file.exists(desc) && dir.exists(test_path("..", "..", "R")), "source tree not available")
  collate <- read.dcf(desc, fields = "Collate")[1, 1]
  skip_if(is.na(collate), "no Collate field")
  listed <- gsub("'", "", strsplit(trimws(collate), "\\s+")[[1]])
  files <- list.files(test_path("..", "..", "R"), pattern = "\\.[Rr]$")
  expect_setequal(setdiff(files, listed), character())
})
