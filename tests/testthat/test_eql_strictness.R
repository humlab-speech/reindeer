# Labels emuR rejects must not be searched for literally: reindeer used to
# return an empty result where emuR signals a syntax error.

expect_query_error <- function(q, pattern) {
  cnd <- tryCatch(parse_eql_query(q), error = function(e) e)
  expect_s3_class(cnd, "reindeer_query_error")
  expect_match(paste(c(cnd$message, cnd$body), collapse = "\n"), pattern, info = q)
}

test_that("an unterminated quote is an error", {
  expect_query_error("Phonetic == 'unterminated", "closing single quote")
  expect_query_error("Phonetic =~ 'abc", "closing single quote")
})

test_that("an unquoted label carrying an operator is an error", {
  expect_query_error("Phonetic == t Phonetic == k", "contains an operator")
  expect_query_error("Phonetic == t & & Phonetic == k", "contains an operator")
  expect_query_error("Phonetic != a =~ b", "contains an operator")
})

test_that("quoting makes such labels legal", {
  expect_equal(parse_eql_query("Phonetic == 'a == b'")$value, "a == b")
  expect_equal(parse_eql_query("Phonetic == 't &'")$value, "t &")
})

test_that("empty label alternatives are an error", {
  expect_query_error("Phonetic == |t", "alternatives cannot be empty")
  expect_query_error("Phonetic == t||k", "alternatives cannot be empty")
})

test_that("labels that merely contain operator characters still parse", {
  expect_equal(parse_eql_query("Text == R&B")$value, "R&B")
  expect_equal(parse_eql_query("Phonetic =~ (?=t)")$value, "(?=t)")
  expect_equal(parse_eql_query("Phonetic == a-b")$value, "a-b")
})

test_that("quoted alternatives and embedded apostrophes are not unterminated quotes", {
  expect_equal(parse_eql_query("Phonetic == 'm'|'n'")$alternatives, c("m", "n"))
  expect_equal(parse_eql_query("Text == don't")$value, "don't")
})
