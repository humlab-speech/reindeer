# T6: edge cases of the Artic server helpers (no server needed).

test_that("range responses: 404, clamping, reversed and suffix ranges", {
  f <- withr::local_tempfile(fileext = ".wav"); writeBin(as.raw(1:100), f)
  expect_equal(.serve_file_response(file.path(tempdir(), "nope.wav"), "audio/wav")$status, 404L)
  past_end <- .serve_file_response(f, "audio/wav", "bytes=90-500")
  expect_equal(past_end$status, 206L)
  expect_length(past_end$body, 10)
  expect_equal(past_end$headers$`Content-Range`, "bytes 90-99/100")
  expect_equal(.serve_file_response(f, "audio/wav", "bytes=9-5")$status, 416L)
  expect_equal(.serve_file_response(f, "audio/wav", "bytes=100-")$status, 416L)   # first byte past the end
  expect_equal(.serve_file_response(f, "audio/wav", "bytes=a-b")$status, 416L)
  expect_equal(.serve_file_response(f, "audio/wav", "items=1-2")$status, 416L)
  one <- .serve_file_response(f, "audio/wav", "bytes=99-99")
  expect_equal(one$status, 206L); expect_length(one$body, 1)
})

test_that("guess_mime_type is case-insensitive and falls back to octet-stream", {
  expect_equal(guess_mime_type("A.WAV"), "audio/wav")
  expect_equal(guess_mime_type("x.jpeg"), guess_mime_type("x.jpg"))
  expect_equal(guess_mime_type("x.ogg"), guess_mime_type("x.oga"))
  expect_equal(guess_mime_type("noext"), "application/octet-stream")
  expect_equal(guess_mime_type("x.unknownext"), "application/octet-stream")
})

test_that(".parse_query_string handles plus, repeated '=', bare keys and empty parts", {
  q <- .parse_query_string("a=1+2&b=x=y&c&&=z")
  expect_equal(q$a, "1 2")
  expect_equal(q$b, "x=y")
  expect_equal(q$c, "")
  expect_equal(names(q), c("a", "b", "c"))
  expect_equal(.parse_query_string(NULL), list())
})

test_that(".safe_part refuses anything that can leave the bundle directory", {
  for (bad in list("..", "a..b", "a\\b", "/abs", "a\nb", "\t", NA_character_, NA, 1, NULL, character(0)))
    expect_false(.safe_part(bad), info = deparse(bad))
  for (ok in c("msajc003", "S 1", "a.b", "ünï"))
    expect_true(.safe_part(ok), info = ok)
})

test_that("reindeer_regexprl uses PCRE", {
  expect_equal(reindeer_regexprl("^a(?=b)", c("ab", "ac")), c(TRUE, FALSE))
})
