# Who may talk to the local Artic server, and what they may touch.
# Any web page open in a browser on this computer can reach a local server.

own <- "http://127.0.0.1:17890"

# The files of one bundle of the served corpus.
bundle_file <- function(server, ext, bundle = "msajc003") {
  file.path(server$corp@basePath, "0000_ses", paste0(bundle, "_bndl"), paste0(bundle, ext))
}
track <- function(ext, bytes = "not a track") {
  list(fileExtension = ext, encoding = "BASE64", data = jsonlite::base64_enc(charToRaw(bytes)))
}
loaded <- function(socket, bundle = "msajc003") {
  socket$ask("GETBUNDLE", name = bundle, session = "0000")$data
}
save_bundle <- function(socket, annotation, tracks = list()) {
  socket$ask("SAVEBUNDLE",
             data = list(session = "0000", annotation = annotation, ssffFiles = tracks))
}

test_that("the server's own page, with the key, is let in", {
  skip_if_not_installed("httpuv")
  server <- artic_server()
  for (name in c("127.0.0.1:17890", "localhost:17890")) {
    socket <- artic_socket(server, artic_request(server, origin = paste0("http://", name),
                                                 host = name))
    expect_true(socket$accepted(), info = name)
  }
  # Artic connects to "localhost" from a page on 127.0.0.1, and the reverse
  expect_true(artic_socket(server, artic_request(server, host = "localhost:17890"))$accepted())
  # a script on this computer sends no Origin; the key still decides
  expect_true(artic_socket(server, artic_request(server, origin = NULL))$accepted())
})

test_that("anything else is turned away and never heard", {
  skip_if_not_installed("httpuv")
  server <- artic_server()
  refused <- list(
    "another web page, even with the key" = artic_request(server, origin = "https://example.org"),
    "a sandboxed or file:// page" = artic_request(server, origin = "null"),
    "a page on another local port" = artic_request(server, origin = "http://127.0.0.1:8000"),
    "no key" = artic_request(server, token = NULL),
    "a wrong key" = artic_request(server, token = strrep("0", 48)),
    "a foreign name resolving here" = artic_request(server, host = "example.org:17890",
                                                    origin = NULL)
  )
  for (case in names(refused)) {
    socket <- artic_socket(server, refused[[case]])
    expect_false(socket$accepted(), info = case)
  }
})

test_that("options(reindeer.serve_origins) lets another page in, still only with the key", {
  skip_if_not_installed("httpuv")
  withr::local_options(reindeer.serve_origins = "http://localhost:9000/")
  server <- artic_server()
  dev <- function(...) artic_request(server, origin = "http://localhost:9000", ...)
  expect_true(artic_socket(server, dev())$accepted())
  expect_false(artic_socket(server, dev(token = NULL))$accepted())
})

test_that("a server opened to the network accepts its own page under any name", {
  policy <- .serve_policy(17890, "0.0.0.0", "k")
  request <- list(HTTP_HOST = "lab-pc:17890", HTTP_ORIGIN = "http://lab-pc:17890",
                  QUERY_STRING = "token=k")
  expect_null(.serve_refusal(request, policy))
  request$HTTP_ORIGIN <- "http://example.org"
  expect_equal(.serve_refusal(request, policy), "page not allowed")
})

test_that("RStudio Server's proxy address is one of the server's own", {
  policy <- .serve_policy(17890, "127.0.0.1", "k", "https://lab.example.org/p/1a2b/")
  request <- list(HTTP_HOST = "lab.example.org", HTTP_ORIGIN = "https://lab.example.org",
                  QUERY_STRING = "token=k")
  expect_null(.serve_refusal(request, policy))
})

test_that("the key is per database, long, and leaves R's random numbers alone", {
  set.seed(1)
  before <- .Random.seed
  a <- .serve_token(tempfile())
  expect_identical(.Random.seed, before)
  expect_match(a, "^[0-9a-f]{48}$")
  expect_false(identical(a, .serve_token(tempfile())))
  path <- tempfile()
  expect_identical(.serve_token(path), .serve_token(path))
})

test_that("only a page that may connect is given the key", {
  policy <- .serve_policy(17890, "127.0.0.1", "k")
  socket <- "ws://127.0.0.1:17890/?token=k"
  expect_equal(.artic_page_url(paste0(own, "/?autoConnect=true"), socket, policy),
               paste0(own, "/?autoConnect=true&serverUrl=ws%3A%2F%2F127.0.0.1%3A17890%2F%3Ftoken%3Dk"))
  for (url in c("https://example.org/?autoConnect=true",
                paste0(own, "/?serverUrl=ws%3A%2F%2Felsewhere")))
    expect_identical(.artic_page_url(url, socket, policy), url)
})

test_that("annotate() opens a page that can connect, on the port asked for", {
  skip_if_not_installed("httpuv")
  dist <- stub_artic()
  corp <- create_isolated_ae_corpus()
  testthat::local_mocked_bindings(startServer = function(host, port, app) NULL,
                                  .package = "httpuv")
  opened <- NULL
  suppressMessages(annotate(corp, app_dir = dist, port = 18123, use_viewer = FALSE,
                            browser = function(url) opened <<- url))
  expect_match(opened, "^http://127.0.0.1:18123/\\?autoConnect=true&serverUrl=ws")
  expect_match(opened, paste0("token%3D", .serve_token(corp@basePath)), fixed = FALSE)
  # the server address names the database, so Artic keeps each one's drafts apart
  uuid <- jsonlite::read_json(file.path(corp@basePath, "ae_DBconfig.json"))$UUID
  expect_match(opened, paste0("%3Fdb%3D", uuid, "%26token%3D"), fixed = TRUE)
})

test_that("bundles outside the session can be neither read nor written", {
  skip_if_not_installed("httpuv")
  server <- artic_server(bundle_pattern = "^msajc003$")
  socket <- artic_socket(server)
  annotation <- loaded(socket)$annotation

  expect_equal(socket$ask("GETBUNDLE", name = "msajc010", session = "0000")$status$message,
               "Bundle is not part of this session")
  annotation$name <- "msajc010"
  before <- tools::md5sum(bundle_file(server, "_annot.json", "msajc010"))
  expect_equal(save_bundle(socket, annotation)$status$type, "ERROR")
  expect_identical(tools::md5sum(bundle_file(server, "_annot.json", "msajc010")), before)
})

test_that("saving writes registered track files only, and nothing on refusal", {
  skip_if_not_installed("httpuv")
  server <- artic_server()
  socket <- artic_socket(server)
  annotation <- loaded(socket)$annotation
  files <- c(bundle_file(server, ".wav"), bundle_file(server, "_annot.json"),
             bundle_file(server, ".fms"))
  before <- tools::md5sum(files)

  for (ext in c("wav", "WAV", "json", "f0")) {
    reply <- save_bundle(socket, annotation, list(track("fms"), track(ext)))
    expect_equal(reply$status$type, "ERROR", info = ext)
    expect_match(reply$status$message, "Not a registered track file", info = ext)
  }
  expect_identical(tools::md5sum(files), before)

  # what Artic does on save, sending every track back, still works
  reply <- save_bundle(socket, annotation,
                       list(track("dft", "new spectrum"), track("fms", "new formants")))
  expect_equal(reply$status$type, "SUCCESS")
  expect_identical(readLines(bundle_file(server, ".dft"), warn = FALSE), "new spectrum")
  expect_identical(readLines(bundle_file(server, ".fms"), warn = FALSE), "new formants")
  expect_identical(tools::md5sum(files[1]), before[1])
})

test_that("/media serves this session's recordings to its own page, with the key", {
  skip_if_not_installed("httpuv")
  server <- artic_server(bundle_pattern = "^msajc003$")
  get <- function(..., bundle = "msajc003", ext = "wav") {
    server$app$call(artic_request(server, ..., session = "0000", bundle = bundle,
                                  fileExtension = ext))
  }
  ok <- get()
  expect_equal(ok$status, 200L)
  expect_equal(basename(ok$body$file), "msajc003.wav")
  expect_equal(ok$headers$`Access-Control-Allow-Origin`, own)
  expect_null(get(origin = NULL)$headers$`Access-Control-Allow-Origin`)
  # the page on 127.0.0.1 fetching from "localhost" may read the reply
  expect_equal(get(host = "localhost:17890")$headers$`Access-Control-Allow-Origin`, own)

  expect_equal(get(token = NULL)$status, 403L)
  expect_equal(get(origin = "https://example.org")$status, 403L)
  expect_null(get(origin = "https://example.org")$headers$`Access-Control-Allow-Origin`)
  expect_equal(get(ext = "fms")$status, 403L)
  expect_equal(get(bundle = "msajc010")$status, 403L)
})

test_that("the audio address handed to Artic carries the key", {
  skip_if_not_installed("httpuv")
  server <- artic_server()
  url <- loaded(artic_socket(server))$mediaFile$data
  expect_match(url, paste0("&token=", server$token, "$"))
})
