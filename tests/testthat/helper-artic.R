# Fixtures for the Artic server: a stand-in app build, and a driver for the
# session's handlers that needs no listening socket and no browser.

stub_artic <- function(features = c("bundleList", "timeAnchors"), envir = parent.frame()) {
  d <- tempfile("artic-stub-")
  dir.create(d, recursive = TRUE)
  writeLines("<html><body>stub</body></html>", file.path(d, "index.html"))
  jsonlite::write_json(
    list(name = "artic", version = "test", protocol = list(version = "0.0.2"),
         features = features),
    file.path(d, "artic-manifest.json"),
    auto_unbox = TRUE
  )
  withr::defer(unlink(d, recursive = TRUE), envir = envir)
  d
}

# annotate() a private copy of ae, capturing the server instead of starting it.
artic_server <- function(..., envir = parent.frame()) {
  dist <- stub_artic(envir = envir)
  corp <- create_isolated_ae_corpus()
  captured <- new.env()
  testthat::local_mocked_bindings(
    startServer = function(host, port, app) { captured$app <- app; NULL },
    .package = "httpuv", .env = envir
  )
  suppressMessages(annotate(corp, app_dir = dist, auto_open_url = "", use_viewer = FALSE, ...))
  list(app = captured$app, corp = corp, token = .serve_token(corp@basePath))
}

# A request as httpuv hands it over, by default from the server's own page.
artic_request <- function(server, origin = "http://127.0.0.1:17890", host = "127.0.0.1:17890",
                          token = server$token, ...) {
  query <- c(list(...), if (!is.null(token)) list(token = token))
  list(REQUEST_METHOD = "GET", PATH_INFO = "/media", HTTP_ORIGIN = origin, HTTP_HOST = host,
       QUERY_STRING = paste(names(query), unlist(query), sep = "=", collapse = "&"))
}

# Open a fake socket. `ask()` sends one message and returns the reply, or NULL.
artic_socket <- function(server, request = artic_request(server)) {
  state <- new.env()
  state$sent <- character()
  state$closed <- FALSE
  ws <- list(
    request = request,
    onMessage = function(f) state$receive <- f,
    onClose = function(f) NULL,
    send = function(x) state$sent <- c(state$sent, as.character(x)),
    close = function(...) state$closed <- TRUE
  )
  suppressMessages(server$app$onWSOpen(ws))
  list(
    accepted = function() !state$closed && !is.null(state$receive),
    ask = function(type, ...) {
      n <- length(state$sent)
      message <- jsonlite::toJSON(list(type = type, ..., callbackID = "1"), auto_unbox = TRUE)
      suppressMessages(state$receive(FALSE, message))
      if (length(state$sent) == n) return(NULL)
      jsonlite::fromJSON(state$sent[[length(state$sent)]], simplifyVector = FALSE)
    }
  )
}
