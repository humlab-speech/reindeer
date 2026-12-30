# ==============================================================================
# WHO MAY TALK TO THE LOCAL SERVER
# ==============================================================================
#
# The server listens on this computer only, but any web page open in a browser on
# this computer can reach it, and the browser sends the request. A request is
# therefore let in only when all of this holds:
#   * it carries the key that reindeer put in the address it handed out,
#   * its Origin, if it sends one, is the server's own page or one the user added
#     with options(reindeer.serve_origins = ),
#   * on a loopback server, its Host is a name the server answers to (so a
#     foreign name that resolves to 127.0.0.1 does not count as this server).

.serve_tokens <- new.env(parent = emptyenv())

#' The key a browser must present to use the server of one database
#'
#' One per database and R session: running annotate() again on the same corpus
#' lets an open tab reconnect, while a tab left over from another corpus is
#' refused.
#' @noRd
.serve_token <- function(base_path) {
  key <- normalizePath(base_path, mustWork = FALSE)
  if (is.null(.serve_tokens[[key]])) {
    .serve_tokens[[key]] <- paste(as.character(.random_bytes(24L)), collapse = "")
  }
  .serve_tokens[[key]]
}

# Unpredictable bytes that leave R's random number generator (and so the user's
# set.seed()) alone.
.random_bytes <- function(n) {
  if (file.exists("/dev/urandom")) {
    con <- file("/dev/urandom", "rb", raw = TRUE)
    on.exit(close(con))
    return(readBin(con, "raw", n))
  }
  rlang::check_installed("openssl", reason = "to secure the local annotation server.")
  openssl::rand_bytes(n)
}

# "scheme://host:port" of an address, as a browser writes it in Origin.
.url_origin <- function(url) {
  tolower(sub("^([A-Za-z][A-Za-z0-9+.-]*://[^/?#]+).*$", "\\1", url))
}

#' What one server accepts
#'
#' @param port,host Where the server listens.
#' @param token The key, see `.serve_token()`.
#' @param public_url The address the browser uses, when something (RStudio
#'   Server) sits between it and the server.
#' @param extra Origins the user added.
#' @noRd
.serve_policy <- function(port, host, token, public_url = NULL,
                          extra = getOption("reindeer.serve_origins")) {
  own <- paste0("http://", c("127.0.0.1", "localhost"), ":", port)
  public <- grep("://", public_url, value = TRUE, fixed = TRUE)
  origins <- unique(.url_origin(c(own, public, extra)))
  list(token = token,
       origins = origins,
       hosts = unique(sub("^[a-z0-9+.-]+://", "", origins)),
       loopback = host %in% c("127.0.0.1", "localhost", "::1"))
}

#' Why a request is refused, or NULL when it is let in
#' @noRd
.serve_refusal <- function(req, policy) {
  host <- tolower(req$HTTP_HOST %or_empty% "")
  if (policy$loopback && !host %in% policy$hosts) {
    return("unknown host name")
  }
  origin <- req$HTTP_ORIGIN
  if (!is.null(origin)) {
    # A server opened to the network is reached under names we cannot list, so
    # there a page served by this very server also counts.
    same_server <- !policy$loopback && identical(tolower(origin), paste0("http://", host))
    if (!same_server && !tolower(origin) %in% policy$origins) {
      return("page not allowed")
    }
  }
  if (!identical(.parse_query_string(req$QUERY_STRING)$token, policy$token)) {
    return("missing or wrong key")
  }
  NULL
}

# Let the (already accepted) page that asked read the reply.
.serve_cors <- function(req, res) {
  if (!is.null(req$HTTP_ORIGIN)) {
    res$headers$`Access-Control-Allow-Origin` <- req$HTTP_ORIGIN
    res$headers$Vary <- "Origin"
  }
  res
}

.serve_forbidden <- function(reason) {
  list(status = 403L, headers = list(`Content-Type` = "text/plain"),
       body = paste0("Forbidden: ", reason, "\r\n"))
}

#' Add the server address, with its key, to the address of an Artic page
#'
#' Only a page that may connect gets it: the key is never put into the address of
#' anything else.
#' @noRd
.artic_page_url <- function(url, socket_url, policy) {
  if (grepl("[?&]serverUrl=", url) || !.url_origin(url) %in% policy$origins) {
    return(url)
  }
  paste0(url, if (grepl("?", url, fixed = TRUE)) "&" else "?",
         "serverUrl=", utils::URLencode(socket_url, reserved = TRUE))
}
