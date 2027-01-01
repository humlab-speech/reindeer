# Cell layout of metadata workbooks. Pure: no corpus access, nothing written.
# One column per leaf, headed by its path joined with ".".

.excel_prefixes <- c("recording", "Content", "dsp", "participant", "project",
                     "funding", "annotation", "session")

.excel_cache <- new.env(parent = emptyenv())

#' Field types of the registry, named by header
#' @noRd
.excel_registry <- function() {
  if (is.null(.excel_cache$fields)) {
    fields <- jsonlite::read_json(
      system.file("schemas/tundra/fields.json", package = "reindeer", mustWork = TRUE))
    .excel_cache$fields <- list(
      paths = lapply(fields, function(f) as.character(unlist(f$path))),
      types = vapply(fields, function(f) f$type, character(1)))
    names(.excel_cache$fields$types) <-
      vapply(.excel_cache$fields$paths, paste, character(1), collapse = ".")
    names(.excel_cache$fields$paths) <- names(.excel_cache$fields$types)
  }
  .excel_cache$fields
}

#' Registry type of a path, `""` for a field the registry does not know
#' @noRd
.excel_type <- function(path) {
  type <- .excel_registry()$types[paste(path, collapse = ".")]
  if (is.na(type)) "" else unname(type)
}

#' The path a column header stands for
#' @noRd
.excel_path <- function(header) {
  known <- .excel_registry()$paths[[header, exact = TRUE]]
  if (!is.null(known)) return(known)
  parts <- strsplit(header, ".", fixed = TRUE)[[1]]
  split <- length(parts) > 1L && parts[1] %in% .excel_prefixes && all(nzchar(parts)) &&
    !endsWith(header, ".")
  if (split) parts else header
}

#' One row of a sheet: header -> cell, from one level's metadata
#' @noRd
.excel_flatten <- function(data) {
  out <- list()
  walk <- function(value, path) {
    if (is.null(value)) return(invisible())
    if (is.list(value) && length(value) > 0L && !is.null(names(value))) {
      # an object is spread over columns only if every header reads back as its path
      children <- lapply(names(value), function(k) c(path, k))
      if (all(vapply(children, function(p) {
        identical(.excel_path(paste(p, collapse = ".")), p)
      }, logical(1)))) {
        for (i in seq_along(value)) walk(value[[i]], children[[i]])
        return(invisible())
      }
    }
    header <- paste(path, collapse = ".")
    if (header %in% names(out)) {
      cli::cli_abort("Two metadata fields share the column {.val {header}}.",
                     class = c("reindeer_metadata_error", "reindeer_error"))
    }
    out[[header]] <<- .excel_cell(value, path)
  }
  for (k in names(data)) walk(data[[k]], k)
  out
}

#' One leaf value as a cell
#' @noRd
.excel_cell <- function(value, path) {
  if (inherits(value, "Date")) value <- format(value, "%Y-%m-%d")
  if (inherits(value, "POSIXt")) value <- format(value, "%Y-%m-%dT%H:%M:%S")
  if (!is.list(value) && length(value) == 1L) return(unname(value))
  items <- as.list(value)
  plain <- .excel_type(path) == "textlist" && length(items) > 0L && is.null(names(items)) &&
    all(vapply(items, function(v) {
      is.character(v) && length(v) == 1L && nzchar(v) && !grepl(";", v, fixed = TRUE)
    }, logical(1)))
  if (plain) return(paste(unlist(items), collapse = "; "))
  if (!is.list(value)) value <- items
  .metadata_json(value)
}

#' The R value of a non-empty cell
#' @noRd
.excel_value <- function(cell, path) {
  type <- .excel_type(path)
  if (inherits(cell, "POSIXt")) {
    # Excel keeps a bare time of day as a date before 1900
    time <- format(cell, "%H:%M:%S", tz = "UTC")
    cell <- if (type == "time" || format(cell, "%Y", tz = "UTC") < "1900") sub(":00$", "", time)
            else if (time == "00:00:00") format(cell, "%Y-%m-%d", tz = "UTC")
            else format(cell, "%Y-%m-%dT%H:%M:%S", tz = "UTC")
  }
  if (is.character(cell) && grepl("^\\s*[[{]", cell) && isTRUE(c(jsonlite::validate(cell)))) {
    return(jsonlite::fromJSON(cell, simplifyVector = FALSE))
  }
  if (type == "textlist") {
    items <- trimws(strsplit(.excel_text(cell), ";", fixed = TRUE)[[1]])
    return(as.list(items[nzchar(items)]))
  }
  if (type %in% c("text", "suggest", "enum", "date", "time")) return(.excel_text(cell))
  cell
}

#' A cell as text, as Excel shows it
#' @noRd
.excel_text <- function(cell) {
  if (is.numeric(cell)) format(cell, digits = 15, scientific = FALSE, trim = TRUE)
  else as.character(cell)
}

#' Do two cells hold the same value? Excel keeps 15 digits, and older exports
#' wrote numbers and logicals as text.
#' @noRd
.excel_same <- function(a, b) {
  if (is.null(b)) return(FALSE)
  if (is.numeric(a) && is.numeric(b)) return(signif(a, 15) == signif(b, 15))
  identical(.excel_text(a), .excel_text(b))
}

#' A number or boolean cell keeps the type of the stored value: over a string it
#' is that string if it means the same, else a new string; 1 and 0 over a
#' logical are logicals
#' @noRd
.excel_retype <- function(cell, old) {
  if (!is.numeric(cell) && !is.logical(cell)) return(cell)
  if (is.logical(old) && cell %in% c(0, 1)) return(as.logical(cell))
  if (!is.character(old)) return(cell)
  meant <- suppressWarnings(if (is.numeric(cell)) as.numeric(old) else as.logical(old))
  same <- !is.na(meant) && signif(meant, 15) == signif(cell, 15)
  if (same) old else .excel_text(cell)
}

#' The metadata a sheet row changes, compared with what the scope holds now
#' @noRd
.excel_changes <- function(row, current) {
  have <- .excel_flatten(current)
  meta <- list()
  nest <- function(value, path) {
    for (k in rev(path)) value <- stats::setNames(list(value), k)
    value
  }
  for (header in names(row)) {
    cell <- row[[header]]
    if (length(cell) == 0L || is.na(cell) || identical(cell, "")) next
    old <- have[[header, exact = TRUE]]
    cell <- .excel_retype(cell, old)
    if (.excel_same(cell, old)) next
    # a key the scope already holds is the path, dots and all
    literal <- header %in% names(current)
    path <- if (literal) header else .excel_path(header)
    # a number retyped in a text cell stays a number
    if (is.character(cell) && is.numeric(old)) {
      number <- suppressWarnings(as.numeric(cell))
      if (!is.na(number)) cell <- number
    }
    # an object in one cell is compared leaf by leaf
    new <- .excel_flatten(nest(.excel_value(cell, path), path))
    for (leaf in names(new)) {
      if (.excel_same(new[[leaf]], have[[leaf, exact = TRUE]])) next
      p <- if (literal && leaf == header) header else .excel_path(leaf)
      meta <- .merge_metadata(meta, nest(.excel_value(new[[leaf]], p), p))
    }
  }
  meta
}
