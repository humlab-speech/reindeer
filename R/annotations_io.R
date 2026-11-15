#' Read an annotation file (ELAN or Praat TextGrid)
#'
#' The format is taken from the file extension (`.eaf`, `.TextGrid`). Both
#' formats come back in one schema: a tibble with `level`, `labels`, `start`
#' and `end` in milliseconds, the same names and units a [segment_list] uses.
#'
#' @param path Path to a `.eaf` or `.TextGrid` file.
#' @return A tibble with columns `level`, `labels`, `start`, `end` (ms).
#' @seealso [write_annotations()]
#' @examples
#' tg <- tempfile(fileext = ".TextGrid")
#' write_annotations(collect(query(demo_corpus(), "Phonetic == V")), tg)
#' read_annotations(tg)
#' @export
read_annotations <- function(path) {
  ext <- tolower(tools::file_ext(path))
  raw <- switch(ext,
    eaf = read_eaf(path),
    textgrid = {
      tg <- read_textgrid(path)
      tg$start <- tg$start * 1000
      tg$end <- tg$end * 1000
      tg
    },
    cli::cli_abort(c("Unsupported annotation format {.val .{ext}}.",
                     "i" = "Use a {.val .eaf} or {.val .TextGrid} file.")))
  tibble::tibble(level = raw$tier, labels = raw$label, start = raw$start, end = raw$end)
}

#' Write a segment list as an ELAN or Praat TextGrid file
#'
#' The format is taken from the file extension (`.eaf`, `.TextGrid`).
#' `segs` needs `level`, `labels`, `start` and `end` (ms), as in the output of
#' [read_annotations()] and every [segment_list].
#'
#' A file describes one recording. If `path` is an existing directory,
#' `segs` may span several bundles: one file per bundle is written as
#' `<bundle>.<format>`, and `format` must be given.
#'
#' `segs` may also be a [corpus()]: every level of every bundle (or of the
#' `session` / `bundle` given in `...`) is written to `path` as
#' `<bundle>.eaf`, taken from the annotation files, with hierarchy, extra
#' attributes and exact sample positions. The EAFs are standard EAF 3.0;
#' `import_media(annotations = )` restores the bundles from them. With
#' `format = "TextGrid"` only the SEGMENT and EVENT levels are written (a
#' TextGrid has no hierarchy).
#'
#' @param segs A `segment_list`, data frame with `level`, `labels`, `start`,
#'   `end`, or a [corpus()].
#' @param path Output path ending in `.eaf` or `.TextGrid`, or a directory.
#' @param ... Passed to the format writer. For ELAN, `parents` (named vector,
#'   child level -> parent level) sets the tier hierarchy; by default it is
#'   taken from the corpus configuration.
#' @param format `"eaf"` or `"TextGrid"`; only used when `path` is a directory.
#' @return The path(s) written, invisibly.
#' @seealso [read_annotations()]
#' @examples
#' segs <- collect(query(demo_corpus(), "Phonetic == t"))
#' write_annotations(segs, tempfile(fileext = ".TextGrid"))
#' @export
write_annotations <- function(segs, path, ..., format = NULL) {
  if (S7::S7_inherits(segs, corpus)) {
    return(invisible(.write_corpus_annotations(segs, path, format, ...)))
  }
  if (S7::S7_inherits(segs, lazy_segment_list)) segs <- dplyr::collect(segs)
  if (dir.exists(path)) return(invisible(.write_annotations_split(segs, path, format, ...)))
  switch(tolower(tools::file_ext(path)),
    eaf = write_eaf(segs, path, ...),
    textgrid = write_textgrid(segs, path, ...),
    cli::cli_abort(c("Unsupported annotation format {.val .{tools::file_ext(path)}}.",
                     "i" = "Use a {.val .eaf} or {.val .TextGrid} path.")))
}

# Internal: one file per bundle into directory `dir`.
.write_annotations_split <- function(segs, dir, format, ...) {
  format <- tolower(format %||% "")
  if (!format %in% c("eaf", "textgrid")) {
    cli::cli_abort(c("{.arg path} is a directory: say which {.arg format} to write.",
                     "i" = "Use {.val eaf} or {.val TextGrid}."))
  }
  if (!all(c("session", "bundle") %in% names(segs))) {
    cli::cli_abort("{.arg segs} needs {.field session} and {.field bundle} columns to split by bundle.")
  }
  key <- paste(segs$session, segs$bundle, sep = "/")
  bundles <- unique(segs[, c("session", "bundle")])
  if (anyDuplicated(bundles$bundle)) {
    cli::cli_abort(c("Bundle names repeat across sessions: {.val {unique(bundles$bundle[duplicated(bundles$bundle)])}}.",
                     "i" = "Write each session to its own directory."))
  }
  ext <- if (format == "eaf") "eaf" else "TextGrid"
  vapply(unique(key), function(k) {
    f <- file.path(dir, paste0(sub("^[^/]*/", "", k), ".", ext))
    write_annotations(segs[key == k, ], f, ...)
    f
  }, character(1), USE.NAMES = FALSE)
}
