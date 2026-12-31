#' Metadata of one scope as its file holds it (arrays stay arrays)
#' @noRd
.scope_metadata <- function(base, session = NULL, bundle = NULL) {
  dir <- paste(c(base, if (!is.null(session)) paste0(session, "_ses"),
                 if (!is.null(bundle)) paste0(bundle, "_bndl")), collapse = "/")
  name <- if (!is.null(bundle)) bundle
          else if (!is.null(session)) session
          else sub("_emuDB$", "", basename(base))
  f <- .resolve_metadata_file(dir, name)
  if (is.na(f)) list() else .read_metadata_file(f, simplifyVector = FALSE)
}

#' One sheet: the key columns, then one column per field. A column holding more
#' than one type is a list, so that every cell keeps its own.
#' @noRd
.excel_table <- function(keys, rows, mandatory = character()) {
  out <- keys
  for (h in setdiff(unique(c(unlist(lapply(rows, names)), mandatory)), names(keys))) {
    cells <- lapply(rows, function(r) r[[h, exact = TRUE]])
    filled <- !vapply(cells, is.null, logical(1))
    cells[!filled] <- list(NA)
    kinds <- unique(vapply(cells[filled], function(v) {
      if (is.numeric(v)) "numeric" else class(v)[1]
    }, character(1)))
    long <- vapply(cells, function(v) is.character(v) && nchar(v) > 32767L, logical(1))
    if (any(long)) {
      cli::cli_abort("Field {.val {h}} is longer than an Excel cell can hold.",
                     class = c("reindeer_metadata_error", "reindeer_error"))
    }
    out[[h]] <- if (length(kinds) > 1L) I(cells) else unlist(cells)
  }
  out
}

#' Write a table from `.excel_table()` to a new sheet
#' @noRd
.excel_sheet <- function(wb, sheet, table) {
  plain <- table
  mixed <- which(vapply(table, inherits, logical(1), "AsIs"))
  plain[mixed] <- list(rep(NA_character_, nrow(table)))
  openxlsx::writeDataTable(wb, sheet, x = plain, keepNA = FALSE, withFilter = FALSE)
  for (j in mixed) {
    for (i in seq_len(nrow(table))) {
      v <- table[[j]][[i]]
      if (!is.na(v)) openxlsx::writeData(wb, sheet, v, startCol = j, startRow = i + 1L, colNames = FALSE)
    }
  }
}

#' Export metadata to Excel file
#'
#' Creates a multi-sheet Excel workbook with bundle, session, and database
#' metadata. Requires the \pkg{openxlsx} package.
#'
#' @param corpus_obj A corpus object
#' @param Excelfile Output path for the Excel file
#' @param overwrite Overwrite existing file (default: FALSE)
#' @param mandatory Character vector of metadata columns to always include,
#'   even if empty (default: \code{c("Age", "Gender")})
#' @return A data.frame of bundle metadata, invisibly
#'
#' @examplesIf requireNamespace("openxlsx", quietly = TRUE)
#' xlsx <- tempfile(fileext = ".xlsx")
#' export_metadata(demo_corpus(), xlsx)
#' openxlsx::getSheetNames(xlsx)
#' @export
export_metadata <- function(corpus_obj, Excelfile, overwrite = FALSE, 
                           mandatory = c("Age", "Gender")) {
  
  if (!overwrite && file.exists(Excelfile)) {
    cli::cli_abort("File {.path {Excelfile}} exists. Use overwrite=TRUE to replace.")
  }
  
  con <- get_connection(corpus_obj)
  db_uuid <- get_db_uuid(corpus_obj)
  base <- corpus_obj@basePath

  # Read from the files, which hold the exact values. Each level's own values
  # only: inherited ones live on their own sheets, so importing the workbook
  # does not copy them down to every bundle.
  bundles <- DBI::dbGetQuery(con,
    "SELECT session, name AS bundle FROM bundle WHERE db_uuid = ? ORDER BY session, name",
    params = list(db_uuid))
  bundle_metadata <- .excel_table(bundles, lapply(seq_len(nrow(bundles)), function(i) {
    .excel_flatten(.scope_metadata(base, bundles$session[i], bundles$bundle[i]))
  }), mandatory)

  sessions <- data.frame(session = sort(list_sessions_from_cache(con, db_uuid)$name))
  session_metadata <- .excel_table(sessions, lapply(sessions$session, function(s) {
    .excel_flatten(.scope_metadata(base, s))
  }), mandatory)

  database <- .excel_flatten(.scope_metadata(base))
  db_df <- if (length(database) > 0L) {
    .excel_table(data.frame(row.names = 1L), list(database))
  } else {
    data.frame()
  }

  # Create Excel workbook
  if (requireNamespace("openxlsx", quietly = TRUE)) {
    wb <- openxlsx::createWorkbook(paste(corpus_obj@dbName, "metadata"))
    
    # Bundles sheet
    openxlsx::addWorksheet(wb, "bundles")
    .excel_sheet(wb, "bundles", bundle_metadata)
    openxlsx::freezePane(wb, "bundles", firstActiveCol = 3)
    openxlsx::setColWidths(wb, "bundles", cols = 3:30, widths = 18)
    
    # Sessions sheet
    openxlsx::addWorksheet(wb, "sessions")
    .excel_sheet(wb, "sessions", session_metadata)
    openxlsx::freezePane(wb, "sessions", firstActiveCol = 2)
    openxlsx::setColWidths(wb, "sessions", cols = 2:30, widths = 18)
    
    # Database sheet
    openxlsx::addWorksheet(wb, "database")
    if (nrow(db_df) > 0) {
      .excel_sheet(wb, "database", db_df)
    } else {
      openxlsx::writeComment(wb, "database", col = 1, row = 1,
        openxlsx::createComment(
          "Set database-wide metadata by adding column headers and values",
          author = "Reindeer"
        ))
    }
    
    openxlsx::saveWorkbook(wb, file = Excelfile, overwrite = overwrite)
    cli::cli_alert_success("Metadata exported to {.path {Excelfile}}")
  } else {
    cli::cli_abort("Package {.pkg openxlsx} required for Excel export")
  }
  
  invisible(bundle_metadata)
}

#' Import metadata from Excel file
#'
#' Reads bundle, session, and database metadata from an Excel workbook
#' (as created by \code{\link{export_metadata}}) and writes the cells that
#' differ from the metadata files back to them and to the SQLite cache. Empty
#' cells remove nothing.
#'
#' @param corpus_obj A corpus object
#' @param Excelfile Path to Excel file to import
#' @return The corpus object, invisibly
#'
#' @examplesIf interactive()
#' corp <- corpus("path/to/db_emuDB")
#' import_metadata(corp, "corpus_metadata.xlsx")
#'
#' @noRd
import_metadata <- function(corpus_obj, Excelfile) {
    
  if (!file.exists(Excelfile)) {
    cli::cli_abort("File {.path {Excelfile}} does not exist")
  }
  
  if (!requireNamespace("readxl", quietly = TRUE)) {
    cli::cli_abort("Package {.pkg readxl} required for Excel import")
  }

  # Cell by cell types: a column may hold both the text "007" and the number 7.
  read <- function(sheet) {
    as.data.frame(readxl::read_excel(Excelfile, sheet = sheet, col_types = "list",
                                     trim_ws = FALSE, .name_repair = "minimal"),
                  optional = TRUE)
  }
  bundle_meta <- read("bundles")
  session_meta <- read("sessions")
  db_meta <- if ("database" %in% readxl::excel_sheets(Excelfile)) read("database") else data.frame()

  # Plan every write first and validate the whole workbook: a bad row must
  # abort before the first file is touched (all-or-nothing).
  ops <- list()
  row_of <- function(df, i, drop) {
    lapply(as.list(df)[!names(df) %in% drop], function(column) column[[i]])
  }
  key <- function(df, name, i) if (name %in% names(df)) as.character(df[[name]][[i]])
  # Sheet names go into a file path only once the corpus is known to have them;
  # an unknown one is compared with nothing and refused by the validation.
  known <- list_bundles_from_cache(get_corpus_connection(corpus_obj), corpus_obj@.uuid)
  plan <- function(level, row, session = NULL, bundle = NULL) {
    found <- switch(level,
      database = TRUE,
      session = session %in% known$session,
      bundle = any(known$session == session & known$name == bundle, na.rm = TRUE))
    current <- if (found) .scope_metadata(corpus_obj@basePath, session, bundle) else list()
    ops[[length(ops) + 1L]] <<- list(level = level, session = session, bundle = bundle,
                                     meta = .excel_changes(row, current))
  }
  if (all(c("session", "bundle") %in% names(bundle_meta))) {
    for (i in seq_len(nrow(bundle_meta))) {
      plan("bundle", row_of(bundle_meta, i, c("session", "bundle")),
           key(bundle_meta, "session", i), key(bundle_meta, "bundle", i))
    }
  }
  if ("session" %in% names(session_meta)) {
    for (i in seq_len(nrow(session_meta))) {
      plan("session", row_of(session_meta, i, "session"), key(session_meta, "session", i))
    }
  }
  if (nrow(db_meta) > 0) plan("database", row_of(db_meta, 1L, character()))
  ops <- Filter(function(o) length(o$meta) > 0, ops)
  .validate_import_plan(corpus_obj, ops, bundle_meta, session_meta, Excelfile)

  # Bulk import: suppress per-row FAIR regeneration, then regenerate once at
  # the end so hundreds of add_metadata() calls don't each rewrite artifacts.
  old_suppress <- getOption("reindeer._auto_cmdi_suppress", FALSE)
  options(reindeer._auto_cmdi_suppress = TRUE)
  on.exit(options(reindeer._auto_cmdi_suppress = old_suppress), add = TRUE)

  for (o in ops) {
    add_metadata(corpus_obj, o$meta, session = o$session, bundle = o$bundle)
  }

  # Rebuild cache
  cli::cli_alert_info("Rebuilding metadata cache...")
  gather_metadata(corpus_obj, verbose = FALSE)

  # Restore auto-regeneration and emit FAIR artifacts once for the whole batch.
  options(reindeer._auto_cmdi_suppress = old_suppress)
  .auto_describe(corpus_obj)

  cli::cli_alert_success("Metadata imported from {.path {Excelfile}}")

  invisible(corpus_obj)
}

#' Check a planned Excel import against the corpus before anything is written
#' @noRd
.validate_import_plan <- function(corpus_obj, ops, bundle_meta, session_meta, file) {
  fail <- function(msg) {
    cli::cli_abort(c("Cannot import {.path {file}}; nothing was written.", "x" = msg),
                   class = c("reindeer_metadata_error", "reindeer_error"))
  }
  if (!all(c("session", "bundle") %in% names(bundle_meta))) {
    fail("Sheet {.val bundles} needs {.field session} and {.field bundle} columns.")
  }
  if (!"session" %in% names(session_meta)) {
    fail("Sheet {.val sessions} needs a {.field session} column.")
  }
  con <- get_corpus_connection(corpus_obj)
  known_b <- list_bundles_from_cache(con, corpus_obj@.uuid)
  known_s <- unique(known_b$session)
  for (o in ops) {
    if (o$level != "database") {
      if (is.na(o$session) || !o$session %in% known_s) {
        fail("Unknown session {.val {o$session}}.")
      }
    }
    if (o$level == "bundle" &&
        !any(known_b$session == o$session & known_b$name == o$bundle)) {
      fail("Unknown bundle {.val {o$session}/{o$bundle}}.")
    }
    .validate_against_schema(.jsonable_metadata(o$meta), "metadata.schema.json",
                             file_path = file, write = TRUE)
  }
  invisible(TRUE)
}

#' @param reset.before.add Deprecated spelling of `reset`.
#' @noRd
#' @noRd
add_metadata <- function(corpus_obj, metadataList, session = NULL, bundle = NULL,
                        reset.before.add = FALSE) {
  
  if (!is.null(bundle) && is.null(session)) {
    cli::cli_abort("Bundle requires session")
  }

  level <- if (is.null(session)) "database"
           else if (is.null(bundle)) "session"
           else "bundle"

  if (reset.before.add) {
    # a replacement that cannot be written is refused while the old file is there
    if (!is.list(metadataList) ||
        (length(metadataList) > 0 && is.null(names(metadataList)))) {
      cli::cli_abort("Metadata must be a named list")
    }
    replacement <- .merge_metadata(list(), .jsonable_metadata(metadataList))
    .validate_against_schema(replacement, "metadata.schema.json", write = TRUE)
    .metadata_json(replacement)
    clear_metadata(corpus_obj, session, bundle, level)
  }

  # Route through the bracket-assignment dispatcher so there is exactly one
  # write path for metadata. Literal names are anchored as regex so they
  # do not accidentally match other sessions/bundles.
  to_pattern <- function(s) {
    if (is.null(s)) return(NULL)
    paste0("^", gsub("([\\.\\*\\+\\?\\^\\$\\{\\}\\(\\)\\|\\[\\]\\\\])",
                     "\\\\\\1", s, perl = TRUE), "$")
  }

  corpus_assign_metadata(
    corpus_obj,
    session_pattern = to_pattern(session),
    bundle_pattern = to_pattern(bundle),
    metadata_list = metadataList
  )

  # Keep standard-compliant artifacts in sync automatically as the user works
  # (drift-guarded; no-op when suppressed during bulk edits).
  .auto_describe(corpus_obj)

  invisible(corpus_obj)
}

#' Hash of the metadata state that feeds the FAIR artifacts
#'
#' Used by [describe_corpus()]'s drift guard (the only gate: regeneration is
#' skipped when this is unchanged since the last emission). Hashes the stored
#' per-level metadata rows and the bundle list directly, which is far cheaper
#' than pivoting the resolved metadata table.
#' @keywords internal
#' @noRd
.metadata_state_hash <- function(corpus_obj) {
  con <- get_corpus_connection(corpus_obj)
  uuid <- corpus_obj@.uuid
  q <- function(sql) {
    DBI::dbGetQuery(con, sql, params = list(uuid))
  }
  state <- tryCatch(list(
    name = corpus_obj@dbName,
    database = q("SELECT field_name, field_value, field_type FROM metadata_database WHERE db_uuid = ? ORDER BY field_name"),
    session = q("SELECT session, field_name, field_value, field_type FROM metadata_session WHERE db_uuid = ? ORDER BY session, field_name"),
    bundle = q("SELECT session, bundle, field_name, field_value, field_type FROM metadata_bundle WHERE db_uuid = ? ORDER BY session, bundle, field_name"),
    bundles = q("SELECT session, name FROM bundle WHERE db_uuid = ? ORDER BY session, name")),
    error = function(e) list(name = corpus_obj@dbName))
  digest::digest(state)
}

#' Automatically regenerate FAIR artifacts after a metadata change
#'
#' The mechanism that makes standard-compliant corpus metadata "created
#' automatically while the user works". Gated by
#' `getOption("reindeer.auto_cmdi", TRUE)` (default on; opt out with
#' `options(reindeer.auto_cmdi = FALSE)`) and suppressible
#' during bulk edits via `getOption("reindeer._auto_cmdi_suppress", FALSE)`.
#' A failure to emit FAIR artifacts must never break the metadata write, so
#' errors are swallowed. The drift guard in [describe_corpus()] keeps this
#' cheap and idempotent.
#' @keywords internal
#' @noRd
.auto_describe <- function(corpus_obj) {
  if (!isTRUE(getOption("reindeer.auto_cmdi", TRUE))) return(invisible(FALSE))
  if (isTRUE(getOption("reindeer._auto_cmdi_suppress", FALSE))) return(invisible(FALSE))
  tryCatch(describe_corpus(corpus_obj, verbose = FALSE), error = function(e) {
    cli::cli_warn("Auto-CMDI regeneration failed (the metadata write succeeded): {conditionMessage(e)}",
                  class = c("reindeer_cmdi_warning", "reindeer_warning"))
  })
  invisible(TRUE)
}

#' Clear metadata at a specific level
#' @keywords internal
#' @noRd
clear_metadata <- function(corpus_obj, session, bundle, level) {
  basePath <- corpus_obj@basePath

  # Keep the cache in step with the file we are about to delete.
  con <- get_corpus_connection(corpus_obj)
  uuid <- corpus_obj@.uuid
  switch(level,
    database = DBI::dbExecute(con, "DELETE FROM metadata_database WHERE db_uuid = ?",
                              params = list(uuid)),
    session = DBI::dbExecute(con,
      "DELETE FROM metadata_session WHERE db_uuid = ? AND session = ?",
      params = list(uuid, session)),
    bundle = DBI::dbExecute(con,
      "DELETE FROM metadata_bundle WHERE db_uuid = ? AND session = ? AND bundle = ?",
      params = list(uuid, session, bundle)))
  
  dir <- do.call(file.path, as.list(c(
    basePath,
    if (!is.null(session)) paste0(session, "_ses"),
    if (!is.null(bundle)) paste0(bundle, "_bndl"))))
  legacy_name <- if (!is.null(bundle)) bundle
                 else if (!is.null(session)) session
                 else sub("_emuDB$", "", basename(basePath))
  if (file.exists(file.path(dir, paste0(legacy_name, ".meta_json")))) {
    .write_metadata_file(structure(list(), names = character(0)),
                         file.path(dir, metadata.filename))
    return(invisible(NULL))
  }

  if (level == "database") {
    # Delete METADATA.json from database root
    db_name <- basename(basePath)
    db_name <- sub("_emuDB$", "", db_name)
    meta_file <- file.path(basePath, metadata.filename)
    if (file.exists(meta_file)) {
      unlink(meta_file)
    }

  } else if (level == "session") {
    # Delete METADATA.json from session directory
    meta_file <- file.path(basePath, paste0(session, "_ses"), metadata.filename)
    if (file.exists(meta_file)) {
      unlink(meta_file)
    }

  } else if (level == "bundle") {
    # Delete METADATA.json from bundle directory
    meta_file <- file.path(
      basePath,
      paste0(session, "_ses"),
      paste0(bundle, "_bndl"),
      metadata.filename
    )
    if (file.exists(meta_file)) {
      unlink(meta_file)
    }
  }
}

#' Add speaker and recording metadata to segments
#'
#' Looks up the metadata of each segment's bundle (with session and corpus
#' defaults resolved, see [set_metadata()]) and appends it as columns.
#'
#' @param segs_tbl A `segment_list`, `lazy_segment_list` or data frame with
#'   `session` and `bundle` columns. A lazy list stays lazy: the join happens
#'   at [collect()].
#' @param corpus_obj A [corpus()]. Default: the corpus the segments came from.
#' @param compute_digests Also store a checksum of each media file as metadata
#'   (default `FALSE`).
#' @param algorithm Checksum algorithm, e.g. `"sha1"` (default).
#' @return The input with one extra column per metadata field (for example
#'   `Age` and `Gender`), in the same row order. A `segment_list` stays a
#'   `segment_list`; a field already present in the input gets the suffix
#'   `.y` (and the input's own column `.x`).
#' @family metadata
#'
#' @examplesIf requireNamespace("dplyr", quietly = TRUE)
#' segs <- query(demo_corpus(), "Phonetic == t") |> collect()
#' biographize(segs)
#'
#' @export
biographize <- function(segs_tbl, corpus_obj = NULL, compute_digests = FALSE, algorithm = "sha1") {

  # The corpus a segment list came from is recoverable from it.
  if (is.null(corpus_obj)) {
    corpus_obj <- if (S7::S7_inherits(segs_tbl, lazy_segment_list) && !is.null(segs_tbl@corpus)) {
      segs_tbl@corpus
    } else if (S7::S7_inherits(segs_tbl, lazy_segment_list)) {
      get_corpus_cached(segment_list(data.frame(), db_path = dirname(segs_tbl@db_path)))
    } else {
      get_corpus_cached(segs_tbl)
    }
  }

  # Lazy input: defer the metadata join until collect(), keeping the chain
  # lazy (query |> quantify |> biographize |> collect). The collect() loop
  # replays this spec against the materialized segment_list.
  if (S7::S7_inherits(segs_tbl, lazy_segment_list)) {
    spec <- list(type = "biographize", corpus_obj = corpus_obj,
                 args = list(compute_digests = compute_digests, algorithm = algorithm))
    return(invisible(.fork_lazy(segs_tbl, "post", spec)))
  }

  if (!is.data.frame(segs_tbl) || !all(c("session", "bundle") %in% names(segs_tbl))) {
    cli::cli_abort("Input must be a data.frame with 'session' and 'bundle' columns")
  }
  
  if (compute_digests) {
    add_digests(corpus_obj, algorithm = algorithm)
  }
  
  # Get metadata
  metadata <- get_metadata(corpus_obj)
  
  # Left join that keeps the input row order (merge() sorts by the keys).
  idx <- match(paste(segs_tbl$session, segs_tbl$bundle, sep = "\x01"),
               paste(metadata$session, metadata$bundle, sep = "\x01"))
  meta <- as.data.frame(metadata)[idx, setdiff(names(metadata), c("session", "bundle")), drop = FALSE]
  x <- as.data.frame(segs_tbl)
  clash <- intersect(names(x), names(meta))
  names(x)[names(x) %in% clash] <- paste0(names(x)[names(x) %in% clash], ".x")
  names(meta)[names(meta) %in% clash] <- paste0(names(meta)[names(meta) %in% clash], ".y")
  rownames(meta) <- NULL
  result <- cbind(x, meta)

  # Preserve S7 class (and db_uuid/db_path) after join
  if (S7::S7_inherits(segs_tbl, segment_list)) {
    result <- extended_segment_list(
      data = as.data.frame(result),
      db_uuid = segs_tbl@db_uuid,
      db_path = segs_tbl@db_path,
      dsp_function = if (is_extended_segment_list(segs_tbl)) segs_tbl@dsp_function else "",
      dsp_columns = if (is_extended_segment_list(segs_tbl)) segs_tbl@dsp_columns else character(0)
    )
  }

  if (S7::S7_inherits(segs_tbl, segment_list)) {
    result <- .record_step(result, segs_tbl, "biographize", sys.call(-1L))
  }

  result
}

#' Add file digests to metadata
#'
#' Computes checksums for signal files and stores them as metadata.
#'
#' @param corpus_obj A corpus object
#' @param sessionPattern Regex pattern to filter sessions (default: ".*")
#' @param bundlePattern Regex pattern to filter bundles (default: ".*")
#' @param algorithm Hash algorithm (default: "sha1")
#' @return The corpus object, invisibly
#' @keywords internal
#' @noRd
add_digests <- function(corpus_obj, sessionPattern = ".*", bundlePattern = ".*",
                       algorithm = "sha1") {
  
  # This would require emuR functions to list files
  # Simplified version for now
  cli::cli_alert_info("Digest computation requires emuR integration")
  invisible(corpus_obj)
}

# ==============================================================================
# HELPER FUNCTIONS
# ==============================================================================

#' Get database UUID from corpus object
#' @keywords internal
#' @noRd
get_db_uuid <- function(corpus_obj) corpus_obj@.uuid

#' Get connection from corpus object (alias for get_corpus_connection)
#' @keywords internal
#' @noRd
get_connection <- function(corpus_obj) {
  get_corpus_connection(corpus_obj)
}

#' List sessions from cache
#' @keywords internal
#' @noRd
list_sessions_from_cache <- function(con, db_uuid) {
  DBI::dbGetQuery(con,
    "SELECT name FROM session WHERE db_uuid = ?",
    params = list(db_uuid)
  )
}

#' List bundles from cache
#' @keywords internal
#' @noRd
list_bundles_from_cache <- function(con, db_uuid) {
  DBI::dbGetQuery(con,
    "SELECT session, name FROM bundle WHERE db_uuid = ?",
    params = list(db_uuid)
  )
}
