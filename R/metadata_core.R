# ==============================================================================
# OPTIMIZED METADATA MANAGEMENT FOR REINDEER
# ==============================================================================
#
# This module provides efficient metadata management with SQLite caching,
# elegant corpus summaries, and programmatic metadata manipulation.
#

## Constants
# New simplified metadata structure: all levels use METADATA.json
# Placed in: database root, session directory, or bundle directory
metadata.filename <- "METADATA.json"

# ==============================================================================
# SQLITE SCHEMA FOR METADATA CACHING
# ==============================================================================

#' Initialize metadata tables in SQLite cache
#'
#' Adds metadata-specific tables to the cache database
#' @param con SQLite connection
#' @keywords internal
#' @noRd
initialize_metadata_schema <- function(con) {
  
  # metadata_fields table - tracks all known metadata fields and their types
  DBI::dbExecute(con, "
    CREATE TABLE IF NOT EXISTS metadata_fields (
      field_name TEXT PRIMARY KEY,
      field_type TEXT,  -- 'character', 'numeric', 'logical', 'date'
      first_seen TEXT,  -- timestamp
      last_modified TEXT
    )")
  
  # metadata_bundle table - bundle-level metadata
  DBI::dbExecute(con, "
    CREATE TABLE IF NOT EXISTS metadata_bundle (
      db_uuid VARCHAR(36),
      session TEXT,
      bundle TEXT,
      field_name TEXT,
      field_value TEXT,  -- stored as JSON-compatible text
      field_type TEXT,
      PRIMARY KEY (db_uuid, session, bundle, field_name),
      FOREIGN KEY (db_uuid, session, bundle) REFERENCES bundle(db_uuid, session, name) 
        ON DELETE CASCADE ON UPDATE CASCADE
    )")
  
  # metadata_session table - session-level defaults
  DBI::dbExecute(con, "
    CREATE TABLE IF NOT EXISTS metadata_session (
      db_uuid VARCHAR(36),
      session TEXT,
      field_name TEXT,
      field_value TEXT,
      field_type TEXT,
      PRIMARY KEY (db_uuid, session, field_name),
      FOREIGN KEY (db_uuid, session) REFERENCES session(db_uuid, name) 
        ON DELETE CASCADE ON UPDATE CASCADE
    )")
  
  # metadata_database table - database-level defaults
  DBI::dbExecute(con, "
    CREATE TABLE IF NOT EXISTS metadata_database (
      db_uuid VARCHAR(36),
      field_name TEXT,
      field_value TEXT,
      field_type TEXT,
      PRIMARY KEY (db_uuid, field_name),
      FOREIGN KEY (db_uuid) REFERENCES emu_db(uuid) 
        ON DELETE CASCADE ON UPDATE CASCADE
    )")
  
  # metadata_mtime table - tracks last-seen mtime of each METADATA.json
  # file so gather_metadata() can short-circuit when nothing on disk has
  # changed since the last scan. Path is relative to the corpus basePath.
  DBI::dbExecute(con, "
    CREATE TABLE IF NOT EXISTS metadata_mtime (
      db_uuid VARCHAR(36),
      rel_path TEXT,
      mtime REAL,
      PRIMARY KEY (db_uuid, rel_path)
    )")

  # metadata_cache_version table - which version of the cache rules the rows of
  # a database were gathered under (see .metadata_needs_refresh())
  DBI::dbExecute(con, "
    CREATE TABLE IF NOT EXISTS metadata_cache_version (
      db_uuid VARCHAR(36) PRIMARY KEY,
      version INTEGER
    )")

  # Indices for efficient queries
  DBI::dbExecute(con, "
    CREATE INDEX IF NOT EXISTS idx_metadata_bundle_field
    ON metadata_bundle(db_uuid, field_name)")

  DBI::dbExecute(con, "
    CREATE INDEX IF NOT EXISTS idx_metadata_session_field
    ON metadata_session(db_uuid, field_name)")
}

#' Resolve which metadata file to read at one hierarchy level.
#'
#' Prefers the modern `METADATA.json`; falls back to the legacy
#' `<name>.meta_json` only when `METADATA.json` is absent at that level.
#' This enforces the per-level override rule: a `METADATA.json` present at
#' a level shadows any legacy file at the same level. Returns
#' `NA_character_` when neither exists.
#'
#' @noRd
.resolve_metadata_file <- function(dir, legacy_name) {
  modern <- file.path(dir, metadata.filename)
  if (file.exists(modern)) return(modern)
  legacy <- file.path(dir, paste0(legacy_name, ".meta_json"))
  if (file.exists(legacy)) return(legacy)
  NA_character_
}

#' Collect the mtime of every metadata file under a corpus
#'
#' Returns a data.frame with `rel_path` (relative to `basePath`) and the
#' file's current `mtime` as a numeric POSIX seconds value, for every
#' database / session / bundle metadata file that exists on disk - 
#' `METADATA.json` or, where absent at a level, the legacy `.meta_json`.
#'
#' @noRd
.metadata_files_mtime <- function(con, basePath, db_uuid) {
  files <- character(0)

  db_name <- sub("_emuDB$", "", basename(basePath))
  db_meta_file <- .resolve_metadata_file(basePath, db_name)
  if (!is.na(db_meta_file)) files <- c(files, db_meta_file)

  sessions <- list_sessions_from_cache(con, db_uuid)
  if (nrow(sessions) > 0) {
    sess_files <- mapply(.resolve_metadata_file,
                         file.path(basePath, paste0(sessions$name, "_ses")),
                         sessions$name, USE.NAMES = FALSE)
    files <- c(files, sess_files[!is.na(sess_files)])
  }

  bundles <- list_bundles_from_cache(con, db_uuid)
  if (nrow(bundles) > 0) {
    bndl_files <- mapply(.resolve_metadata_file,
                         file.path(basePath, paste0(bundles$session, "_ses"),
                                   paste0(bundles$name, "_bndl")),
                         bundles$name, USE.NAMES = FALSE)
    files <- c(files, bndl_files[!is.na(bndl_files)])
  }

  if (length(files) == 0L) {
    return(data.frame(rel_path = character(), mtime = numeric(),
                      stringsAsFactors = FALSE))
  }

  # Fixed-prefix strip: basePath is not a regex (Windows `\\`, `.`, `+`, `(`).
  base <- normalizePath(basePath, winslash = "/", mustWork = FALSE)
  full <- normalizePath(files, winslash = "/", mustWork = FALSE)
  data.frame(
    rel_path = substring(full, nchar(base) + 2L),
    mtime = as.numeric(file.mtime(files)),
    stringsAsFactors = FALSE
  )
}

# Raise when rows written by an earlier version can no longer be trusted:
# every existing cache then rescans its metadata files once.
.metadata_cache_version <- 2L

#' Has any tracked METADATA.json file changed since the last gather?
#'
#' Compares disk mtimes against the cached values in `metadata_mtime`.
#' Returns `FALSE` only when the set of files AND their mtimes match
#' exactly - any added, removed, or modified file triggers a `TRUE`,
#' i.e. "rebuild needed". So does a cache gathered by an older version.
#'
#' @noRd
.metadata_needs_refresh <- function(con, basePath, db_uuid) {
  mark <- DBI::dbGetQuery(con,
    "SELECT version FROM metadata_cache_version WHERE db_uuid = ?",
    params = list(db_uuid))$version
  if (!isTRUE(mark >= .metadata_cache_version)) return(TRUE)
  disk <- .metadata_files_mtime(con, basePath, db_uuid)
  stored <- tryCatch(
    DBI::dbGetQuery(con,
      "SELECT rel_path, mtime FROM metadata_mtime WHERE db_uuid = ?",
      params = list(db_uuid)),
    error = function(e) data.frame(rel_path = character(), mtime = numeric())
  )
  if (nrow(disk) != nrow(stored)) return(TRUE)
  if (nrow(disk) == 0L) return(FALSE)
  # Compare sorted by path for a stable order
  disk <- disk[order(disk$rel_path), , drop = FALSE]
  stored <- stored[order(stored$rel_path), , drop = FALSE]
  if (!identical(disk$rel_path, stored$rel_path)) return(TRUE)
  # mtime equality within 1ms (file systems vary)
  any(abs(disk$mtime - stored$mtime) > 1e-3)
}

#' Persist the current mtime snapshot and cache version to the cache.
#' @noRd
.metadata_record_mtime <- function(con, basePath, db_uuid) {
  DBI::dbExecute(con,
    "INSERT OR REPLACE INTO metadata_cache_version VALUES (?, ?)",
    params = list(db_uuid, .metadata_cache_version))
  disk <- .metadata_files_mtime(con, basePath, db_uuid)
  DBI::dbExecute(con, "DELETE FROM metadata_mtime WHERE db_uuid = ?",
                 params = list(db_uuid))
  if (nrow(disk) == 0L) return(invisible(NULL))
  payload <- data.frame(
    db_uuid = db_uuid,
    rel_path = disk$rel_path,
    mtime = disk$mtime,
    stringsAsFactors = FALSE
  )
  DBI::dbWriteTable(con, "metadata_mtime", payload,
                    append = TRUE, overwrite = FALSE)
  invisible(NULL)
}

# ==============================================================================
# METADATA GATHERING FROM .meta_json FILES
# ==============================================================================

#' Rescan METADATA.json files into the metadata cache
#'
#' Deprecated alias for `load_metadata(corp, source = "files")`. Use the
#' new entry point in new code - both behave identically. Call this
#' (or `load_metadata()`) whenever you have edited `METADATA.json`
#' files outside of R and want the corpus to pick the changes up.
#'
#' @param corpus_obj A `corpus`.
#' @param verbose Print progress. Default `TRUE`.
#' @param parallel Deprecated and ignored; parallelism follows [future::plan()].
#' @return The corpus, invisibly.
#' @examplesIf interactive()
#' corp <- corpus("path/to/ae_emuDB")
#' load_metadata(corp)              # preferred
#' gather_metadata(corp)            # equivalent
#' @seealso [set_metadata()], [get_metadata()]
#' @noRd
gather_metadata <- function(corpus_obj, verbose = TRUE, parallel = TRUE) {
  
  if (!S7::S7_inherits(corpus_obj, corpus)) {
    cli::cli_abort("Input must be a corpus object")
  }
  
  if (verbose) {
    cli::cli_h2("Gathering metadata from METADATA.json (legacy .meta_json where absent)")
  }
  
  basePath <- corpus_obj@basePath
  db_uuid <- get_db_uuid(corpus_obj)
  con <- get_connection(corpus_obj)

  # Initialize schema if needed
  initialize_metadata_schema(con)

  # Fast-path: if every tracked METADATA.json has an unchanged mtime since
  # the last successful gather, the cache is already current - skip the
  # full rescan. Repeated gather_metadata() calls in the same session
  # (and across sessions when files haven't moved) become near-free.
  if (!.metadata_needs_refresh(con, basePath, db_uuid)) {
    if (verbose) {
      cli::cli_alert_success("Metadata cache up-to-date (no metadata file changes detected)")
    }
    return(invisible(corpus_obj))
  }

  # Phase 1: read every file BEFORE touching the cache. A malformed file must
  # abort with the file named and leave the previous cache intact; it is never
  # read as "empty".
  db_name <- sub("_emuDB$", "", basename(basePath))
  db_meta_file <- .resolve_metadata_file(basePath, db_name)
  malformed <- character()
  read_or_flag <- function(f) {
    tryCatch(read_json_fast(f, simplifyVector = TRUE),
             error = function(e) { structure(list(), reindeer_bad = f) })
  }

  if (verbose) cli::cli_alert_info("Reading metadata files")
  db_meta <- list()
  if (!is.na(db_meta_file)) db_meta <- read_or_flag(db_meta_file)

  sessions <- list_sessions_from_cache(con, db_uuid)
  session_meta <- lapply(seq_len(nrow(sessions)), function(i) {
    f <- .resolve_metadata_file(
      file.path(basePath, paste0(sessions$name[i], "_ses")), sessions$name[i])
    if (is.na(f)) list() else read_or_flag(f)
  })

  bundles <- list_bundles_from_cache(con, db_uuid)
  bundle_files <- if (nrow(bundles) == 0) character() else mapply(
    .resolve_metadata_file,
    file.path(basePath, paste0(bundles$session, "_ses"),
              paste0(bundles$name, "_bndl")),
    bundles$name, USE.NAMES = FALSE
  )
  exists_idx <- !is.na(bundle_files)
  existing_files <- bundle_files[exists_idx]
  existing_bundles <- bundles[exists_idx, ]

  # The caller's future::plan() decides whether this runs in parallel.
  all_metadata <- future.apply::future_lapply(existing_files, function(f) {
    tryCatch(read_json_fast(f, simplifyVector = TRUE),
             error = function(e) structure(list(), reindeer_bad = f))
  }, future.seed = TRUE)

  bad <- c(attr(db_meta, "reindeer_bad"),
           unlist(lapply(session_meta, attr, "reindeer_bad")),
           unlist(lapply(all_metadata, attr, "reindeer_bad")))
  if (length(bad) > 0) {
    cli::cli_abort(
      c("Cannot parse {length(bad)} metadata file{?s}; the metadata cache was left unchanged.",
        stats::setNames(bad, rep("x", length(bad)))),
      class = c("reindeer_metadata_error", "reindeer_error"))
  }

  if (verbose && nrow(existing_bundles) > 0) {
    cli::cli_progress_bar("Processing bundle metadata", total = nrow(existing_bundles))
  }

  # Phase 2: replace the cache contents in ONE transaction.
  # Field registration is deduped (once per distinct field name).
  DBI::dbWithTransaction(con, {
    DBI::dbExecute(con, "DELETE FROM metadata_bundle WHERE db_uuid = ?", params = list(db_uuid))
    DBI::dbExecute(con, "DELETE FROM metadata_session WHERE db_uuid = ?", params = list(db_uuid))
    DBI::dbExecute(con, "DELETE FROM metadata_database WHERE db_uuid = ?", params = list(db_uuid))

    if (length(db_meta) > 0) {
      process_metadata_list(con, db_uuid, NULL, NULL, db_meta, "database", transaction = FALSE)
    }
    for (i in seq_len(nrow(sessions))) {
      if (length(session_meta[[i]]) > 0) {
        process_metadata_list(con, db_uuid, sessions$name[i], NULL, session_meta[[i]], "session",
                              transaction = FALSE)
      }
    }

    all_records <- list()
    fields_seen <- list()  # field_name -> field_type (first wins)

    for (i in seq_along(all_metadata)) {
      meta_data <- all_metadata[[i]]

      if (length(meta_data) > 0) {
        session_name <- existing_bundles$session[i]
        bundle_name <- existing_bundles$name[i]

        for (field_name in names(meta_data)) {
          if (is.null(meta_data[[field_name]])) next
          field_info <- serialize_metadata_value(meta_data[[field_name]])

          all_records[[length(all_records) + 1]] <- data.frame(
            db_uuid = db_uuid,
            session = session_name,
            bundle = bundle_name,
            field_name = field_name,
            field_value = field_info$value,
            field_type = field_info$type,
            stringsAsFactors = FALSE
          )

          if (is.null(fields_seen[[field_name]])) {
            fields_seen[[field_name]] <- field_info$type
          }
        }
      }

      if (verbose && i %% 10 == 0) {
        cli::cli_progress_update(set = i)
      }
    }

    for (fname in names(fields_seen)) {
      register_metadata_field(con, fname, fields_seen[[fname]])
    }

    if (length(all_records) > 0) {
      combined_records <- data.table::rbindlist(all_records, use.names = TRUE, fill = TRUE)
      DBI::dbWriteTable(con, "metadata_bundle",
                        as.data.frame(combined_records),
                        append = TRUE, overwrite = FALSE)
    }
  })

  # Snapshot current mtimes so the next gather can short-circuit if
  # nothing changed.
  .metadata_record_mtime(con, basePath, db_uuid)
  
  if (verbose) {
    cli::cli_progress_done()
    cli::cli_alert_success("Metadata gathering complete")
  }
  
  invisible(corpus_obj)
}

#' Process and insert metadata list into appropriate table - OPTIMIZED BULK INSERT
#' @keywords internal
#' @noRd
process_metadata_list <- function(con, db_uuid, session, bundle, meta_list, level,
                                  transaction = TRUE) {
  
  meta_list <- meta_list[!vapply(meta_list, is.null, logical(1))]
  if (length(meta_list) == 0) return(invisible(NULL))
  
  # Prepare all data first, then do bulk insert
  field_names <- names(meta_list)
  n_fields <- length(field_names)
  
  # Pre-allocate vectors for bulk operations
  field_values <- character(n_fields)
  field_types <- character(n_fields)
  
  # Serialize all values at once
  for (i in seq_along(field_names)) {
    field_info <- serialize_metadata_value(meta_list[[field_names[i]]])
    # One field, one value: a longer vector here means the serializer failed to
    # preserve structure, and recycling would silently keep only the first
    # element (see serialize_metadata_value()).
    if (length(field_info$value) != 1L || length(field_info$type) != 1L) {
      cli::cli_abort(c(
        "Metadata field {.field {field_names[i]}} serialized to length {length(field_info$value)}.",
        "i" = "This is a bug in {.fn serialize_metadata_value}; please report it."
      ))
    }
    field_values[i] <- field_info$value
    field_types[i] <- field_info$type
  }
  
  .maybe_tx(con, transaction, {
    # Register all fields at once
    for (i in seq_along(field_names)) {
      register_metadata_field(con, field_names[i], field_types[i])
    }
    
    # INSERT OR REPLACE so re-applying the same field at the same level
    # is idempotent (matches the user-facing semantics of add_metadata).
    if (level == "database") {
      sql <- "INSERT OR REPLACE INTO metadata_database
              (db_uuid, field_name, field_value, field_type)
              VALUES (?, ?, ?, ?)"
      params <- list(
        rep(db_uuid, n_fields), field_names, field_values, field_types
      )
    } else if (level == "session") {
      sql <- "INSERT OR REPLACE INTO metadata_session
              (db_uuid, session, field_name, field_value, field_type)
              VALUES (?, ?, ?, ?, ?)"
      params <- list(
        rep(db_uuid, n_fields), rep(session, n_fields),
        field_names, field_values, field_types
      )
    } else if (level == "bundle") {
      sql <- "INSERT OR REPLACE INTO metadata_bundle
              (db_uuid, session, bundle, field_name, field_value, field_type)
              VALUES (?, ?, ?, ?, ?, ?)"
      params <- list(
        rep(db_uuid, n_fields), rep(session, n_fields),
        rep(bundle, n_fields),
        field_names, field_values, field_types
      )
    } else {
      cli::cli_abort("Unknown metadata level: {.val {level}}")
    }
    DBI::dbExecute(con, sql, params = params)
  })
}

#' Replace one scope's cache rows with the whole content of its metadata file
#'
#' The scope is the database, or `session`, or `bundle` in `session`. `data` is
#' what the file holds now; its `null` fields get no row.
#' @noRd
.cache_scope <- function(con, db_uuid, session = NULL, bundle = NULL, data) {
  level <- if (is.null(session)) "database"
           else if (is.null(bundle)) "session"
           else "bundle"
  where <- c("db_uuid = ?", if (!is.null(session)) "session = ?",
             if (!is.null(bundle)) "bundle = ?")
  DBI::dbWithTransaction(con, {
    DBI::dbExecute(con,
      sprintf("DELETE FROM metadata_%s WHERE %s", level,
              paste(where, collapse = " AND ")),
      params = c(list(db_uuid), session, bundle))
    process_metadata_list(con, db_uuid, session, bundle, as.list(data), level,
                          transaction = FALSE)
  })
}

#' Evaluate `code` in a transaction unless the caller already holds one
#' @noRd
.maybe_tx <- function(con, transaction, code) {
  if (transaction) DBI::dbWithTransaction(con, code) else code
}

#' Resolve one field's storage types across all bundles to a single type
#' @noRd
.resolve_field_type <- function(types) {
  u <- unique(types)
  if (length(u) == 1L) return(u)
  if (all(u %in% c("integer", "numeric"))) return("numeric")
  "character"
}

#' Make metadata values JSON-safe: Date/POSIXct become ISO-8601 strings
#' @noRd
.jsonable_metadata <- function(x) {
  lapply(x, function(v) {
    if (inherits(v, "Date")) format(v, "%Y-%m-%d")
    else if (inherits(v, "POSIXt")) format(v, "%Y-%m-%dT%H:%M:%S")
    else v
  })
}

#' Is `x` a whole number that jsonlite's 15 significant digits would round?
#' @noRd
.is_large_whole <- function(x) {
  is.finite(x) & abs(x) >= 1e15 & abs(x) <= 2^53 & x == trunc(x)
}

#' Does `x` need .verbatim_whole() to change anything?
#' @noRd
.needs_verbatim <- function(x) {
  if (inherits(x, "json") || is.data.frame(x)) return(TRUE)
  if (is.list(x)) return(any(vapply(x, .needs_verbatim, logical(1))))
  is.numeric(x) && !is.object(x) && any(!is.finite(x) | .is_large_whole(x))
}

#' Prepare one data frame column
#'
#' jsonlite writes the data frame itself, so that row names and matrix columns
#' stay as they are and a missing cell adds no key. Arrays of objects are read
#' as data frames: an object a row did not have is an empty row of a data frame
#' column or a `NULL` cell of a list column, which jsonlite would write as `{}`
#' or `null`. Such a column becomes verbatim JSON with `NA` there.
#' @noRd
.verbatim_column <- function(x) {
  if (inherits(x, "json")) x <- unclass(x)
  cell <- function(v) .metadata_json(v)
  if (is.data.frame(x)) {
    text <- vapply(seq_len(nrow(x)), function(i) {
      sub("^\\[(.*)\\]$", "\\1", cell(x[i, , drop = FALSE]))
    }, character(1))
    if (length(x) == 0L || !any(text == "{}")) return(.verbatim_whole(x))
    text[text == "{}"] <- NA
  } else if (is.list(x)) {
    absent <- vapply(x, is.null, logical(1))
    if (!any(absent)) return(.verbatim_whole(x))
    text <- rep(NA_character_, length(x))
    text[!absent] <- vapply(x[!absent], cell, character(1))
  } else if (!is.numeric(x) || is.object(x)) {
    return(x)
  } else if (length(dim(x)) == 2L) {
    if (!.needs_verbatim(x)) return(x)
    return(lapply(seq_len(nrow(x)), function(i) .verbatim_whole(as.list(x[i, ]))))
  } else {
    if (!any(.is_large_whole(x), na.rm = TRUE)) return(x)
    text <- rep(NA_character_, length(x))
    text[!is.na(x)] <- vapply(x[!is.na(x)], cell, character(1))
  }
  structure(text, class = "json")
}

#' Prepare a value for `toJSON(digits = NA, json_verbatim = TRUE)`
#'
#' Large whole numbers become verbatim JSON holding all their digits, and a
#' missing number outside a data frame becomes `null` (jsonlite would write
#' `"NA"`); every other number is left to jsonlite. A `"json"` class that came in with the
#' value is removed, so that only JSON made here is ever written verbatim.
#' @noRd
.verbatim_whole <- function(x) {
  if (!.needs_verbatim(x)) return(x)
  if (inherits(x, "json")) x <- unclass(x)
  if (is.data.frame(x)) {
    for (k in seq_along(x)) x[[k]] <- .verbatim_column(x[[k]])
    return(x)
  }
  if (is.list(x)) {
    x[] <- lapply(x, .verbatim_whole)
    return(x)
  }
  if (!is.numeric(x)) return(x)
  if (length(dim(x)) > 1L) {
    return(lapply(unname(asplit(x, 1L)), function(row) {
      .verbatim_whole(if (length(dim(row)) > 1L) row else as.list(row))
    }))
  }
  if (length(x) != 1L) return(lapply(as.vector(x), .verbatim_whole))
  if (!is.finite(x)) return(NA)
  if (!.is_large_whole(x)) return(unname(x))
  structure(sprintf("%.0f", x), class = "json")
}

#' `jsonlite::toJSON()` for metadata
#' @noRd
.metadata_json <- function(x, ...) {
  as.character(jsonlite::toJSON(.verbatim_whole(x), auto_unbox = TRUE,
                                digits = NA, json_verbatim = TRUE,
                                null = "null", ...))
}

#' Serialize a metadata value for storage
#' @keywords internal
#' @noRd
serialize_metadata_value <- function(value) {
  if (is.null(value)) {
    return(list(value = "NULL", type = "NULL"))
  }
  # Structured values (nested lists, or any vector longer than one) are stored
  # as JSON. Flattening them with as.character() produced a vector, the caller
  # recycled it into a single slot, and everything but the first element was
  # silently dropped: project = list(name = , description = ) kept only the name.
  if (is.list(value) || length(value) > 1L) {
    return(list(
      value = .metadata_json(value),
      type = "json"
    ))
  }
  if (is.logical(value)) {
    return(list(value = as.character(value), type = "logical"))
  } else if (is.integer(value)) {
    return(list(value = as.character(value), type = "integer"))
  } else if (is.numeric(value)) {
    text <- if (.is_large_whole(value)) sprintf("%.0f", value)
            else as.character(value)
    return(list(value = text, type = "numeric"))
  } else if (inherits(value, "Date")) {
    return(list(value = as.character(value), type = "date"))
  } else if (inherits(value, "POSIXt")) {
    return(list(value = format(value, "%Y-%m-%dT%H:%M:%S"), type = "datetime"))
  } else {
    return(list(value = as.character(value), type = "character"))
  }
}

#' Deserialize a metadata value from storage
#' @keywords internal
#' @noRd
deserialize_metadata_value <- function(value_str, type_str) {
  if (is.na(value_str) || value_str == "NULL" || value_str == "NA") {
    return(NA)
  }

  tryCatch(
    switch(type_str,
      "logical" = as.logical(value_str),
      "numeric" = as.numeric(value_str),
      "integer" = as.integer(value_str),
      "date" = as.Date(value_str),
      "datetime" = as.POSIXct(value_str),
      "character" = value_str,
      "json" = jsonlite::fromJSON(value_str, simplifyVector = TRUE),
      value_str  # default
    ),
    error = function(e) value_str
  )
}

#' Register a metadata field in the fields tracking table
#' @keywords internal
#' @noRd
register_metadata_field <- function(con, field_name, field_type) {
  now <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")

  # Check if exists
  existing <- DBI::dbGetQuery(
    con,
    "SELECT field_name FROM metadata_fields WHERE field_name = ?",
    params = list(field_name)
  )

  if (nrow(existing) == 0) {
    DBI::dbExecute(
      con,
      "INSERT INTO metadata_fields (field_name, field_type, first_seen, last_modified)
       VALUES (?, ?, ?, ?)",
      params = list(field_name, field_type, now, now)
    )
  } else {
    DBI::dbExecute(
      con,
      "UPDATE metadata_fields SET last_modified = ? WHERE field_name = ?",
      params = list(now, field_name)
    )
  }
}

# ==============================================================================
# EFFICIENT METADATA RETRIEVAL
# ==============================================================================

#' Read metadata with inheritance resolved
#'
#' Returns a tidy one-row-per-bundle tibble with the effective metadata
#' value for every bundle, with inheritance applied in
#' **bundle > session > database** precedence - a value set at a more
#' specific scope wins over a less specific one. This is what most
#' analyses want - feed it to [`dplyr::left_join`] against a
#' `segment_list`, or use [biographize(segs, corp)][biographize()] to do the join
#' for you.
#'
#' @param corpus_obj A `corpus`.
#' @param session_pattern,bundle_pattern Optional regex filters.
#' @return A tibble with one row per bundle. Always contains
#'   `session` and `bundle` columns; one additional column per metadata
#'   field that exists anywhere in the corpus, named after the field.
#'   Field columns carry the original R type (numeric, integer, logical,
#'   or character) as recorded when the metadata was written.
#' @family metadata
#' @seealso [set_metadata()], [biographize()]
#' @examplesIf interactive()
#' corp <- demo_corpus()
#' get_metadata(corp)
#' get_metadata(corp, session_pattern = "0000")
#' @export
get_metadata <- function(corpus_obj, session_pattern = ".*", bundle_pattern = ".*") {
  
  con <- get_connection(corpus_obj)
  db_uuid <- get_db_uuid(corpus_obj)
  
  # Get all bundles
  bundles_dt <- data.table::setDT(list_bundles_from_cache(con, db_uuid))
  data.table::setnames(bundles_dt, "name", "bundle")
  
  # Filter by patterns
  if (session_pattern != ".*") {
    bundles_dt <- bundles_dt[grepl(session_pattern, session)]
  }
  if (bundle_pattern != ".*") {
    bundles_dt <- bundles_dt[grepl(bundle_pattern, bundle)]
  }
  
  if (nrow(bundles_dt) == 0) {
    return(tibble::tibble(session = character(), bundle = character()))
  }
  
  # Inheritance resolved via LEFT JOIN + COALESCE (bundle > session > database).
  # Replaces an earlier UNION-of-CROSS-JOINs that produced
  # O(sessions x bundles x fields) intermediate rows before window dedup.
  #
  # Strategy: enumerate every (bundle, field_name) we *could* have a value for
  # by UNIONing the field-name dimension across the three metadata tables,
  # then left-join each level and COALESCE in precedence order.
  query <- "
    WITH field_universe AS (
      SELECT DISTINCT field_name FROM metadata_bundle   WHERE db_uuid = ? AND field_type <> 'NULL'
      UNION
      SELECT DISTINCT field_name FROM metadata_session  WHERE db_uuid = ? AND field_type <> 'NULL'
      UNION
      SELECT DISTINCT field_name FROM metadata_database WHERE db_uuid = ? AND field_type <> 'NULL'
    ),
    cells AS (
      SELECT b.session, b.name AS bundle, f.field_name
      FROM bundle b
      CROSS JOIN field_universe f
      WHERE b.db_uuid = ?
    )
    SELECT
      c.session,
      c.bundle,
      c.field_name,
      COALESCE(mb.field_value, ms.field_value, md.field_value) AS field_value,
      COALESCE(mb.field_type,  ms.field_type,  md.field_type)  AS field_type
    FROM cells c
    LEFT JOIN metadata_bundle mb
      ON mb.db_uuid = ? AND mb.session = c.session
     AND mb.bundle  = c.bundle AND mb.field_name = c.field_name AND mb.field_type <> 'NULL'
    LEFT JOIN metadata_session ms
      ON ms.db_uuid = ? AND ms.session = c.session
     AND ms.field_name = c.field_name AND ms.field_type <> 'NULL'
    LEFT JOIN metadata_database md
      ON md.db_uuid = ? AND md.field_name = c.field_name AND md.field_type <> 'NULL'
    WHERE COALESCE(mb.field_value, ms.field_value, md.field_value) IS NOT NULL
  "

  metadata_long <- data.table::setDT(DBI::dbGetQuery(
    con, query,
    params = list(db_uuid, db_uuid, db_uuid, db_uuid, db_uuid, db_uuid, db_uuid)
  ))
  
  if (nrow(metadata_long) == 0) {
    # No metadata at all
    return(tibble::as_tibble(bundles_dt[, .(session, bundle)]))
  }
  
  # Per-field type over ALL rows, not the first one seen: integer + double ->
  # double; any other mix -> character (so nothing is truncated or turned NA).
  type_lookup <- metadata_long[
    !is.na(field_type) & field_type != "" & field_type != "NULL",
    .(field_type = .resolve_field_type(field_type)),
    by = field_name
  ]

  # Convert from long to wide format using data.table's dcast (very fast)
  metadata_wide <- data.table::dcast(
    metadata_long,
    session + bundle ~ field_name,
    value.var = "field_value",
    fun.aggregate = function(x) x[1]  # Take first value if duplicates
  )
  
  # Apply type deserialization to restore proper R types
  for (i in seq_len(nrow(type_lookup))) {
    fname <- type_lookup$field_name[i]
    ftype <- type_lookup$field_type[i]
    if (!fname %in% names(metadata_wide) || is.null(ftype) ||
        ftype %in% c("character", "")) {
      next
    }

    if (identical(ftype, "json")) {
      # Structured values (nested lists, multi-element vectors) deserialize to
      # lists, so the column has to be a list-column rather than an atomic one.
      metadata_wide[[fname]] <- lapply(metadata_wide[[fname]], function(v) {
        if (length(v) == 0 || is.na(v)) return(NULL)
        deserialize_metadata_value(v, ftype)
      })
      next
    }

    metadata_wide[[fname]] <- vapply(
      metadata_wide[[fname]],
      function(v) {
        if (is.na(v)) return(switch(ftype,
          "numeric" = NA_real_,
          "integer" = NA_integer_,
          "logical" = NA,
          NA_real_))
        deserialize_metadata_value(v, ftype)
      },
      switch(ftype,
        "numeric" = numeric(1),
        "integer" = integer(1),
        "logical" = logical(1),
        character(1))
    )
  }
  
  # Join with bundles to ensure all bundles are present (even those without metadata)
  result <- metadata_wide[bundles_dt[, .(session, bundle)], on = .(session, bundle)]
  
  # Reorder columns: session, bundle, then alphabetically
  meta_cols <- setdiff(names(result), c("session", "bundle"))
  data.table::setcolorder(result, c("session", "bundle", sort(meta_cols)))

  tibble::as_tibble(result)
}


# ==============================================================================
# PROGRAMMATIC METADATA MANIPULATION
# ==============================================================================


# write_metadata_to_json was removed in v0.5.2 - add_metadata now routes
# through corpus_assign_metadata -> set_metadata_database/session/bundle,
# giving exactly one canonical write path for metadata.

# ==============================================================================
# EXCEL IMPORT/EXPORT
# ==============================================================================
# Implementation is in metadata_import_export.R
