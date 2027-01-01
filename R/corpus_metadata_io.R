#' Write an empty METADATA.json skeleton at session or bundle level
#'
#' Creates an empty `{}` JSON file at the given path so downstream metadata
#' gathering does not silently skip the bundle/session. Never overwrites
#' existing files.
#'
#' @param meta_path Absolute path where `METADATA.json` should be written
#' @param level One of "session" or "bundle" (currently informational only)
#' @return TRUE if a file was written, FALSE if a file already existed
#' @keywords internal
#' @noRd
.write_metadata_skeleton <- function(meta_path, level = c("session", "bundle")) {
  level <- match.arg(level)
  if (file.exists(meta_path)) {
    return(invisible(FALSE))
  }
  parent_dir <- dirname(meta_path)
  if (!dir.exists(parent_dir)) {
    dir.create(parent_dir, recursive = TRUE)
  }
  jsonlite::write_json(
    structure(list(), names = character(0)),
    meta_path,
    auto_unbox = TRUE,
    pretty = TRUE
  )
  invisible(TRUE)
}

#' Read a metadata file, aborting with a classed error naming it if malformed
#' @noRd
.read_metadata_file <- function(path, simplifyVector = TRUE) {
  tryCatch(
    read_json_fast(path, simplifyVector = simplifyVector),
    error = function(e) {
      cli::cli_abort(
        c("Cannot parse metadata file {.path {path}}.", "x" = conditionMessage(e)),
        class = c("reindeer_metadata_error", "reindeer_error"))
    })
}

#' Existing metadata at one level: METADATA.json, else the legacy file, else empty
#' @noRd
.read_level_metadata <- function(dir, legacy_name) {
  f <- .resolve_metadata_file(dir, legacy_name)
  if (is.na(f)) list() else as.list(.read_metadata_file(f))
}

corpus_assign_metadata <- function(corpus_obj, session_pattern, bundle_pattern, metadata_list) {
  if (!is.list(metadata_list) || (length(metadata_list) > 0 && is.null(names(metadata_list)))) {
    cli::cli_abort("Metadata must be a named list")
  }
  
  # Determine level based on patterns
  is_session_all <- is.null(session_pattern) || session_pattern == ".*"
  is_bundle_all <- is.null(bundle_pattern) || bundle_pattern == ".*"
  
  # Validate names if they're literal (not wildcards)
  if (!is_session_all) {
    validate_name(session_pattern, "Session name", allow_regex = TRUE)
  }
  if (!is_bundle_all && !is_session_all) {
    validate_name(bundle_pattern, "Bundle name", allow_regex = TRUE)
  }
  
  .with_metadata_gate(corpus_obj, {
    if (is_session_all && is_bundle_all) {
      # Database level
      set_metadata_database(corpus_obj, metadata_list)
    } else if (!is_session_all && is_bundle_all) {
      # Session level
      set_metadata_session(corpus_obj, session_pattern, metadata_list)
    } else if (!is_session_all && !is_bundle_all) {
      # Bundle level
      set_metadata_bundle(corpus_obj, session_pattern, bundle_pattern, metadata_list)
    } else {
      cli::cli_abort("Invalid pattern combination: bundle requires session")
    }
  })
}

#' Run a metadata write and record its own file mtimes
#'
#' If the cache matched the files before the write, the post-write snapshot is
#' recorded so our own edit does not look like an external one. If it was
#' already stale (someone edited a file behind our back) the snapshot is left
#' alone, so the next gather still rescans and sees that edit.
#' @noRd
.with_metadata_gate <- function(corpus_obj, expr) {
  con <- get_corpus_connection(corpus_obj)
  fresh <- !.metadata_needs_refresh(con, corpus_obj@basePath, corpus_obj@.uuid)
  force(expr)
  if (fresh) .metadata_record_mtime(con, corpus_obj@basePath, corpus_obj@.uuid)
  invisible(NULL)
}

#' Merge new metadata into stored metadata: named objects merge key by key,
#' everything else (scalars, arrays such as `team`) is replaced. `NULL`
#' removes a field. (`modifyList()` ignores unnamed lists, so an array could
#' never be updated.)
#' @noRd
.merge_metadata <- function(old, new) {
  for (k in names(new)) {
    v <- new[[k]]
    if (is.null(v)) old[[k]] <- NULL
    else if (is.list(v) && !is.null(names(v)) && is.list(old[[k]]) && !is.null(names(old[[k]]))) old[[k]] <- .merge_metadata(old[[k]], v)
    else old[[k]] <- v
  }
  if (length(old) == 0L) names(old) <- character(0)  # `{}`, not `[]`
  old
}

#' Write one level's METADATA.json, keeping every digit of its numbers
#' @noRd
.write_metadata_file <- function(x, path) {
  writeLines(.metadata_json(x, pretty = TRUE), path, useBytes = TRUE)
}

#' Set database-level metadata
#' @keywords internal
#' @noRd
set_metadata_database <- function(corpus_obj, metadata_list) {
  # Write to METADATA.json in database root
  db_meta_file <- file.path(corpus_obj@basePath,
                            metadata.filename)
  
  # Read existing (METADATA.json, or the legacy <name>.meta_json it will shadow)
  existing <- .read_level_metadata(
    corpus_obj@basePath, sub("_emuDB$", "", basename(corpus_obj@basePath)))
  
  # Merge
  updated <- .merge_metadata(existing, .jsonable_metadata(metadata_list))

  # Validate before writing
  .validate_against_schema(updated, "metadata.schema.json",
                           file_path = db_meta_file, write = TRUE)

  # Write
  .write_metadata_file(updated, db_meta_file)

  # Update cache
  con <- get_corpus_connection(corpus_obj)

  .cache_scope(con, corpus_obj@.uuid, data = .read_metadata_file(db_meta_file))

  cli::cli_alert_success("Database metadata updated")
}

#' Set session-level metadata
#' @keywords internal
#' @noRd
set_metadata_session <- function(corpus_obj, session_pattern, metadata_list) {
  con <- get_corpus_connection(corpus_obj)
  
  # Find matching sessions
  sessions <- list_sessions_from_cache(con, corpus_obj@.uuid)
  matches <- grepl(session_pattern, sessions$name)
  matching_sessions <- sessions$name[matches]
  
  if (length(matching_sessions) == 0) {
    cli::cli_abort("No sessions match pattern {.val {session_pattern}}")
  }
  
  if (length(matching_sessions) > 1 && !grepl("[.*+?^${}()|\\[\\]]", session_pattern)) {
    # Looks like literal match but got multiple - warn user
    cli::cli_alert_warning("Pattern {.val {session_pattern}} matches {length(matching_sessions)} sessions")
  }
  
  # Update each matching session
  for (session_name in matching_sessions) {
    session_meta_file <- file.path(
      corpus_obj@basePath,
      paste0(session_name, "_ses"),
      metadata.filename
    )
    
    # Read existing (METADATA.json, or the legacy file it will shadow)
    existing <- .read_level_metadata(dirname(session_meta_file), session_name)
    
    # Merge
    updated <- .merge_metadata(existing, .jsonable_metadata(metadata_list))

    # Ensure directory exists
    session_dir <- dirname(session_meta_file)
    if (!dir.exists(session_dir)) {
      dir.create(session_dir, recursive = TRUE)
    }

    # Validate before writing
    .validate_against_schema(updated, "metadata.schema.json",
                             file_path = session_meta_file, write = TRUE)

    # Write
    .write_metadata_file(updated, session_meta_file)

    # Update cache
    .cache_scope(con, corpus_obj@.uuid, session_name,
                 data = .read_metadata_file(session_meta_file))
  }

  cli::cli_alert_success("Metadata updated for {length(matching_sessions)} session{?s}")
}

#' Set bundle-level metadata
#' @keywords internal
#' @noRd
set_metadata_bundle <- function(corpus_obj, session_pattern, bundle_pattern, metadata_list) {
  con <- get_corpus_connection(corpus_obj)
  
  # Find matching bundles
  bundles <- list_bundles_from_cache(con, corpus_obj@.uuid)
  session_matches <- grepl(session_pattern, bundles$session)
  bundle_matches <- grepl(bundle_pattern, bundles$name)
  
  matching_bundles <- bundles[session_matches & bundle_matches, ]
  
  if (nrow(matching_bundles) == 0) {
    cli::cli_abort("No bundles match session={.val {session_pattern}}, bundle={.val {bundle_pattern}}")
  }
  
  # Update each matching bundle
  for (i in seq_len(nrow(matching_bundles))) {
    session_name <- matching_bundles$session[i]
    bundle_name <- matching_bundles$name[i]
    
    bundle_meta_file <- file.path(
      corpus_obj@basePath,
      paste0(session_name, "_ses"),
      paste0(bundle_name, "_bndl"),
      metadata.filename
    )
    
    # Read existing (METADATA.json, or the legacy file it will shadow)
    existing <- .read_level_metadata(dirname(bundle_meta_file), bundle_name)
    
    # Merge
    updated <- .merge_metadata(existing, .jsonable_metadata(metadata_list))

    # Ensure directory exists
    bundle_dir <- dirname(bundle_meta_file)
    if (!dir.exists(bundle_dir)) {
      dir.create(bundle_dir, recursive = TRUE)
    }

    # Validate before writing
    .validate_against_schema(updated, "metadata.schema.json",
                             file_path = bundle_meta_file, write = TRUE)

    # Write
    .write_metadata_file(updated, bundle_meta_file)

    # Update cache
    .cache_scope(con, corpus_obj@.uuid, session_name, bundle_name,
                 data = .read_metadata_file(bundle_meta_file))
  }

  cli::cli_alert_success("Metadata updated for {nrow(matching_bundles)} bundle{?s}")
}

#' Import media files to corpus bundles
#' @keywords internal
#' @noRd
corpus_import_media <- function(corpus_obj, session_pattern, bundle_pattern, media_spec) {
  # media_spec can be:
  # - Single file path: imports to mediafileExtension
  # - Vector with channel assignments: c("egg", "path.mp3", NULL, "flow")
  # - Vector with file first: c("path.mp3", "egg", NULL, "flow")
  
  # Validate that these are literal names, not patterns
  validate_name(session_pattern, "Session name", allow_regex = FALSE)
  validate_name(bundle_pattern, "Bundle name", allow_regex = FALSE)
  
  # Find the unique bundle
  con <- get_corpus_connection(corpus_obj)
  
  bundles <- list_bundles_from_cache(con, corpus_obj@.uuid)
  session_matches <- bundles$session == session_pattern
  bundle_matches <- bundles$name == bundle_pattern
  
  matching_bundles <- bundles[session_matches & bundle_matches, ]
  
  # If bundle doesn't exist, create it
  if (nrow(matching_bundles) == 0) {
    cli::cli_alert_info("Creating new session/bundle: {.field {session_pattern}}/{.field {bundle_pattern}}")
    create_session_and_bundle(corpus_obj, session_pattern, bundle_pattern, verbose = TRUE)

    # Re-fetch connection and verify
    con <- get_corpus_connection(corpus_obj)
    bundles <- list_bundles_from_cache(con, corpus_obj@.uuid)
    matching_bundles <- bundles[bundles$session == session_pattern & bundles$name == bundle_pattern, ]
  }
  
  if (nrow(matching_bundles) > 1) {
    cli::cli_abort("Multiple bundles found. Be more specific.")
  }
  
  # Parse media specification
  file_path <- NULL
  channel_map <- list()
  
  if (length(media_spec) == 1) {
    # Simple case: just a file path
    file_path <- media_spec
    channel_map[[corpus_obj@config$mediafileExtension %or_empty% "wav"]] <- 1
  } else {
    # Complex case: channel mappings
    # Find the file path (should be the only element that exists as a file)
    for (elem in media_spec) {
      if (!is.null(elem) && file.exists(elem)) {
        file_path <- elem
        break
      }
    }
    
    if (is.null(file_path)) {
      cli::cli_abort("No valid file path found in media specification")
    }
    
    # Build channel map
    channel_num <- 1
    for (elem in media_spec) {
      if (!is.null(elem)) {
        if (elem == file_path) {
          # This is the file path - assign to mediafileExtension
          channel_map[[corpus_obj@config$mediafileExtension %or_empty% "wav"]] <- channel_num
        } else {
          # This is a track extension
          channel_map[[elem]] <- channel_num
        }
      }
      channel_num <- channel_num + 1
    }
  }
  
  # Now import the media file
  import_media_to_bundle(
    corpus_obj = corpus_obj,
    session_name = session_pattern,
    bundle_name = bundle_pattern,
    file_path = file_path,
    channel_map = channel_map
  )
}

#' Import media file to a specific bundle
#' @keywords internal
#' @noRd
import_media_to_bundle <- function(corpus_obj, session_name, bundle_name, 
                                  file_path, channel_map) {
  
  if (!file.exists(file_path)) {
    cli::cli_abort("Media file not found: {.path {file_path}}")
  }
  
  if (!requireNamespace("av", quietly = TRUE)) {
    cli::cli_abort("Package {.pkg av} required for media import")
  }
  
  # Get target extension from config or default to wav
  target_ext <- corpus_obj@config$mediafileExtension %or_empty% "wav"
  
  # Create bundle directory if it doesn't exist
  bundle_dir <- file.path(
    corpus_obj@basePath,
    paste0(session_name, "_ses"),
    paste0(bundle_name, "_bndl")
  )
  
  if (!dir.exists(bundle_dir)) {
    cli::cli_abort(
      "Bundle directory does not exist: {.path {bundle_dir}}. Create bundle first."
    )
  }
  
  # Get audio info
  audio_info <- av::av_media_info(file_path)
  n_channels <- audio_info$audio$channels
  sample_rate <- audio_info$audio$sample_rate
  
  if (is.null(n_channels) || n_channels == 0) {
    cli::cli_abort("No audio channels found in {.path {file_path}}")
  }
  
  # Validate channel numbers
  requested_channels <- unique(unlist(channel_map))
  if (any(requested_channels > n_channels)) {
    cli::cli_abort(
      "File has {n_channels} channel{?s}, but channel {max(requested_channels)} was requested"
    )
  }
  
  # Convert and extract channels
  for (ext in names(channel_map)) {
    channel_num <- channel_map[[ext]]
    
    # Determine output file
    output_file <- file.path(bundle_dir, paste0(bundle_name, ".", ext))
    
    # For single channel files, can convert directly
    if (n_channels == 1 && channel_num == 1) {
      # Direct conversion
      av::av_audio_convert(
        audio = file_path,
        output = output_file,
        format = target_ext,
        sample_rate = sample_rate,
        channels = 1
      )
    } else {
      # For multi-channel, need to extract specific channel
      # Use av to convert to temporary wav, then extract channel with av filters
      temp_wav <- tempfile(fileext = ".wav")
      on.exit(unlink(temp_wav), add = TRUE)
      
      # Convert to wav with all channels
      av::av_audio_convert(
        audio = file_path,
        output = temp_wav,
        format = "wav",
        sample_rate = sample_rate
      )
      
      # Extract specific channel using av audio filter
      # The format is: channelmap=map=FL filter extracts left (first) channel
      # For channel N, use: pan=mono|c0=c{N-1}
      channel_filter <- sprintf("pan=mono|c0=c%d", channel_num - 1)
      
      av::av_audio_convert(
        audio = temp_wav,
        output = output_file,
        format = target_ext,
        sample_rate = sample_rate,
        channels = 1,
        audio_filters = channel_filter
      )
    }
    
    cli::cli_alert_success("Wrote channel {channel_num} to {.file {basename(output_file)}}")
  }
  
  # Update bundle annotation if needed (sample rate, annotates field)
  annot_file <- file.path(bundle_dir, paste0(bundle_name, "_annot.json"))
  if (file.exists(annot_file)) {
    annot <- jsonlite::read_json(annot_file, simplifyVector = FALSE)
    annot$sampleRate <- sample_rate
    annot$annotates <- paste0(bundle_name, ".", target_ext)
    jsonlite::write_json(annot, annot_file, auto_unbox = TRUE, pretty = TRUE)
  }
  
  cli::cli_alert_success("Media imported to {.val {session_name}/{bundle_name}}")
}




#' Corpus cache file update
#'
#' Builds an Emu-DBMS compliant cache file for a corpus.
#'
#' @param database_dir Path to the Emu-DBMS corpus base directory
#' @param parallel Use parallel processing (default: TRUE)
#' @param workers Number of parallel workers (default: all but one available cores are used)
#' @param batch_size Number of bundles to process in each batch for DB insertion
#' @param verbose Show progress information
#' @return A corpus object
