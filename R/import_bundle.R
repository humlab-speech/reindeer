#' @include corpus_creation.R corpus_metadata_io.R quantify_corpus.R
NULL

# ==============================================================================
# import_bundle() / import_session(): consistent import with auto track
# generation. See specs/2026-09-28-import-bundle-session-design.md.
# ==============================================================================

#' Import a bundle into a corpus: create, tag with metadata, import media,
#' and generate any already-registered SSFF tracks
#'
#' Creates the session (if new) and bundle, applies `metadata`, imports
#' `media`, then replays every corpus-registered `ssffTrackDefinitions`
#' entry that has a resolvable `generator` recipe for this one bundle -
#' the same tracks every other bundle in the corpus already has, computed
#' with this bundle's own Age/Gender norms.
#'
#' @param corpus_obj A corpus object.
#' @param session Session name (literal, created if it doesn't exist yet).
#' @param bundle Bundle name (literal).
#' @param media Media file spec, as accepted by `corpus[session, bundle] <-
#'   media` (single path, or a channel-mapped vector).
#' @param metadata Named list of bundle metadata (e.g. `list(Age = 64,
#'   Gender = "F")`), applied before track generation so DSP parameter
#'   derivation sees it.
#' @param tracks Logical; replay registered track generators for this
#'   bundle. Default `TRUE`.
#' @param verbose Show progress messages.
#' @return The corpus, invisibly.
#' @noRd
import_bundle <- function(corpus_obj, session, bundle, media,
                          metadata = list(), tracks = TRUE, verbose = TRUE) {
    create_session_and_bundle(corpus_obj, session, bundle, verbose = verbose)

  if (length(metadata) > 0) {
    corpus_assign_metadata(corpus_obj, session, bundle, metadata)
  }

  corpus_import_media(corpus_obj, session, bundle, media)

  if (isTRUE(tracks)) {
    .replay_registered_tracks_for_bundle(corpus_obj, session, bundle, verbose = verbose)
  }

  invisible(corpus_obj)
}

#' Replay every registered SSFF track generator for one bundle
#'
#' Only entries with a resolvable `generator$package`/`generator$function`
#' are replayed; connect-only definitions (no `generator`) are skipped.
#' `overwrite = TRUE` only replaces the JSON recipe entry for that track
#' name in `_DBconfig.json` - `sessionPattern`/`bundlePattern` are anchored
#' to exactly this bundle, so no other bundle's on-disk SSFF file is ever
#' touched by this call.
#'
#' @noRd
.replay_registered_tracks_for_bundle <- function(corpus_obj, session, bundle, verbose = TRUE) {
  dbConfig <- load_DBconfig(corpus_obj)
  track_defs <- dbConfig$ssffTrackDefinitions %or_empty% list()

  failures <- character(0)
  for (track_def in track_defs) {
    gen <- track_def$generator
    if (is.null(gen) || is.null(gen$package) || is.na(gen$package) ||
        is.null(gen$`function`) || is.na(gen$`function`)) {
      next
    }

    # Splice an unevaluated `pkg::fn` call (not a resolved function value) into
    # the `.using` argument - quantify.corpus() identifies the DSP routine via
    # deparse(substitute(.using)), which only sees a clean "pkg::fn" string
    # when the argument expression is itself that unevaluated call. A resolved
    # closure passed through do.call() instead deparses to the function's
    # entire source text.
    qualified_fn <- as.call(list(quote(`::`), as.name(gen$package), as.name(gen$`function`)))
    call_expr <- as.call(c(
      quote(quantify),
      list(object = corpus_obj, .using = qualified_fn,
           name = track_def$name, column_name = track_def$columnName,
           file_extension = track_def$fileExtension, overwrite = TRUE,
           session_pattern = paste0("^", session, "$"),
           bundle_pattern = paste0("^", bundle, "$"),
           .metadata_fields = c("Gender", "Age"),
           .verbose = verbose),
      gen$args %or_empty% list()
    ))

    result <- tryCatch({
      eval(call_expr)
      NULL
    }, error = function(e) conditionMessage(e))

    if (!is.null(result)) {
      # Double any literal braces so an arbitrary DSP error message can't be
      # misread as cli glue syntax.
      safe_result <- gsub("([{}])", "\\1\\1", result)
      failures[[length(failures) + 1L]] <- sprintf("%s: %s", track_def$name, safe_result)
    }
  }

  if (length(failures) > 0) {
    cli::cli_warn(c(
      "Failed to generate {length(failures)} track{?s} for {.val {session}/{bundle}}.",
      stats::setNames(failures, rep("i", length(failures)))
    ))
  }

  invisible(corpus_obj)
}

#' Import every bundle of a recording session into a corpus
#'
#' Session-level convenience for `import_bundle()`. `metadata` supplies the
#' session-level default (e.g. one speaker's Age/Gender for every bundle in
#' the session); a bundle's own `metadata` entry overrides it for that
#' bundle only. The session is created transparently by the first bundle
#' imported.
#'
#' @param corpus_obj A corpus object.
#' @param session Session name (literal, created if it doesn't exist yet).
#' @param bundles List of per-bundle specs, each a list with `bundle`,
#'   `media`, and optionally `metadata` (overrides the session-level
#'   `metadata` for that bundle).
#' @param metadata Named list of session-level default metadata.
#' @param tracks Logical; replay registered track generators for each
#'   bundle. Default `TRUE`.
#' @param verbose Show progress messages.
#' @return The corpus, invisibly.
#' @noRd
import_session <- function(corpus_obj, session, bundles,
                           metadata = list(), tracks = TRUE, verbose = TRUE) {
    for (spec in bundles) {
    bundle_metadata <- utils::modifyList(metadata, spec$metadata %or_empty% list())
    tryCatch({
      import_bundle(corpus_obj, session, spec$bundle, media = spec$media,
                    metadata = bundle_metadata, tracks = tracks, verbose = verbose)
    }, error = function(e) {
      cli::cli_warn("Failed to import bundle {.val {spec$bundle}}: {conditionMessage(e)}")
    })
  }

  invisible(corpus_obj)
}

#' Import media files into a session, one bundle per file
#'
#' Each file becomes a bundle named after the file (without extension) in
#' `session`, which is created if needed. Registered signal tracks are
#' generated for the new bundles. All files are checked before anything is
#' written: they must exist, have distinct, filesystem-safe names, and must
#' not already be bundles of the session.
#'
#' @param corpus A [corpus()].
#' @param files Character vector of audio file paths. `NULL` with
#'   `annotations`: the audio is taken from each annotation file (the EAF's
#'   media descriptor, resolved relative to the EAF; or `<name>.wav` beside a
#'   TextGrid), and a bundle that already exists without annotation levels is
#'   annotated in place.
#' @param session Session name.
#' @param metadata `NULL`; a named list applied to every bundle; or a data
#'   frame with a `bundle` column (one row per file) of per-bundle metadata.
#' @param annotations `NULL`, or one `.eaf` or `.TextGrid` path per file (same
#'   order) to annotate the new bundles with. Interval tiers / alignable EAF
#'   tiers become SEGMENT levels, point tiers EVENT levels; EAF reference
#'   tiers become extra attributes (one child per parent) or ITEM levels
#'   (several). Empty TextGrid intervals are gaps and are not imported.
#'   Levels are added to the corpus configuration; nothing is written if any
#'   file fails the checks. EAF times are integer ms, so sample positions are
#'   rounded (unless the file came from [write_annotations()], which keeps
#'   exact samples); TextGrid times are exact.
#' @param tracks Generate the corpus' registered tracks for the new bundles
#'   (default `TRUE`).
#' @param verbose Print progress.
#' @return A tibble of `session`, `bundle`, `file`, invisibly.
#' @examples
#' root <- tempfile(); dir.create(root)
#' corp <- corpus(file.path(root, "pilot_emuDB"), create = TRUE)
#' wavs <- list.files(demo_corpus()@basePath, pattern = "wav$",
#'                    recursive = TRUE, full.names = TRUE)[1:2]
#' import_media(corp, wavs, session = "S1", metadata = list(Gender = "Female"))
#' @export
import_media <- function(corpus, files = NULL, session, metadata = NULL,
                         annotations = NULL, tracks = TRUE, verbose = FALSE) {
  if (!S7::S7_inherits(corpus, reindeer::corpus)) {
    cli::cli_abort("{.arg corpus} must be a corpus")
  }
  fail <- function(msg) cli::cli_abort(msg, class = c("reindeer_import_error", "reindeer_error"),
                                      .envir = parent.frame())
  if (is.null(files) && is.null(annotations)) fail("No files to import.")
  if (!is.null(annotations)) {
    annotations <- as.character(annotations)
    bad_ext <- annotations[!tolower(tools::file_ext(annotations)) %in% c("eaf", "textgrid")]
    if (length(bad_ext) > 0L) fail(c("Only {.val .eaf} and {.val .TextGrid} annotations can be imported:", stats::setNames(bad_ext, rep("x", length(bad_ext)))))
    if (!is.null(files) && length(annotations) != length(files)) {
      fail("{.arg annotations} needs one path per file ({length(files)}), got {length(annotations)}.")
    }
    parsed <- lapply(annotations, .read_tiers)
    # checks only; an archive is checked at the rate it records
    invisible(lapply(parsed, function(x) {
      rate <- as.numeric(attr(x, "properties")[["reindeer:sample_rate"]])
      .emu_from_tiers(x, sample_rate = if (length(rate) == 1L && !is.na(rate)) rate else 1000)
    }))
  }
  existing <- list_bundles_from_cache(get_corpus_connection(corpus), corpus@.uuid)
  in_session <- existing$name[existing$session == session]

  if (is.null(files)) {
    # Media from each annotation file; a bundle that already exists (and has
    # no levels yet) is annotated in place.
    bundles <- tools::file_path_sans_ext(basename(annotations))
    files <- ifelse(bundles %in% in_session, NA_character_,
                    mapply(.annotation_media, annotations, parsed, USE.NAMES = FALSE))
    lacking <- annotations[is.na(files) & !bundles %in% in_session]
    if (length(lacking) > 0L) {
      fail(c("No audio found for:", stats::setNames(lacking, rep("x", length(lacking))),
             "i" = "Put the audio file named in the annotation next to it, or pass {.arg files}."))
    }
    filled <- bundles[bundles %in% in_session]
    full <- filled[vapply(filled, function(b) .bundle_has_levels(corpus, session, b), logical(1))]
    if (length(full) > 0L) fail(c("Bundles already have annotation levels:", stats::setNames(full, rep("x", length(full)))))
  } else {
    files <- as.character(files)
    if (length(files) == 0L) fail("No files to import.")
    missing <- files[!file.exists(files)]
    if (length(missing) > 0L) fail(c("Files not found:", stats::setNames(missing, rep("x", length(missing)))))
    bundles <- tools::file_path_sans_ext(basename(files))
    clash <- bundles[bundles %in% in_session]
    if (length(clash) > 0L) fail(c("Bundles already exist in this session:", stats::setNames(clash, rep("x", length(clash)))))
  }
  if (anyDuplicated(bundles)) fail("Two files would become the same bundle name.")
  if (!all(vapply(c(session, bundles), .safe_part, logical(1)))) {
    fail("Session and file names must not contain path separators or '..'.")
  }

  per_bundle <- function(b) {
    if (is.null(metadata)) return(list())
    if (is.data.frame(metadata)) {
      row <- metadata[metadata$bundle == b, setdiff(names(metadata), c("session", "bundle")), drop = FALSE]
      if (nrow(row) == 0L) return(list())
      row <- as.list(row[1, , drop = FALSE])
      return(row[!vapply(row, function(v) is.na(v[1]), logical(1))])
    }
    as.list(metadata)
  }
  for (i in seq_along(bundles)) {
    if (is.na(files[i])) {
      md <- per_bundle(bundles[i])
      if (length(md) > 0L) corpus_assign_metadata(corpus, session, bundles[i], md)
    } else {
      import_bundle(corpus, session, bundles[i], media = files[i],
                    metadata = per_bundle(bundles[i]), tracks = tracks, verbose = verbose)
    }
    if (!is.null(annotations)) {
      sr <- .bundle_sample_rate(corpus, session, bundles[i])
      .import_eaf_into_bundle(corpus, session, bundles[i], .emu_from_tiers(parsed[[i]], sr))
    }
  }
  invisible(tibble::tibble(session = session, bundle = bundles, file = files))
}
