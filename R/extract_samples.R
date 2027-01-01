#' Extract the audio of segments
#'
#' Cut the audio of each segment in a `segment_list` out of its bundle's media
#' file and write it as a separate audio file. Sample positions come from the
#' `sample_start` and `sample_end` columns (the same columns [query()] returns),
#' so the extracted audio matches the segment's annotation exactly.
#'
#' Files are named `<bundle>[_<labels>][_<metadata ...>]_<sample_start>_<sample_end>_<sample_rate>.<ext>`
#' (the optional parts are joined with `field_separator`; the sample rate is the
#' segment's). They can be grouped into one sub-directory per session and/or
#' bundle. With `encode_name = TRUE`, the bundle name in the output path is the
#' MD5 hash of the bundle name, hiding the recording's origin.
#'
#' A `lazy_segment_list` is collected before extraction. For compatibility with
#' earlier versions of reindeer, `extract_samples(emuDBhandle, seglist,
#' output.directory = ..., include.labels = ..., ...)` is still accepted: the
#' old dotted argument names are mapped to their snake_case equivalents with a
#' deprecation warning, and a `corpus` or emuR handle may be passed first when
#' the segment list is a plain data frame.
#'
#' @param segs A [segment_list()] (or a [lazy_segment_list()], which is
#'   collected first). A plain data frame with the same columns is accepted
#'   when the corpus is supplied as well.
#' @param output_dir Directory to write the extracted files to. It is created
#'   recursively if needed.
#' @param ... For compatibility with earlier versions: the old dotted argument
#'   names (`output.directory`, `include.labels`, `include.metadata.fields`,
#'   `create.session.subdir`, `create.bundle.subdir`, `encode.name`,
#'   `field.separator`), and an `emuDBhandle`/`corpus` and `seglist` pair.
#' @param include_labels Include the segment label in the output file name?
#'   Default `FALSE`.
#' @param include_metadata_fields Metadata fields whose values are included in
#'   the output file name. Either a character vector of field names or `TRUE`
#'   for every metadata field. Unknown field names are an error. Default
#'   `FALSE` (no metadata).
#' @param create_session_subdir Put files from different sessions in separate
#'   sub-directories? Default `TRUE`.
#' @param create_bundle_subdir Put files from different bundles in separate
#'   sub-directories? Default `TRUE`.
#' @param encode_name Replace the bundle name in the output path with the MD5
#'   hash of the bundle name? Default `FALSE`.
#' @param field_separator Separator used between name components. Default `"_"`.
#' @return The paths of the written files, invisibly, in input row order.
#' @family signal
#' @seealso [query()], [quantify()], [write_annotations()]
#' @examplesIf requireNamespace("av", quietly = TRUE)
#' corp <- demo_corpus()
#' segs <- query(corp, "Phonetic == p", lazy = FALSE)
#' out <- tempfile("extract_")
#' paths <- extract_samples(segs, out, include_labels = TRUE)
#' length(paths)
#' list.files(out, recursive = TRUE)
#' @export
extract_samples <- function(segs, output_dir = NULL, ...,
                            include_labels = FALSE,
                            include_metadata_fields = FALSE,
                            create_session_subdir = TRUE,
                            create_bundle_subdir = TRUE,
                            encode_name = FALSE,
                            field_separator = "_") {
  # Keep track of which new-style arguments the caller supplied, so an old
  # dotted alias in `...` cannot silently override an explicit new value.
  supplied <- c(
    include_labels = !missing(include_labels),
    include_metadata_fields = !missing(include_metadata_fields),
    create_session_subdir = !missing(create_session_subdir),
    create_bundle_subdir = !missing(create_bundle_subdir),
    encode_name = !missing(encode_name),
    field_separator = !missing(field_separator)
  )
  opts <- list(
    include_labels = include_labels,
    include_metadata_fields = include_metadata_fields,
    create_session_subdir = create_session_subdir,
    create_bundle_subdir = create_bundle_subdir,
    encode_name = encode_name,
    field_separator = field_separator
  )

  dots <- list(...)
  dot_names <- names(dots)
  if (is.null(dot_names)) dot_names <- rep("", length(dots))

  # Accept the old positional/named leading pair without treating it as an
  # unknown argument: legacy `emuDBhandle` and `seglist`.
  corpus_arg <- NULL
  legacy_segs <- NULL
  if ("emuDBhandle" %in% dot_names || "corpus" %in% dot_names) {
    which_corpus <- intersect(c("emuDBhandle", "corpus"), dot_names)
    if (length(which_corpus) > 1L) {
      cli::cli_abort("More than one corpus was supplied.",
                     class = c("reindeer_validation_error", "reindeer_error"))
    }
    corpus_arg <- dots[[which_corpus]]
    keep <- dot_names != which_corpus
    dots <- dots[keep]
    dot_names <- dot_names[keep]
  }
  if ("seglist" %in% dot_names) {
    legacy_segs <- dots[["seglist"]]
    keep <- dot_names != "seglist"
    dots <- dots[keep]
    dot_names <- dot_names[keep]
  }

  dots <- .rename_args(dots, c(
    output.directory = "output_dir",
    include.labels = "include_labels",
    include.metadata.fields = "include_metadata_fields",
    create.session.subdir = "create_session_subdir",
    create.bundle.subdir = "create_bundle_subdir",
    encode.name = "encode_name",
    field.separator = "field_separator"
  ), "extract_samples")
  dot_names <- names(dots)
  if (is.null(dot_names)) dot_names <- rep("", length(dots))
  extra <- dots[dot_names == ""]
  named_dots <- dots[dot_names != ""]
  dot_output_dir <- NULL
  option_set <- supplied
  if (length(named_dots) > 0L) {
    for (i in seq_along(named_dots)) {
      nm <- names(named_dots)[i]
      val <- named_dots[[i]]
      if (nm == "output_dir") {
        if (!is.null(dot_output_dir)) {
          cli::cli_abort("Argument {.arg output_dir} was supplied more than once.",
                         class = c("reindeer_validation_error", "reindeer_error"))
        }
        dot_output_dir <- val
      } else {
        if (!nm %in% names(opts)) {
          cli::cli_abort("Unknown argument {.arg {nm}}.",
                         class = c("reindeer_validation_error", "reindeer_error"))
        }
        if (isTRUE(option_set[[nm]])) {
          cli::cli_abort("Argument {.arg {nm}} was supplied more than once.",
                         class = c("reindeer_validation_error", "reindeer_error"))
        }
        opts[[nm]] <- val
        option_set[[nm]] <- TRUE
      }
    }
  }

  # In the old `(emuDBhandle, seglist, output.directory, include.labels, ...)`
  # call, arguments after the second positional fill the remaining old slots
  # in order. Parse those before categorizing the remaining values by type.
  old_layout <- (!missing(segs) && .extract_is_corpus(segs)) ||
    !is.null(corpus_arg)
  if (old_layout && length(extra) > 0L) {
    known_vals <- list()
    if (!missing(segs)) known_vals <- c(known_vals, list(segs))
    if (!missing(output_dir) && !is.null(output_dir)) {
      known_vals <- c(known_vals, list(output_dir))
    }
    if (!is.null(legacy_segs)) known_vals <- c(known_vals, list(legacy_segs))
    if (!is.null(dot_output_dir)) known_vals <- c(known_vals, list(dot_output_dir))
    have_segments <- any(vapply(known_vals, .extract_is_segments, logical(1)))
    have_dir <- any(vapply(known_vals, .is_string, logical(1)))
    old_slots <- c("include_labels", "include_metadata_fields",
                   "create_session_subdir", "create_bundle_subdir",
                   "encode_name", "field_separator")
    extra_keep <- list()
    for (val in extra) {
      if (!have_segments && .extract_is_segments(val)) {
        extra_keep[[length(extra_keep) + 1L]] <- val
        have_segments <- TRUE
        next
      }
      if (!have_dir && .is_string(val)) {
        extra_keep[[length(extra_keep) + 1L]] <- val
        have_dir <- TRUE
        next
      }
      assigned <- FALSE
      for (slot in old_slots) {
        if (!isTRUE(option_set[[slot]])) {
          opts[[slot]] <- val
          option_set[[slot]] <- TRUE
          assigned <- TRUE
          break
        }
      }
      if (!assigned) {
        cli::cli_abort(
          "Too many positional arguments were supplied.",
          class = c("reindeer_validation_error", "reindeer_error"))
      }
    }
    extra <- extra_keep
  }

  # Categorize all positional and legacy values by what they are. This lets
  # both `extract_samples(segs, out)` and the old
  # `extract_samples(handle, seglist, out)` / `extract_samples(corp, segs, out)`
  # call shapes work.
  candidates <- list()
  if (!missing(segs)) candidates$segs <- segs
  if (!missing(output_dir) && !is.null(output_dir)) candidates$output_dir <- output_dir
  if (!is.null(legacy_segs)) candidates$seglist <- legacy_segs
  if (!is.null(dot_output_dir)) candidates$dot_output_dir <- dot_output_dir
  if (length(extra) > 0L) {
    for (i in seq_along(extra)) candidates[[paste0("extra", i)]] <- extra[[i]]
  }

  segments <- list()
  corpora <- list()
  dirs <- list()
  for (nm in names(candidates)) {
    val <- candidates[[nm]]
    if (is.null(val)) next
    if (.extract_is_segments(val)) {
      segments[[length(segments) + 1L]] <- val
    } else if (.extract_is_corpus(val)) {
      corpora[[length(corpora) + 1L]] <- val
    } else if (.is_string(val)) {
      dirs[[length(dirs) + 1L]] <- val
    } else {
      cli::cli_abort(
        c("Argument {.arg {nm}} has an unsupported type.",
          "x" = "Expected a segment list, a corpus, or a directory path; got {.cls {class(val)}}."),
        class = c("reindeer_validation_error", "reindeer_error"))
    }
  }
  if (!is.null(corpus_arg)) corpora[[length(corpora) + 1L]] <- corpus_arg

  if (length(segments) == 0L) {
    cli::cli_abort(
      c("{.arg segs} is required.",
        "i" = "Pass a segment_list (for example from {.fn query}), or an old-style corpus/emuDBhandle plus a segment data frame."),
      class = c("reindeer_validation_error", "reindeer_error"))
  }
  if (length(segments) > 1L) {
    cli::cli_abort("Segments were supplied more than once.",
                   class = c("reindeer_validation_error", "reindeer_error"))
  }
  if (length(corpora) > 1L) {
    cli::cli_abort("More than one corpus was supplied.",
                   class = c("reindeer_validation_error", "reindeer_error"))
  }
  if (length(dirs) == 0L) {
    cli::cli_abort("{.arg output_dir} is required.",
                   class = c("reindeer_validation_error", "reindeer_error"))
  }
  if (length(dirs) > 1L) {
    cli::cli_abort("{.arg output_dir} was supplied more than once.",
                   class = c("reindeer_validation_error", "reindeer_error"))
  }
  output_dir <- dirs[[1]]
  if (!nzchar(output_dir)) {
    cli::cli_abort("{.arg output_dir} must not be empty.",
                   class = c("reindeer_validation_error", "reindeer_error"))
  }

  # Validate options.
  for (nm in c("include_labels", "create_session_subdir",
               "create_bundle_subdir", "encode_name")) {
    if (!.is_flag(opts[[nm]])) {
      cli::cli_abort("{.arg {nm}} must be TRUE or FALSE.",
                     class = c("reindeer_validation_error", "reindeer_error"))
    }
  }
  if (!.is_string(opts$field_separator)) {
    cli::cli_abort("{.arg field_separator} must be a single character string.",
                   class = c("reindeer_validation_error", "reindeer_error"))
  }
  include_metadata_fields <- opts$include_metadata_fields
  if (!is.logical(include_metadata_fields) &&
      !is.character(include_metadata_fields)) {
    cli::cli_abort(
      "{.arg include_metadata_fields} must be TRUE, FALSE, or a character vector of metadata fields.",
      class = c("reindeer_validation_error", "reindeer_error"))
  }
  if (is.logical(include_metadata_fields) && !.is_flag(include_metadata_fields)) {
    cli::cli_abort("{.arg include_metadata_fields} must be TRUE or FALSE.",
                   class = c("reindeer_validation_error", "reindeer_error"))
  }
  if (is.character(include_metadata_fields) && anyNA(include_metadata_fields)) {
    cli::cli_abort("{.arg include_metadata_fields} must not contain missing values.",
                   class = c("reindeer_validation_error", "reindeer_error"))
  }

  # Resolve the corpus and materialize a lazy segment list.
  segs_obj <- segments[[1]]
  corpus_source <- if (length(corpora)) corpora[[1]] else NULL
  if (S7::S7_inherits(segs_obj, lazy_segment_list)) {
    if (is.null(corpus_source) &&
        S7::S7_inherits(segs_obj@corpus, corpus)) {
      corpus_source <- segs_obj@corpus
    }
    segs_obj <- dplyr::collect(segs_obj)
  }
  if (S7::S7_inherits(corpus_source, corpus)) {
    corpus_obj <- corpus_source
  } else if (!is.null(corpus_source)) {
    corpus_obj <- corpus(corpus_source, verbose = FALSE)
  } else if (S7::S7_inherits(segs_obj, segment_list)) {
    db_path <- segs_obj@db_path
    if (!nzchar(db_path) || !dir.exists(db_path)) {
      cli::cli_abort(
        c("Cannot access corpus",
          "x" = "The segment list has no valid database path: {.path {db_path}}",
          "i" = "Pass a {.cls corpus} alongside the segments, or build them with {.fn query}."),
        class = c("reindeer_corpus_access_error", "reindeer_error"))
    }
    corpus_obj <- get_corpus_cached(segs_obj)
  } else {
    cli::cli_abort(
      c("Cannot determine corpus",
        "i" = "Pass a segment_list with a valid db_path or supply a corpus."),
      class = c("reindeer_corpus_access_error", "reindeer_error"))
  }

  df <- as.data.frame(segs_obj)
  required <- c("session", "bundle", "sample_start", "sample_end", "sample_rate")
  missing_cols <- setdiff(required, names(df))
  if (length(missing_cols) > 0L) {
    cli::cli_abort(
      c("Segment data is missing required column{?s}: {.field {missing_cols}}.",
        "i" = "Use a segment_list from {.fn query}, or a data frame with the same columns."),
      class = c("reindeer_validation_error", "reindeer_error"))
  }
  if (isTRUE(opts$include_labels) && !"labels" %in% names(df)) {
    cli::cli_abort(
      "{.arg include_labels} needs a {.field labels} column.",
      class = c("reindeer_validation_error", "reindeer_error"))
  }

  session <- as.character(df$session)
  bundle <- as.character(df$bundle)
  sample_start <- df$sample_start
  sample_end <- df$sample_end
  sample_rate <- df$sample_rate
  if (anyNA(session) || anyNA(bundle)) {
    cli::cli_abort(
      "{.field session} and {.field bundle} must not contain missing values.",
      class = c("reindeer_validation_error", "reindeer_error"))
  }
  if (!is.numeric(sample_start) || !is.numeric(sample_end) ||
      !is.numeric(sample_rate)) {
    cli::cli_abort(
      "{.field sample_start}, {.field sample_end}, and {.field sample_rate} must be numeric.",
      class = c("reindeer_validation_error", "reindeer_error"))
  }
  if (anyNA(sample_start) || anyNA(sample_end) || anyNA(sample_rate) ||
      any(!is.finite(sample_start)) || any(!is.finite(sample_end)) ||
      any(!is.finite(sample_rate))) {
    cli::cli_abort(
      "{.field sample_start}, {.field sample_end}, and {.field sample_rate} must be finite.",
      class = c("reindeer_validation_error", "reindeer_error"))
  }
  if (any(sample_rate <= 0)) {
    cli::cli_abort("{.field sample_rate} must be positive.",
                   class = c("reindeer_validation_error", "reindeer_error"))
  }
  if (any(sample_start < 0) || any(sample_end < sample_start)) {
    cli::cli_abort("Invalid sample bounds: {.field sample_start} must be >= 0 and {.field sample_end} >= {.field sample_start}.",
                   class = c("reindeer_validation_error", "reindeer_error"))
  }
  if (any(sample_start != round(sample_start)) ||
      any(sample_end != round(sample_end))) {
    cli::cli_abort(
      "{.field sample_start} and {.field sample_end} must be whole sample numbers.",
      class = c("reindeer_validation_error", "reindeer_error"))
  }

  # Metadata fields to append to the file names.
  meta_fields <- character(0)
  md <- NULL
  if (is.logical(include_metadata_fields)) {
    if (isTRUE(include_metadata_fields)) {
      md <- get_metadata(corpus_obj)
      meta_fields <- setdiff(names(md), c("session", "bundle"))
    }
  } else {
    if (length(include_metadata_fields) > 0L) {
      md <- get_metadata(corpus_obj)
      missing_fields <- setdiff(include_metadata_fields, names(md))
      if (length(missing_fields) > 0L) {
        cli::cli_abort(
          c("Please make sure that all fields named in {.arg include_metadata_fields} are metadata fields in the database.",
            "x" = "Not found: {.val {missing_fields}}"),
          class = c("reindeer_metadata_error", "reindeer_error"))
      }
      meta_fields <- include_metadata_fields
    }
  }

  # Build the output name components.
  n <- nrow(df)
  sep <- opts$field_separator
  parts <- NULL
  if (isTRUE(opts$include_labels)) {
    parts <- trimws(as.character(df$labels))
  }
  if (length(meta_fields) > 0L) {
    idx <- match(
      paste(session, bundle, sep = "\x01"),
      paste(as.character(md$session), as.character(md$bundle), sep = "\x01")
    )
    for (f in meta_fields) {
      vals <- .extract_meta_text(md[[f]][idx], sep)
      parts <- if (is.null(parts)) vals else paste(parts, vals, sep = sep)
    }
  }
  label_part <- if (is.null(parts)) rep(sep, n) else paste0(sep, parts, sep)

  bundle_out <- bundle
  if (isTRUE(opts$encode_name) && n > 0L) {
    uniq <- unique(bundle)
    hashes <- vapply(uniq, function(b) {
      digest::digest(b, algo = "md5", serialize = FALSE)
    }, character(1))
    bundle_out <- unname(hashes[match(bundle, uniq)])
  }

  media_ext <- corpus_obj@config$mediafileExtension %or_empty% "wav"
  media_ext <- sub("^\\.", "", as.character(media_ext)[1])
  if (!nzchar(media_ext)) media_ext <- "wav"
  media_file <- file.path(
    corpus_obj@basePath,
    paste0(session, session.suffix),
    paste0(bundle, bundle.dir.suffix),
    paste0(bundle, ".", media_ext)
  )

  out_root <- output_dir
  if (!dir.exists(out_root)) {
    dir.create(out_root, recursive = TRUE, showWarnings = FALSE)
    if (!dir.exists(out_root)) {
      cli::cli_abort("Cannot create output directory {.path {out_root}}.",
                     class = c("reindeer_extract_error", "reindeer_error"))
    }
  }

  if (n == 0L) return(invisible(character(0)))

  out_dir <- if (isTRUE(opts$create_session_subdir)) {
    file.path(out_root, session)
  } else {
    rep(out_root, n)
  }
  if (isTRUE(opts$create_bundle_subdir)) {
    out_dir <- file.path(out_dir, bundle_out)
  }
  for (d in unique(out_dir)) {
    if (!dir.exists(d)) dir.create(d, recursive = TRUE, showWarnings = FALSE)
    if (!dir.exists(d)) {
      cli::cli_abort("Cannot create output directory {.path {d}}.",
                     class = c("reindeer_extract_error", "reindeer_error"))
    }
  }
  start_txt <- format(sample_start, scientific = FALSE, trim = TRUE)
  end_txt <- format(sample_end, scientific = FALSE, trim = TRUE)
  rate_txt <- format(sample_rate, scientific = FALSE, trim = TRUE)
  out_file <- file.path(
    out_dir,
    paste0(bundle_out, label_part,
           start_txt, sep, end_txt, sep, rate_txt,
           ".", media_ext)
  )

  missing_media <- unique(media_file[!file.exists(media_file)])
  if (length(missing_media) > 0L) {
    cli::cli_abort(
      c("Media file{?s} not found:",
        stats::setNames(missing_media, rep("x", length(missing_media))),
        "i" = "Each bundle is expected to have its media file in its bundle directory."),
      class = c("reindeer_extract_error", "reindeer_error"))
  }

  if (!requireNamespace("av", quietly = TRUE)) {
    .companion_abort("av", "extracting audio samples")
  }

  # Cache the media properties per file rather than per segment.
  media_info <- new.env(parent = emptyenv())
  get_media_info <- function(f) {
    if (!exists(f, envir = media_info, inherits = FALSE)) {
      info <- tryCatch(
        av::av_media_info(f)$audio,
        error = function(e) cli::cli_abort(
          c("Cannot read media file {.file {f}}.",
            "x" = conditionMessage(e)),
          parent = e, class = c("reindeer_extract_error", "reindeer_error"))
      )
      if (is.null(info) || nrow(info) == 0L) {
        cli::cli_abort("No audio stream found in {.file {f}}.",
                       class = c("reindeer_extract_error", "reindeer_error"))
      }
      channels <- as.integer(info$channels[1])
      file_sr <- as.numeric(info$sample_rate[1])
      fmt <- as.character(info$sample_fmt[1])
      if (is.na(channels) || channels < 1L ||
          is.na(file_sr) || file_sr <= 0) {
        cli::cli_abort("Invalid audio properties in {.file {f}}.",
                       class = c("reindeer_extract_error", "reindeer_error"))
      }
      bits <- if (length(fmt) == 1L && !is.na(fmt) &&
                  grepl("^s16", fmt)) 16L else 32L
      codec <- as.character(info$codec[1])
      seekable <- length(codec) == 1L && !is.na(codec) &&
        grepl("^pcm_", codec)
      assign(f, list(channels = channels, bits = bits, seekable = seekable,
                     sample_rate = file_sr),
             envir = media_info)
    }
    get(f, envir = media_info, inherits = FALSE)
  }

  # Process one media file at a time: PCM can be seeked exactly, while
  # compressed streams (m4a, mp3, flac, ...) are decoded once and sliced by
  # sample index. Seeking compressed streams in av can return packet-aligned
  # fragments instead of the requested range.
  paths <- vector("character", n)
  for (f in unique(media_file)) {
    rows <- which(media_file == f)
    info <- get_media_info(f)
    channels <- info$channels
    media_sr <- info$sample_rate
    full_raw <- NULL
    if (!isTRUE(info$seekable)) {
      full_raw <- tryCatch(
        av::read_audio_bin(f),
        error = function(err) cli::cli_abort(
          c("Cannot read audio from {.file {f}}.",
            "x" = conditionMessage(err)),
          parent = err, class = c("reindeer_extract_error", "reindeer_error"))
      )
    }
    for (r in rows) {
      s <- sample_start[r]
      e <- sample_end[r]
      n_frames <- as.integer(round(e - s))
      if (n_frames <= 0L) n_frames <- 1L
      expected <- n_frames * channels
      if (is.null(full_raw)) {
        raw <- tryCatch(
          av::read_audio_bin(
            f,
            start_time = s / media_sr,
            end_time = (s + n_frames) / media_sr
          ),
          error = function(err) cli::cli_abort(
            c("Cannot read audio from {.file {f}}.",
              "x" = conditionMessage(err)),
            parent = err, class = c("reindeer_extract_error", "reindeer_error"))
        )
        n_avail <- length(raw)
      } else {
        raw <- full_raw
        n_avail <- length(raw) - as.integer(s * channels)
      }
      if (n_avail < expected) {
        cli::cli_abort(
          c("Segment {r} asks for samples {s} to {e} in {.file {f}}, past the end of the media file."),
          class = c("reindeer_extract_error", "reindeer_error"))
      }
      if (is.null(full_raw)) {
        pcm <- raw[seq_len(expected)]
      } else {
        start_i <- as.integer(s * channels) + 1L
        pcm <- raw[start_i:(start_i + expected - 1L)]
      }
      .extract_write_audio(out_file[r], pcm, sr = media_sr,
                           channels = channels, bits = info$bits,
                           ext = media_ext)
      paths[r] <- out_file[r]
    }
  }
  invisible(paths)
}

.extract_is_corpus <- function(x) {
  if (S7::S7_inherits(x, reindeer::corpus)) return(TRUE)
  if (inherits(x, "emuDBhandle")) return(TRUE)
  if (is.list(x) && !is.data.frame(x) && !is.null(x$basePath)) return(TRUE)
  if (is.character(x) && length(x) == 1L && !is.na(x) &&
      endsWith(x, "_emuDB") && dir.exists(x)) return(TRUE)
  FALSE
}

.extract_is_segments <- function(x) {
  S7::S7_inherits(x, reindeer::segment_list) ||
    S7::S7_inherits(x, reindeer::lazy_segment_list) ||
    is.data.frame(x)
}

.extract_meta_text <- function(x, sep) {
  if (is.null(x)) return(character(0))
  vapply(x, function(v) {
    if (is.null(v) || length(v) == 0L) return(NA_character_)
    if (is.list(v)) v <- unlist(v, use.names = FALSE)
    if (length(v) == 1L && is.na(v)) return(NA_character_)
    paste(as.character(v), collapse = sep)
  }, character(1), USE.NAMES = FALSE)
}

.extract_write_audio <- function(path, pcm, sr, channels, bits, ext) {
  is_wav <- tolower(ext) %in% c("wav", "wave")
  if (bits == 16L) {
    pcm <- as.integer(round(pcm / 65536))
  } else {
    bits <- 32L
    pcm <- as.integer(pcm)
  }
  if (is_wav) {
    .extract_write_wav(path, pcm, sr = sr, channels = channels, bits = bits)
    return(invisible(path))
  }
  tmp <- tempfile(fileext = ".wav")
  on.exit(unlink(tmp), add = TRUE)
  .extract_write_wav(tmp, pcm, sr = sr, channels = channels, bits = bits)
  err <- tryCatch({
    av::av_audio_convert(tmp, output = path, verbose = FALSE)
    NULL
  }, error = function(e) e)
  if (!is.null(err)) {
    cli::cli_abort(
      c("Cannot write audio file {.file {path}}.",
        "x" = conditionMessage(err)),
      parent = err, class = c("reindeer_extract_error", "reindeer_error"))
  }
  invisible(path)
}

.extract_write_wav <- function(path, pcm, sr, channels, bits) {
  bytes <- bits %/% 8L
  n <- length(pcm)
  data_size <- n * bytes
  sr <- as.integer(round(sr))
  con <- file(path, "wb")
  on.exit(close(con), add = TRUE)
  write_chr <- function(x) writeBin(charToRaw(x), con)
  write_int <- function(x, size) {
    writeBin(as.integer(x), con, size = size, endian = "little")
  }
  write_chr("RIFF")
  write_int(36 + data_size, 4L)
  write_chr("WAVE")
  write_chr("fmt ")
  write_int(16L, 4L)
  write_int(1L, 2L)
  write_int(channels, 2L)
  write_int(sr, 4L)
  write_int(sr * channels * bytes, 4L)
  write_int(channels * bytes, 2L)
  write_int(bits, 2L)
  write_chr("data")
  write_int(data_size, 4L)
  writeBin(as.integer(pcm), con, size = bytes, endian = "little")
  invisible(path)
}
