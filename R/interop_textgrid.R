# ==============================================================================
# Praat TextGrid round-trip
# ==============================================================================
#
# Reading goes through pladdrr (Praat's own reader); writing is pure R (long
# or short text format, gaps filled with empty intervals).
#
# A TextGrid is a list of tiers, where each tier is either an IntervalTier
# (segments with start/end/label) or a TextTier (events with time/label).
# We round-trip both shapes through a flat tibble with columns:
#   tier, type, start, end, label
# (TextTier rows have start == end.)

# Internal: read a TextGrid with pladdrr (Praat's own reader: long and short
# text format, UTF-8/UTF-16, binary) into the flat tibble described above.
# Tiers keep file order; times are seconds.
.read_textgrid_pladdrr <- function(path) {
  if (!requireNamespace("pladdrr", quietly = TRUE)) {
    .companion_abort("pladdrr", "reading Praat TextGrids")
  }
  tg <- tryCatch(pladdrr::TextGrid(path), error = function(e) {
    .import_abort("Cannot read {.path {path}} as a TextGrid: {conditionMessage(e)}")
  })
  d <- as.data.frame(tg$as_data_frame())
  tiers <- tg$get_tier_names()
  d <- d[order(match(d$tier_name, tiers), d$item_number), , drop = FALSE]
  point <- d$tier_type == "point"
  tibble::tibble(
    tier = d$tier_name,
    type = ifelse(point, "TextTier", "IntervalTier"),
    start = d$start_time,
    end = ifelse(point, d$start_time, d$end_time),
    label = d$label
  )
}

#' Read a Praat TextGrid into a tibble
#'
#' Reads through pladdrr (Praat's own TextGrid reader), so every format
#' Praat writes is accepted. Returns a tibble with one row per interval /
#' point, in file order, including empty-labelled intervals.
#'
#' @param path Path to a `.TextGrid` file.
#' @return A tibble with columns `tier`, `type` (`"IntervalTier"` or
#'   `"TextTier"`), `start`, `end` (seconds), `label`.
#' @noRd
read_textgrid <- function(path) {
  if (!file.exists(path)) {
    cli::cli_abort("File not found: {.path {path}}")
  }
  .read_textgrid_pladdrr(path)
}


# Internal: escape embedded quotes in a label per Praat convention.
.tg_escape <- function(s) {
  if (is.na(s)) return("")
  gsub('"', '""', s, fixed = TRUE)
}

# Internal: render one IntervalTier or TextTier block in long format.
.tg_render_tier_long <- function(tier_name, type, rows, xmin, xmax,
                                  tier_idx) {
  out <- character()
  add <- function(...) out <<- c(out, paste0(...))
  add("    item [", tier_idx, "]:")
  add('        class = "', type, '"')
  add('        name = "', .tg_escape(tier_name), '"')
  add("        xmin = ", xmin)
  add("        xmax = ", xmax)
  if (type == "IntervalTier") {
    add("        intervals: size = ", nrow(rows))
    for (k in seq_len(nrow(rows))) {
      add("        intervals [", k, "]:")
      add("            xmin = ", rows$start[k])
      add("            xmax = ", rows$end[k])
      add('            text = "', .tg_escape(rows$label[k]), '"')
    }
  } else {
    add("        points: size = ", nrow(rows))
    for (k in seq_len(nrow(rows))) {
      add("        points [", k, "]:")
      add("            number = ", rows$start[k])
      add('            mark = "', .tg_escape(rows$label[k]), '"')
    }
  }
  out
}

#' Write a segment_list (or compatible tibble) as a Praat TextGrid
#'
#' Writes a `.TextGrid` file (long format by default; short with
#' `short = TRUE`). Each requested level becomes a separate
#' `IntervalTier` (or `TextTier` when the rows' `type` column is `EVENT`).
#'
#' Times are written in seconds. If the input columns are in milliseconds
#' (as `segment_list` start/end are), they are divided by 1000.
#'
#' @param seg A `segment_list` or compatible tibble. Must contain
#'   `start`, `end`, `labels`, `level`; optionally `type`.
#' @param path Output file path.
#' @param levels Optional character vector of levels to include. By
#'   default, all levels present in `seg`.
#' @param short Logical. Write the compact short-text format instead of
#'   the more readable long format.
#' @param encoding Either `"UTF-8"` (default) or `"UTF-16LE"`.
#' @return The file path, invisibly.
#' @examplesIf interactive()
#' segs <- query(corp, "Phonetic == V") |> collect()
#' write_textgrid(segs, "phonetic.TextGrid")
#' @noRd
write_textgrid <- function(seg, path, levels = NULL,
                            short = FALSE, encoding = "UTF-8") {
    if (!is.data.frame(seg)) {
    cli::cli_abort("{.arg seg} must be a data.frame")
  }
  required <- c("start", "end", "labels", "level")
  missing <- setdiff(required, names(seg))
  if (length(missing) > 0L) {
    cli::cli_abort("{.arg seg} missing column{?s}: {.val {missing}}")
  }

  df <- tibble::as_tibble(seg)
  if (is.null(levels)) levels <- unique(df$level)
  df <- df[df$level %in% levels, , drop = FALSE]
  if (nrow(df) == 0L) {
    cli::cli_abort("No rows match {.arg levels}: {.val {levels}}")
  }

  # ms -> seconds. segment_list times are milliseconds by convention.
  start_s <- df$start / 1000
  end_s   <- df$end   / 1000
  type_v <- if ("type" %in% names(df)) df$type else rep("SEGMENT", nrow(df))
  df$.start_s <- start_s
  df$.end_s   <- end_s
  df$.type    <- type_v
  df$.label   <- as.character(df$labels)

  xmin_all <- min(c(df$.start_s, 0), na.rm = TRUE)
  xmax_all <- max(df$.end_s, na.rm = TRUE)

  out_lines <- character()
  add <- function(...) out_lines <<- c(out_lines, paste0(...))
  if (!short) {
    add('File type = "ooTextFile"')
    add('Object class = "TextGrid"')
    add("")
    add("xmin = ", xmin_all)
    add("xmax = ", xmax_all)
    add("tiers? <exists>")
    add("size = ", length(levels))
    add("item []:")
    for (idx in seq_along(levels)) {
      lvl <- levels[idx]
      rows <- df[df$level == lvl, , drop = FALSE]
      tier_type <- if (all(rows$.type == "EVENT")) "TextTier" else "IntervalTier"
      tier_rows <- tibble::tibble(
        start = rows$.start_s, end = rows$.end_s, label = rows$.label
      )
      out_lines <- c(
        out_lines,
        .tg_render_tier_long(lvl, tier_type, tier_rows, xmin_all, xmax_all, idx)
      )
    }
  } else {
    add('File type = "ooTextFile"')
    add('Object class = "TextGrid"')
    add("")
    add(xmin_all)
    add(xmax_all)
    add("<exists>")
    add(length(levels))
    for (lvl in levels) {
      rows <- df[df$level == lvl, , drop = FALSE]
      tier_type <- if (all(rows$.type == "EVENT")) "TextTier" else "IntervalTier"
      add('"', tier_type, '"')
      add('"', .tg_escape(lvl), '"')
      add(xmin_all); add(xmax_all); add(nrow(rows))
      for (k in seq_len(nrow(rows))) {
        if (tier_type == "IntervalTier") {
          add(rows$.start_s[k]); add(rows$.end_s[k])
          add('"', .tg_escape(rows$.label[k]), '"')
        } else {
          add(rows$.start_s[k])
          add('"', .tg_escape(rows$.label[k]), '"')
        }
      }
    }
  }

  con <- file(path, open = "wb", encoding = encoding)
  on.exit(close(con))
  if (encoding == "UTF-16LE") {
    writeBin(as.raw(c(0xFF, 0xFE)), con)
    txt <- paste0(paste(out_lines, collapse = "\n"), "\n")
    raw <- iconv(txt, from = "UTF-8", to = "UTF-16LE", toRaw = TRUE)[[1]]
    writeBin(raw, con)
  } else {
    writeLines(out_lines, con, useBytes = TRUE)
  }
  invisible(path)
}
