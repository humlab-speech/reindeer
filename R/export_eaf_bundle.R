# ==============================================================================
# emuDB bundle -> EAF (lossless archive copy)
# ==============================================================================
#
# Reads the bundle's `_annot.json` (ground truth) and writes every level:
#   - SEGMENT / EVENT items: alignable annotations at their sample times
#   - ITEM items: alignable annotations spanning their time-bearing
#     descendants; items that overlap go to overflow tiers `Level.2`, ...
#   - extra attributes of a level: Symbolic_Association tiers under it
# Annotation ids are `a<item id>` (`a<item id>_<n>` for attribute n). Header
# properties carry what EAF cannot: `reindeer:levels` (type, attributes,
# tiers, item order), `reindeer:links`, `reindeer:samples`,
# `reindeer:sample_rate` and `reindeer:dbconfig`. Other EAF readers ignore
# them and see ordinary tiers; import_media() uses them to restore the bundle
# exactly, after checking them against the visible tiers.

.json_prop <- function(x) as.character(jsonlite::toJSON(x, auto_unbox = TRUE, digits = NA, null = "null"))

# Internal: [start, end] ms of every item; ITEMs from their descendants.
.item_times_ms <- function(it, lk, sr, level_of_missing = NULL) {
  start <- end <- rep(NA_real_, nrow(it))
  seg <- it$type == "SEGMENT"
  ev <- it$type == "EVENT"
  start[seg] <- (it$sample_start[seg] - 0.5) / sr * 1000
  end[seg] <- (it$sample_start[seg] + it$sample_dur[seg] + 0.5) / sr * 1000
  start[ev] <- end[ev] <- it$sample_point[ev] / sr * 1000
  idx <- stats::setNames(seq_len(nrow(it)), it$item_id)
  kids <- split(lk$to_id, lk$from_id)
  memo <- new.env(parent = emptyenv())
  rng <- function(id) {
    key <- as.character(id)
    if (!is.null(memo[[key]])) return(memo[[key]])
    i <- idx[[key]]
    out <- if (!is.na(start[i])) c(start[i], end[i]) else {
      k <- kids[[key]]
      r <- if (is.null(k)) matrix(NA_real_, 2L, 0L) else vapply(k, rng, numeric(2))
      if (ncol(r) == 0L || all(is.na(r[1L, ]))) c(NA_real_, NA_real_)
      else c(min(r[1L, ], na.rm = TRUE), max(r[2L, ], na.rm = TRUE))
    }
    memo[[key]] <- out
    out
  }
  for (i in which(it$type == "ITEM")) {
    r <- rng(it$item_id[i])
    start[i] <- r[1L]
    end[i] <- r[2L]
  }
  list(start = start, end = end)
}

# Internal: a bundle's items, labels and links with times in ms.
.read_bundle_items <- function(corpus, session, bundle) {
  bdir <- file.path(corpus@basePath, paste0(session, "_ses"), paste0(bundle, "_bndl"))
  a <- parse_annot_json(.read_annot_text(file.path(bdir, paste0(bundle, "_annot.json"))),
                        corpus@.uuid, session, bundle)
  it <- as.data.frame(a$items)
  lk <- as.data.frame(a$links)
  if (nrow(it) == 0L) .eaf_abort("Bundle {.val {session}/{bundle}} has no annotations.")
  tm <- .item_times_ms(it, lk, a$sample_rate)
  it$start <- tm$start
  it$end <- tm$end
  list(it = it, lab = as.data.frame(a$labels), lk = lk, sr = a$sample_rate,
       annotates = a$annotates)
}

# Internal: write one bundle as EAF.
write_eaf_bundle <- function(corpus, session, bundle, path, author = "reindeer") {
  b <- .read_bundle_items(corpus, session, bundle)
  it <- b$it
  lab <- b$lab
  lk <- b$lk
  sr <- b$sr
  a <- list(annotates = b$annotates)
  # ITEMs without a time-bearing descendant get unaligned time slots.
  untimed <- unique(it$level[is.na(it$start)])
  if (length(untimed) > 0L) {
    cli::cli_inform("Level{?s} {.val {untimed}}: items without a time-bearing descendant are written with unaligned time slots.")
  }

  ann <- list()
  tiers <- list()
  meta <- list()
  for (lv in unique(it$level)) {
    r <- it[it$level == lv, , drop = FALSE]
    r <- r[order(r$seq_idx), , drop = FALSE]
    l <- lab[lab$item_id %in% r$item_id, , drop = FALSE]
    extras <- setdiff(unique(l$name[order(l$label_idx)]), lv)
    # overflow tiers: first tier whose last annotation ends before this one starts
    ord <- order(r$start, r$end, r$seq_idx)
    last_end <- numeric()
    slot <- integer(nrow(r))
    for (i in ord) {
      if (is.na(r$start[i])) {
        slot[i] <- 1L
        next
      }
      k <- which(last_end <= r$start[i])[1L]
      if (is.na(k)) {
        last_end <- c(last_end, r$end[i])
        k <- length(last_end)
      } else {
        last_end[k] <- r$end[i]
      }
      slot[i] <- k
    }
    tn <- function(base, k) if (k == 1L) base else paste0(base, ".", k)
    value <- function(id, nm) {
      v <- l$label[l$item_id == id & l$name == nm]
      if (length(v) == 0L) NA_character_ else v[[1L]]
    }
    prim <- tibble::tibble(
      tier = vapply(slot, function(k) tn(lv, k), ""), ann_id = paste0("a", r$item_id),
      kind = "alignable", start_ms = as.integer(round(r$start)),
      end_ms = as.integer(round(r$end)),
      label = vapply(r$item_id, function(id) { v <- value(id, lv); if (is.na(v)) "" else v }, ""),
      parent_ann = NA_character_)
    prim <- prim[order(match(prim$tier, vapply(seq_len(max(slot)), function(k) tn(lv, k), "")),
                       r$start, r$end, r$seq_idx), ]
    ann[[length(ann) + 1L]] <- prim
    tier_names <- vapply(seq_len(max(slot)), function(k) tn(lv, k), "")
    tiers[[length(tiers) + 1L]] <- tibble::tibble(tier = tier_names, parent = NA_character_, lt = "default-lt")
    for (j in seq_along(extras)) {
      v <- vapply(r$item_id, value, "", nm = extras[[j]])
      keep <- !is.na(v)
      if (!any(keep)) next
      at <- tibble::tibble(
        tier = vapply(slot[keep], function(k) tn(extras[[j]], k), ""),
        ann_id = paste0("a", r$item_id[keep], "_", j), kind = "ref",
        start_ms = NA_integer_, end_ms = NA_integer_, label = v[keep],
        parent_ann = paste0("a", r$item_id[keep]))
      ann[[length(ann) + 1L]] <- at
      used <- unique(slot[keep])
      tiers[[length(tiers) + 1L]] <- tibble::tibble(
        tier = vapply(used, function(k) tn(extras[[j]], k), ""),
        parent = vapply(used, function(k) tn(lv, k), ""), lt = "assoc-lt")
    }
    meta[[length(meta) + 1L]] <- list(
      name = lv, type = r$type[[1L]], attributes = as.list(extras),
      tiers = as.list(tier_names), ids = as.list(r$item_id))
  }
  ann <- do.call(rbind, ann)
  tiers <- do.call(rbind, tiers)
  ann <- ann[order(match(ann$tier, tiers$tier)), , drop = FALSE]

  tmask <- it$type %in% c("SEGMENT", "EVENT")
  first <- ifelse(it$type == "EVENT", it$sample_point, it$sample_start)
  last <- ifelse(it$type == "EVENT", it$sample_point, it$sample_start + it$sample_dur)
  samples <- Map(c, first[tmask], last[tmask])
  names(samples) <- paste0("a", it$item_id[tmask])
  cfg <- load_DBconfig(corpus)
  props <- list(
    "reindeer:sample_rate" = as.character(sr),
    "reindeer:samples" = .json_prop(samples),
    "reindeer:levels" = .json_prop(meta),
    "reindeer:links" = .json_prop(Map(c, lk$from_id, lk$to_id)),
    "reindeer:dbconfig" = .json_prop(list(levelDefinitions = cfg$levelDefinitions,
                                          linkDefinitions = cfg$linkDefinitions)))
  media <- if (nzchar(a$annotates)) a$annotates else NULL
  doc <- .eaf_doc_from_tiers(ann, tiers, props = props, media_url = media, author = author)
  xml2::write_xml(doc, path, options = c("format", "as_xml"))
  invisible(path)
}

# Internal: write_annotations(<corpus>, dir, format = "eaf"): one EAF per bundle.
.write_corpus_annotations <- function(corpus, dir, format, session = NULL, bundle = NULL) {
  if (!dir.exists(dir)) cli::cli_abort("{.arg path} must be an existing directory.")
  format <- tolower(format %||% "")
  if (!format %in% c("eaf", "textgrid")) {
    cli::cli_abort("Writing a whole corpus needs {.code format = \"eaf\"} or {.code \"TextGrid\"}.")
  }
  bl <- list_bundles_from_cache(get_corpus_connection(corpus), corpus@.uuid)
  if (!is.null(session)) bl <- bl[bl$session %in% session, , drop = FALSE]
  if (!is.null(bundle)) bl <- bl[bl$name %in% bundle, , drop = FALSE]
  if (nrow(bl) == 0L) cli::cli_abort("No bundle matches.")
  if (anyDuplicated(bl$name)) {
    cli::cli_abort(c("Bundle names repeat across sessions: {.val {unique(bl$name[duplicated(bl$name)])}}.",
                     "i" = "Select one {.arg session} at a time."))
  }
  vapply(seq_len(nrow(bl)), function(i) {
    if (format == "eaf") {
      f <- file.path(dir, paste0(bl$name[i], ".eaf"))
      write_eaf_bundle(corpus, bl$session[i], bl$name[i], f)
    } else {
      f <- file.path(dir, paste0(bl$name[i], ".TextGrid"))
      write_textgrid_bundle(corpus, bl$session[i], bl$name[i], f)
    }
    f
  }, character(1))
}

# Internal: write a bundle's SEGMENT and EVENT levels as a TextGrid. A
# TextGrid has no hierarchy, so ITEM levels and extra attributes are left out
# (the EAF archive keeps them).
write_textgrid_bundle <- function(corpus, session, bundle, path) {
  b <- .read_bundle_items(corpus, session, bundle)
  it <- b$it[b$it$type %in% c("SEGMENT", "EVENT"), , drop = FALSE]
  skipped <- setdiff(unique(b$it$level), it$level)
  if (nrow(it) == 0L) .eaf_abort("Bundle {.val {session}/{bundle}} has no SEGMENT or EVENT level.")
  if (length(skipped) > 0L) {
    cli::cli_inform("TextGrid has no hierarchy: level{?s} {.val {skipped}} not written.")
  }
  value <- function(id, lv) {
    v <- b$lab$label[b$lab$item_id == id & b$lab$name == lv]
    if (length(v) == 0L) "" else v[[1L]]
  }
  it <- it[order(match(it$level, unique(it$level)), it$start, it$seq_idx), , drop = FALSE]
  df <- tibble::tibble(
    level = it$level, labels = mapply(value, it$item_id, it$level, USE.NAMES = FALSE),
    start = it$start, end = it$end, type = it$type)
  write_textgrid(df, path)
  invisible(path)
}
