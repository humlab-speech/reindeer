# ==============================================================================
# EAF -> emuDB bundle annotation
# ==============================================================================
#
# EAF is read as an archive format (not edited alongside reindeer). Mapping:
#   - alignable tier (top-level, Included_In, Time_Subdivision)  -> SEGMENT level
#                                      (EVENT when every annotation is a point)
#   - ref tier with <= 1 child per parent (Symbolic_Association) -> extra
#                                      attribute of the parent's level
#   - ref tier with several children per parent (Symbolic_Subdivision)
#                                      -> ITEM level, ONE_TO_MANY from the parent
# Time nesting of alignable tiers is implicit (no links); EQL temporal
# operators answer containment.

# Internal: ms -> emuDB sample indices, inverting the convention queries use
# (start = (first - 0.5) / sr, end = (last + 0.5) / sr, point = p / sr).
.first_sample <- function(ms, sample_rate) round(ms * sample_rate / 1000 + 0.5)
.last_sample <- function(ms, sample_rate) round(ms * sample_rate / 1000 - 0.5)
.point_sample <- function(ms, sample_rate) round(ms * sample_rate / 1000)

# Internal: Praat tiers (seconds, from read_textgrid()) in the shape
# .emu_from_tiers() takes. Empty intervals are the gaps between annotations
# and are not imported.
.tiers_from_textgrid <- function(tg) {
  tg <- tg[!(tg$type == "IntervalTier" & !nzchar(tg$label)), , drop = FALSE]
  tibble::tibble(
    tier = tg$tier, type = "alignable", parent = NA_character_,
    annotation_id = paste0("t", seq_len(nrow(tg))),
    parent_annotation = NA_character_, previous_annotation = NA_character_,
    start = tg$start * 1000, end = tg$end * 1000, time_source = "slot",
    label = tg$label, seq = NA_integer_)
}

# Internal: tiers of an annotation file, by extension.
.read_tiers <- function(path) {
  switch(tolower(tools::file_ext(path)),
    eaf = read_eaf(path),
    textgrid = .tiers_from_textgrid(read_textgrid(path)))
}

# Internal: annotation_id -> c(first, last sample) from the header properties
# written by write_eaf(); empty unless they were made at this sample rate.
.eaf_exact_samples <- function(props, sample_rate) {
  if (is.null(props[["reindeer:samples"]]) ||
      !isTRUE(as.numeric(props[["reindeer:sample_rate"]]) == sample_rate)) {
    return(list())
  }
  jsonlite::fromJSON(props[["reindeer:samples"]], simplifyVector = FALSE)
}

# Internal: tier tibble (read_eaf() or .tiers_from_textgrid()) -> list(levels, links, level_defs, link_defs)
.emu_from_tiers <- function(x, sample_rate) {
  exact <- .eaf_exact_samples(attr(x, "properties"), sample_rate)
  if (nrow(x) == 0L) .import_abort("The EAF file holds no annotations.")
  if (!is.null(attr(x, "properties")[["reindeer:levels"]])) {
    built <- .emu_from_reindeer(x, sample_rate, attr(x, "properties"))
    if (!is.null(built)) return(built)
  }
  if (anyNA(x$start) || anyNA(x$end)) {
    .import_abort("{sum(is.na(x$start) | is.na(x$end))} annotation{?s} without a time; cannot import.")
  }
  tiers <- unique(x$tier)
  mixed <- tiers[vapply(tiers, function(t) length(unique(x$type[x$tier == t])) > 1L, logical(1))]
  if (length(mixed) > 0L) {
    .import_abort("Tier{?s} {.val {mixed}} mix alignable and reference annotations.")
  }
  tier_type <- vapply(tiers, function(t) x$type[x$tier == t][[1L]], "")
  tier_parent <- vapply(tiers, function(t) x$parent[x$tier == t][[1L]], NA_character_)
  names(tier_type) <- names(tier_parent) <- tiers
  max_children <- vapply(tiers, function(t) {
    r <- x[x$tier == t, ]
    if (tier_type[[t]] == "ref") max(table(r$parent_annotation)) else NA_integer_
  }, integer(1))
  assoc <- tiers[tier_type == "ref" & !is.na(max_children) & max_children <= 1L]
  level_tiers <- setdiff(tiers, assoc)

  # Items of the level tiers, in time (then sibling) order.
  x$item_id <- NA_integer_
  next_id <- 0L
  for (lv in level_tiers) {
    idx <- which(x$tier == lv)
    idx <- idx[order(x$start[idx], dplyr::coalesce(x$seq[idx], 0L), x$end[idx])]
    x$item_id[idx] <- next_id + seq_along(idx)
    next_id <- next_id + length(idx)
  }

  # Association labels attach to the nearest ancestor annotation on a level tier.
  root <- x$annotation_id
  anc_row <- match(x$parent_annotation, x$annotation_id)
  on_assoc <- x$tier %in% assoc
  root_row <- seq_len(nrow(x))
  for (i in seq_along(assoc)) {
    up <- on_assoc[root_row]
    if (!any(up)) break
    root_row[up] <- anc_row[root_row[up]]
  }
  attr_of <- function(t) { while (t %in% assoc) t <- tier_parent[[t]]; t }
  level_of <- vapply(tiers, attr_of, "")

  levels <- list()
  level_defs <- list()
  for (lv in level_tiers) {
    r <- x[x$tier == lv, ]
    r <- r[order(r$item_id), ]
    ty <- if (tier_type[[lv]] == "ref") "ITEM"
          else if (all(r$start == r$end)) "EVENT" else "SEGMENT"
    extra_tiers <- setdiff(tiers[level_of == lv], lv)
    labels <- lapply(seq_len(nrow(r)), function(k) {
      l <- list(list(name = lv, value = r$label[k]))
      for (et in extra_tiers) {
        hit <- x$label[x$tier == et & x$item_id[root_row] == r$item_id[k]]
        hit <- hit[!is.na(hit)]
        if (length(hit) > 0L) l[[length(l) + 1L]] <- list(name = et, value = hit[[1L]])
      }
      l
    })
    s0 <- .first_sample(r$start, sample_rate)
    dur <- pmax(.last_sample(r$end, sample_rate) - s0, 0)
    if (ty == "SEGMENT") {
      # exact sample positions from the header, where they agree with the ms
      m <- exact[r$annotation_id]
      ok <- !vapply(m, is.null, logical(1))
      ss <- vapply(m[ok], `[[`, 0, 1L)
      es <- vapply(m[ok], `[[`, 0, 2L)
      agree <- abs((ss - 0.5) * 1000 / sample_rate - r$start[ok]) <= 0.5 &
        abs((es + 0.5) * 1000 / sample_rate - r$end[ok]) <= 0.5
      use <- which(ok)[agree]
      s0[use] <- ss[agree]
      dur[use] <- es[agree] - ss[agree]
    }
    items <- lapply(seq_len(nrow(r)), function(k) {
      it <- list(id = r$item_id[k])
      if (ty == "SEGMENT") {
        it$sampleStart <- s0[k]
        it$sampleDur <- dur[k]
      } else if (ty == "EVENT") {
        it$samplePoint <- .point_sample(r$start[k], sample_rate)
      }
      it$labels <- labels[[k]]
      it
    })
    levels[[length(levels) + 1L]] <- list(name = lv, type = ty, items = items)
    level_defs[[length(level_defs) + 1L]] <- list(
      name = lv, type = ty,
      attributes = c(lv, extra_tiers))
  }

  links <- list()
  link_defs <- list()
  for (lv in level_tiers[tier_type[level_tiers] == "ref"]) {
    par_lv <- attr_of(tier_parent[[lv]])
    r <- x[x$tier == lv, ]
    parent_item <- x$item_id[root_row][match(r$parent_annotation, x$annotation_id)]
    for (k in seq_len(nrow(r))) {
      links[[length(links) + 1L]] <- list(fromID = parent_item[k], toID = r$item_id[k])
    }
    link_defs[[length(link_defs) + 1L]] <- list(
      type = "ONE_TO_MANY", superlevelName = par_lv, sublevelName = lv)
  }
  list(levels = levels, links = links, level_defs = level_defs, link_defs = link_defs)
}

# Internal: add the imported levels/attributes/links to a DBconfig list.
.merge_dbconfig_levels <- function(cfg, level_defs, link_defs) {
  have <- vapply(cfg$levelDefinitions, `[[`, "", "name")
  for (d in level_defs) {
    i <- match(d$name, have)
    attrs <- lapply(d$attributes, function(a) list(name = a, type = "STRING"))
    if (is.na(i)) {
      cfg$levelDefinitions[[length(cfg$levelDefinitions) + 1L]] <-
        if (!is.null(d$raw)) d$raw else
          list(name = d$name, type = d$type, attributeDefinitions = attrs)
      have <- c(have, d$name)
    } else {
      old <- cfg$levelDefinitions[[i]]
      if (!identical(old$type, d$type)) {
        .import_abort("Level {.val {d$name}} is {.val {old$type}} in the corpus but {.val {d$type}} in the file.")
      }
      known <- vapply(old$attributeDefinitions, `[[`, "", "name")
      for (a in setdiff(d$attributes, known)) {
        old$attributeDefinitions[[length(old$attributeDefinitions) + 1L]] <- list(name = a, type = "STRING")
      }
      cfg$levelDefinitions[[i]] <- old
    }
  }
  for (l in link_defs) {
    key <- function(z) paste(z$superlevelName, z$sublevelName)
    if (!key(l) %in% vapply(cfg$linkDefinitions, key, "")) {
      cfg$linkDefinitions[[length(cfg$linkDefinitions) + 1L]] <- l
    }
  }
  cfg
}

# Internal: annotate one (new, empty) bundle from an .eaf. JSON first (the
# ground truth), then the cache.
.import_eaf_into_bundle <- function(corpus, session, bundle, built) {
  bundle_dir <- file.path(corpus@basePath, paste0(session, "_ses"), paste0(bundle, "_bndl"))
  annot_file <- file.path(bundle_dir, paste0(bundle, "_annot.json"))
  annot <- jsonlite::read_json(annot_file, simplifyVector = FALSE)
  if (length(annot$levels) > 0L) {
    .import_abort("Bundle {.val {session}/{bundle}} already has annotation levels.")
  }
  cfg <- .merge_dbconfig_levels(load_DBconfig(corpus), built$level_defs, built$link_defs)
  store_DBconfig(corpus, cfg)
  annot$levels <- built$levels
  annot$links <- built$links
  jsonlite::write_json(annot, annot_file, auto_unbox = TRUE, pretty = TRUE, null = "null")
  sync_emuDB_cache(corpus@basePath)
  invisible(TRUE)
}

# Internal: sample rate a bundle's media was imported at.
.bundle_sample_rate <- function(corpus, session, bundle) {
  f <- file.path(corpus@basePath, paste0(session, "_ses"), paste0(bundle, "_bndl"),
                 paste0(bundle, "_annot.json"))
  jsonlite::read_json(f)$sampleRate
}

# Internal: restore a bundle written by write_eaf_bundle() from its header
# properties, checked against the visible tiers. NULL (with a warning) when
# they disagree, so the caller imports the tiers as they are.
.emu_from_reindeer <- function(x, sample_rate, props) {
  bad <- function(why) {
    .eaf_warn("The {.field reindeer:*} properties do not match the tiers ({why}); importing the tiers as they are.")
    NULL
  }
  parse <- function(nm) tryCatch(jsonlite::fromJSON(props[[nm]], simplifyVector = FALSE),
                                 error = function(e) NULL)
  meta <- parse("reindeer:levels")
  links <- parse("reindeer:links")
  dbc <- parse("reindeer:dbconfig")
  if (is.null(meta) || is.null(links) || is.null(dbc)) return(bad("unreadable"))
  if (!isTRUE(as.numeric(props[["reindeer:sample_rate"]]) == sample_rate)) {
    return(bad("sample rate differs"))
  }
  samples <- .eaf_exact_samples(props, sample_rate)
  id_of <- function(ann_id) suppressWarnings(as.integer(sub("^a", "", ann_id)))
  prim <- x[x$type == "alignable", , drop = FALSE]
  refs <- x[x$type == "ref", , drop = FALSE]

  levels <- list()
  level_defs <- list()
  all_ids <- integer()
  for (m in meta) {
    lv <- m$name
    tiers <- as.character(unlist(m$tiers))
    attrs <- as.character(unlist(m$attributes))
    ids <- as.integer(unlist(m$ids))
    r <- prim[prim$tier %in% tiers, , drop = FALSE]
    rid <- id_of(r$annotation_id)
    if (anyNA(rid) || anyDuplicated(rid) || !setequal(rid, ids)) {
      return(bad(paste0("level ", lv, " differs from the recorded items")))
    }
    r <- r[match(ids, rid), , drop = FALSE]
    if (m$type != "ITEM" && (anyNA(r$start) || anyNA(r$end))) {
      return(bad(paste0("level ", lv, " has annotations without a time")))
    }
    extra <- lapply(seq_along(attrs), function(j) {
      at <- c(attrs[[j]], if (length(tiers) > 1L) paste0(attrs[[j]], ".", seq_along(tiers)[-1L]))
      e <- refs[refs$tier %in% at, , drop = FALSE]
      stats::setNames(e$label, id_of(e$parent_annotation))
    })
    labels <- lapply(seq_along(ids), function(k) {
      l <- list(list(name = lv, value = r$label[k]))
      for (j in seq_along(attrs)) {
        v <- extra[[j]][as.character(ids[k])]
        if (!is.na(v)) l[[length(l) + 1L]] <- list(name = attrs[[j]], value = unname(v))
      }
      l
    })
    items <- lapply(seq_along(ids), function(k) {
      it <- list(id = ids[k])
      sm <- samples[[paste0("a", ids[k])]]
      if (m$type == "SEGMENT") {
        s0 <- .first_sample(r$start[k], sample_rate)
        e0 <- .last_sample(r$end[k], sample_rate)
        if (!is.null(sm) && abs((sm[[1L]] - 0.5) * 1000 / sample_rate - r$start[k]) <= 0.5 &&
            abs((sm[[2L]] + 0.5) * 1000 / sample_rate - r$end[k]) <= 0.5) {
          s0 <- sm[[1L]]
          e0 <- sm[[2L]]
        }
        it$sampleStart <- s0
        it$sampleDur <- max(e0 - s0, 0)
      } else if (m$type == "EVENT") {
        p <- .point_sample(r$start[k], sample_rate)
        if (!is.null(sm) && abs(sm[[1L]] * 1000 / sample_rate - r$start[k]) <= 0.5) p <- sm[[1L]]
        it$samplePoint <- p
      }
      it$labels <- labels[[k]]
      it
    })
    levels[[length(levels) + 1L]] <- list(name = lv, type = m$type, items = items)
    raw <- Filter(function(d) identical(d$name, lv), dbc$levelDefinitions)
    level_defs[[length(level_defs) + 1L]] <- list(
      name = lv, type = m$type, attributes = c(lv, attrs),
      raw = if (length(raw) > 0L) raw[[1L]])
    all_ids <- c(all_ids, ids)
  }
  lk <- lapply(links, function(l) list(fromID = as.integer(l[[1L]]), toID = as.integer(l[[2L]])))
  ends <- unlist(lapply(lk, unlist))
  if (anyDuplicated(all_ids) || !all(ends %in% all_ids)) return(bad("links reference unknown items"))
  names_in <- vapply(meta, `[[`, "", "name")
  link_defs <- Filter(function(d) d$superlevelName %in% names_in && d$sublevelName %in% names_in,
                      dbc$linkDefinitions)
  list(levels = levels, links = lk, level_defs = level_defs, link_defs = link_defs)
}

# Internal: audio file an annotation file refers to (NA when not found).
.annotation_media <- function(path, tiers) {
  dir <- dirname(path)
  m <- attr(tiers, "media")
  cand <- if (identical(tolower(tools::file_ext(path)), "eaf")) {
    c(m$relative, sub("^file://", "", m$url))
  } else {
    file.path(dir, paste0(tools::file_path_sans_ext(basename(path)), ".wav"))
  }
  cand <- cand[!is.na(cand) & nzchar(cand)]
  cand <- ifelse(grepl("^(/|[A-Za-z]:[/\\\\])", cand), cand, file.path(dir, cand))
  hit <- cand[file.exists(cand)]
  if (length(hit) > 0L) hit[[1L]] else NA_character_
}

# Internal: does the bundle's _annot.json already hold levels?
.bundle_has_levels <- function(corpus, session, bundle) {
  f <- file.path(corpus@basePath, paste0(session, "_ses"), paste0(bundle, "_bndl"),
                 paste0(bundle, "_annot.json"))
  length(jsonlite::read_json(f)$levels) > 0L
}
