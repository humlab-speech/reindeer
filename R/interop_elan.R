# ==============================================================================
# ELAN .eaf round-trip
# ==============================================================================
#
# ELAN's Annotation Format (.eaf) is an XML file with a TIME_ORDER section
# enumerating time slots (ms granularity) and TIER sections referencing those
# slots by ID. We write a minimal EAF 3.0 document.
#
# Hierarchy is encoded via TIER@PARENT_REF + LINGUISTIC_TYPE_REF. Callers pass
# it as `parents` (child level -> parent level); child tiers use the
# Included_In constraint (children lie inside a parent, gaps allowed).
# Without `parents`, tiers are flat under one default linguistic type.

# Internal: ISO 8601 timestamp for the EAF DATE attribute.
.eaf_now <- function() {
  sub("([+-][0-9]{2})([0-9]{2})$", "\\1:\\2",
      format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"))
}

# Internal: one tier's annotations as a tibble (vectorised over the nodeset).
.eaf_tier_frame <- function(tier, ms_lookup, interp_lookup) {
  tier_id <- xml2::xml_attr(tier, "TIER_ID")
  parent_ref <- xml2::xml_attr(tier, "PARENT_REF")
  ling_type <- xml2::xml_attr(tier, "LINGUISTIC_TYPE_REF")
  frame <- function(nodes, type) {
    n <- length(nodes)
    ref <- type == "ref"
    tibble::tibble(
      tier = rep(tier_id, n),
      parent = rep(parent_ref, n),
      linguistic_type = rep(ling_type, n),
      type = rep(type, n),
      annotation_id = xml2::xml_attr(nodes, "ANNOTATION_ID"),
      parent_annotation = if (ref) xml2::xml_attr(nodes, "ANNOTATION_REF")
                          else rep(NA_character_, n),
      previous_annotation = if (ref) xml2::xml_attr(nodes, "PREVIOUS_ANNOTATION")
                            else rep(NA_character_, n),
      start = if (ref) rep(NA_real_, n)
              else unname(ms_lookup[xml2::xml_attr(nodes, "TIME_SLOT_REF1")]),
      end = if (ref) rep(NA_real_, n)
            else unname(ms_lookup[xml2::xml_attr(nodes, "TIME_SLOT_REF2")]),
      time_source = if (ref) rep("parent", n) else
        unname(ifelse(interp_lookup[xml2::xml_attr(nodes, "TIME_SLOT_REF1")] |
                        interp_lookup[xml2::xml_attr(nodes, "TIME_SLOT_REF2")],
                      "interpolated", "slot")),
      label = xml2::xml_text(xml2::xml_find_first(nodes, "ANNOTATION_VALUE"))
    )
  }
  rbind(frame(xml2::xml_find_all(tier, ".//ALIGNABLE_ANNOTATION"), "alignable"),
        frame(xml2::xml_find_all(tier, ".//REF_ANNOTATION"), "ref"))
}

# Internal: read all annotation rows from an .eaf into a flat tibble.
# REF_ANNOTATIONs (symbolic tiers) carry no time of their own; they inherit
# the interval of the annotation they reference, followed along ref chains.
.parse_eaf_xml <- function(doc) {
  slots <- xml2::xml_find_all(doc, "//TIME_SLOT")
  ms <- suppressWarnings(as.numeric(xml2::xml_attr(slots, "TIME_VALUE")))
  slot_ids <- xml2::xml_attr(slots, "TIME_SLOT_ID")
  # Slots without TIME_VALUE are unaligned; like ELAN, place them evenly
  # between the neighbouring aligned slots in TIME_ORDER.
  known <- !is.na(ms)
  if (sum(known) >= 2L && !all(known)) {
    ms <- stats::approx(which(known), ms[known], seq_along(ms), rule = 1)$y
  }
  ms_lookup <- stats::setNames(ms, slot_ids)
  interp_lookup <- stats::setNames(!known & !is.na(ms), slot_ids)

  tiers <- xml2::xml_find_all(doc, "//TIER")
  frames <- lapply(tiers, .eaf_tier_frame, ms_lookup = ms_lookup,
                   interp_lookup = interp_lookup)
  empty <- tibble::tibble(
    tier = character(), parent = character(), linguistic_type = character(),
    type = character(), annotation_id = character(),
    parent_annotation = character(), previous_annotation = character(),
    start = numeric(), end = numeric(), time_source = character(),
    label = character())
  out <- do.call(rbind, c(list(empty), frames))

  is_ref <- out$type == "ref"
  for (i in seq_along(tiers)) {  # a ref chain is at most one hop per tier
    if (!any(is_ref)) break
    src <- match(out$parent_annotation[is_ref], out$annotation_id)
    out$start[is_ref] <- out$start[src]
    out$end[is_ref] <- out$end[src]
    out$time_source[is_ref] <- unname(ifelse(out$time_source[src] == "interpolated",
                                             "interpolated", "parent"))
  }

  # Position among siblings of a symbolic subdivision, from the
  # PREVIOUS_ANNOTATION chain (document order is not guaranteed to follow it).
  out$seq <- NA_integer_
  out$seq[is_ref & is.na(out$previous_annotation)] <- 1L
  for (i in seq_len(sum(is_ref))) {
    todo <- is_ref & is.na(out$seq)
    if (!any(todo)) break
    out$seq[todo] <- out$seq[match(out$previous_annotation[todo],
                                   out$annotation_id)] + 1L
  }
  n_interp <- sum(out$time_source == "interpolated")
  if (n_interp > 0L) {
    .eaf_warn("{n_interp} annotation{?s} on unaligned time slots; times interpolated (see {.field time_source}).")
  }

  props <- xml2::xml_find_all(doc, "//HEADER/PROPERTY")
  attr(out, "properties") <- stats::setNames(
    as.list(xml2::xml_text(props)), xml2::xml_attr(props, "NAME"))
  md <- xml2::xml_find_first(doc, "//HEADER/MEDIA_DESCRIPTOR")
  attr(out, "media") <- list(relative = xml2::xml_attr(md, "RELATIVE_MEDIA_URL"),
                             url = xml2::xml_attr(md, "MEDIA_URL"))
  n_na <- sum(is.na(out$start) | is.na(out$end))
  if (n_na > 0L) {
    .eaf_warn(c(
      "{n_na} annotation{?s} without a resolvable time; start/end are {.val NA}.",
      "i" = "A time slot lacks {.field TIME_VALUE} or an {.field ANNOTATION_REF} is dangling."))
  }
  out
}

#' Read an ELAN .eaf file into a tibble
#'
#' Returns a flat tibble with one row per annotation plus the tier metadata
#' (tier name, parent, linguistic type). `REF_ANNOTATION`s (symbolic tiers)
#' have no time of their own and take the interval of the annotation they
#' reference (`type == "ref"`).
#'
#' @param path Path to a `.eaf` file.
#' @return A tibble with columns `tier`, `parent`, `linguistic_type`, `type`,
#'   `annotation_id`, `parent_annotation`, `previous_annotation`, `start`,
#'   `end`, `time_source` (`"slot"`, `"parent"` or `"interpolated"`), `label`
#'   and `seq` (position among siblings of a symbolic tier, else `NA`).
#'   Unaligned time slots are placed evenly between their aligned neighbours,
#'   as ELAN does; such rows are flagged `"interpolated"` with a warning.
#' @examplesIf interactive()
#' eaf <- read_eaf("elan/example.eaf")
#' @noRd
read_eaf <- function(path) {
    if (!file.exists(path)) {
    cli::cli_abort("File not found: {.path {path}}")
  }
  doc <- xml2::read_xml(path)
  .parse_eaf_xml(doc)
}

# Internal: parents before children (EAF wants PARENT_REF to exist already).
.eaf_order_levels <- function(levels, parents) {
  if (length(parents) == 0L) return(levels)
  depth <- vapply(levels, function(l) {
    d <- 0L
    while (l %in% names(parents) && d <= length(parents)) {
      l <- parents[[l]]
      d <- d + 1L
    }
    d
  }, integer(1))
  levels[order(depth)]
}

# Internal: child -> nearest ancestor level that is itself being written,
# from the DBconfig links. A level with several parents takes the first in
# config order. Returns a named character vector (possibly empty).
.eaf_derive_parents <- function(db_path, levels) {
  links <- load_DBconfig(db_path)$linkDefinitions
  if (length(links) == 0L) return(character())
  sup <- vapply(links, `[[`, character(1), "superlevelName")
  sub <- vapply(links, `[[`, character(1), "sublevelName")
  out <- character()
  for (lvl in levels) {
    frontier <- sup[sub == lvl]
    seen <- character()
    while (length(frontier) > 0L) {
      hit <- intersect(frontier, setdiff(levels, lvl))
      if (length(hit) > 0L) {
        out[[lvl]] <- hit[[1L]]
        break
      }
      seen <- c(seen, frontier)
      frontier <- setdiff(unique(unlist(lapply(frontier, function(f) sup[sub == f]))), seen)
    }
  }
  out
}

# Internal: drop derived parents whose children are not contained in them
# (many-to-many links); those tiers are written flat, with a warning.
.eaf_prune_parents <- function(df, parents) {
  bad <- character()
  for (child in names(parents)) {
    p <- df[df$level == parents[[child]], , drop = FALSE]
    r <- df[df$level == child, , drop = FALSE]
    inside <- vapply(seq_len(nrow(r)), function(i) {
      any(p$.start_ms <= r$.start_ms[i] & p$.end_ms >= r$.end_ms[i])
    }, logical(1))
    if (!all(inside)) bad <- c(bad, child)
  }
  if (length(bad) > 0L) {
    .eaf_warn(c(
      "Tier{?s} {.val {bad}} not nested in {?its/their} parent; written without {.field PARENT_REF}.",
      "i" = "Pass {.arg parents} to choose the hierarchy explicitly."))
  }
  parents[setdiff(names(parents), bad)]
}

# Internal: refuse to write an EAF that ELAN would reject or misread.
.eaf_check_tiers <- function(df, parents) {
  levels <- unique(df$level)
  if (length(parents) > 0L) {
    bad <- setdiff(c(names(parents), unname(parents)), levels)
    if (length(bad) > 0L) {
      .eaf_abort("{.arg parents} names level{?s} not written: {.val {bad}}.")
    }
  }
  for (lvl in levels) {
    r <- df[df$level == lvl, , drop = FALSE]
    o <- order(r$.start_ms, r$.end_ms)
    s <- r$.start_ms[o]
    e <- r$.end_ms[o]
    n <- sum(s[-1L] < e[-length(e)])
    if (n > 0L) {
      .eaf_abort(c(
        "Tier {.val {lvl}} has {n} overlapping annotation{?s}; EAF tiers cannot overlap.",
        "i" = "A level with several attributes puts them on one tier; filter {.field attribute} first.",
        "i" = "{.code write_annotations(<corpus>, dir, format = \"eaf\")} handles overlapping ITEM levels and extra attributes."))
    }
  }
  for (child in names(parents)) {
    p <- df[df$level == parents[[child]], , drop = FALSE]
    r <- df[df$level == child, , drop = FALSE]
    inside <- vapply(seq_len(nrow(r)), function(i) {
      any(p$.start_ms <= r$.start_ms[i] & p$.end_ms >= r$.end_ms[i])
    }, logical(1))
    if (!all(inside)) {
      .eaf_abort("{sum(!inside)} {.val {child}} annotation{?s} not inside any {.val {parents[[child]]}} annotation.")
    }
  }
  invisible(NULL)
}

# Internal: identical rows (same level, times, label, items) carry no extra
# information; many-to-many query results repeat them.
.eaf_dedupe <- function(df) {
  keys <- intersect(c("level", "attribute", "start", "end", "labels",
                      "start_item_id", "end_item_id"), names(df))
  df[!duplicated(df[, keys, drop = FALSE]), , drop = FALSE]
}

# Internal: header properties carrying sample positions. `reindeer:samples` is
# a JSON object annotation_id -> [first sample, last sample] for SEGMENT rows;
# ids are assigned in document order, as in .build_eaf_doc().
.eaf_sample_props <- function(df) {
  need <- c("sample_start", "sample_end", "sample_rate", "type")
  if (!all(need %in% names(df)) || nrow(df) == 0L) return(list())
  sr <- unique(df$sample_rate[!is.na(df$sample_rate)])
  ok <- df$type == "SEGMENT" & !is.na(df$sample_start) & !is.na(df$sample_end)
  if (length(sr) != 1L || !any(ok)) return(list())
  m <- Map(c, df$sample_start[ok], df$sample_end[ok])
  names(m) <- paste0("a", which(ok))
  list("reindeer:sample_rate" = as.character(sr),
       "reindeer:samples" = as.character(jsonlite::toJSON(m, auto_unbox = FALSE, digits = NA)))
}

# Internal: EAF 3.0 document from a tier specification.
#   ann:   one row per annotation, in document order: tier, ann_id,
#          kind ("alignable" | "ref"), start_ms, end_ms (integer ms),
#          label, parent_ann (ref only)
#   tiers: tier, parent (tier name or NA), lt (linguistic type id)
#   props: named list of header PROPERTY values
# One pair of TIME_SLOTs per alignable annotation: EAF forbids sharing a slot
# between annotations that don't depend on each other. Slots are listed in
# time order (ties keep document order); equal TIME_VALUEs are legal.
.eaf_doc_from_tiers <- function(ann, tiers, props = list(), media_url = NULL,
                                author = "reindeer") {
  al <- ann$kind == "alignable"
  vals <- c(rbind(ann$start_ms[al], ann$end_ms[al]))
  ord <- order(vals, seq_along(vals))
  rank <- integer(length(vals))
  rank[ord] <- seq_along(vals)
  ref1 <- ref2 <- rep(NA_integer_, nrow(ann))
  ref1[al] <- rank[seq(1L, length(rank), by = 2L)]
  ref2[al] <- rank[seq(2L, length(rank), by = 2L)]

  doc <- xml2::xml_new_root(
    "ANNOTATION_DOCUMENT",
    AUTHOR = author,
    DATE = .eaf_now(),
    FORMAT = "3.0",
    VERSION = "3.0",
    "xmlns:xsi" = "http://www.w3.org/2001/XMLSchema-instance",
    "xsi:noNamespaceSchemaLocation" = "http://www.mpi.nl/tools/elan/EAFv3.0.xsd"
  )

  header <- xml2::xml_add_child(doc, "HEADER", TIME_UNITS = "milliseconds")
  if (!is.null(media_url) && nzchar(media_url)) {
    md <- xml2::xml_add_child(header, "MEDIA_DESCRIPTOR",
                              MEDIA_URL = media_url,
                              MIME_TYPE = "audio/x-wav")
    if (!grepl("^([a-z]+:|/)", media_url)) {
      xml2::xml_set_attr(md, "RELATIVE_MEDIA_URL", media_url)
    }
  }
  for (nm in names(props)) {
    xml2::xml_add_child(header, "PROPERTY", props[[nm]], NAME = nm)
  }

  time_order <- xml2::xml_add_child(doc, "TIME_ORDER")
  for (i in seq_along(ord)) {
    slot <- xml2::xml_add_child(time_order, "TIME_SLOT", TIME_SLOT_ID = paste0("ts", i))
    # no TIME_VALUE: an unaligned slot (annotation without a time)
    if (!is.na(vals[ord[i]])) xml2::xml_set_attr(slot, "TIME_VALUE", as.character(vals[ord[i]]))
  }

  for (t in seq_len(nrow(tiers))) {
    tier <- xml2::xml_add_child(
      doc, "TIER",
      LINGUISTIC_TYPE_REF = tiers$lt[t],
      TIER_ID = tiers$tier[t]
    )
    if (!is.na(tiers$parent[t])) xml2::xml_set_attr(tier, "PARENT_REF", tiers$parent[t])
    for (k in which(ann$tier == tiers$tier[t])) {
      node <- xml2::xml_add_child(tier, "ANNOTATION")
      body <- if (al[k]) {
        xml2::xml_add_child(
          node, "ALIGNABLE_ANNOTATION",
          ANNOTATION_ID = ann$ann_id[k],
          TIME_SLOT_REF1 = paste0("ts", ref1[k]),
          TIME_SLOT_REF2 = paste0("ts", ref2[k]))
      } else {
        xml2::xml_add_child(
          node, "REF_ANNOTATION",
          ANNOTATION_ID = ann$ann_id[k],
          ANNOTATION_REF = ann$parent_ann[k])
      }
      xml2::xml_add_child(body, "ANNOTATION_VALUE", ann$label[k])
    }
  }

  lts <- list(
    "default-lt" = list(TIME_ALIGNABLE = "true"),
    "included-lt" = list(TIME_ALIGNABLE = "true", CONSTRAINTS = "Included_In"),
    "assoc-lt" = list(TIME_ALIGNABLE = "false", CONSTRAINTS = "Symbolic_Association"))
  for (id in unique(c("default-lt", tiers$lt))) {
    node <- xml2::xml_add_child(doc, "LINGUISTIC_TYPE", LINGUISTIC_TYPE_ID = id)
    for (nm in names(lts[[id]])) xml2::xml_set_attr(node, nm, lts[[id]][[nm]])
    xml2::xml_set_attr(node, "GRAPHIC_REFERENCES", "false")
  }
  xml2::xml_add_child(doc, "LOCALE", LANGUAGE_CODE = "und")
  # ELAN writes all four predefined constraints into every document.
  for (cn in list(
    c("Time_Subdivision", "Time subdivision of parent annotation's time interval, no time gaps allowed within this interval"),
    c("Symbolic_Subdivision", "Symbolic subdivision of a parent annotation. Annotations refering to the same parent are ordered"),
    c("Symbolic_Association", "1-1 association with a parent annotation"),
    c("Included_In", "Time alignable annotations within the parent annotation's time interval, gaps are allowed"))) {
    xml2::xml_add_child(doc, "CONSTRAINT", DESCRIPTION = cn[2], STEREOTYPE = cn[1])
  }
  doc
}

# Internal: write a minimal EAF 3.0 document from a long-form tibble.
.build_eaf_doc <- function(seg, levels, media_url, author, parents = NULL,
                           derived = FALSE) {
  df <- .eaf_dedupe(tibble::as_tibble(seg))
  if (is.null(levels)) levels <- unique(df$level)
  df <- df[df$level %in% levels, , drop = FALSE]
  levels <- .eaf_order_levels(levels, parents)
  df <- df[order(match(df$level, levels)), , drop = FALSE]

  # Times in EAF are integer milliseconds. segment_list start/end are
  # already ms by convention; cast and round defensively.
  df$.start_ms <- as.integer(round(df$start))
  df$.end_ms   <- as.integer(round(df$end))
  err <- c(abs(df$start - df$.start_ms), abs(df$end - df$.end_ms))
  n_collapsed <- sum(df$end > df$start & df$.end_ms <= df$.start_ms)
  if (n_collapsed > 0L) {
    .eaf_warn(c(
      "{n_collapsed} annotation{?s} shorter than 1 ms collapsed to zero length (EAF stores integer milliseconds).",
      "i" = "Use {.val .TextGrid} to keep sub-millisecond precision."))
  } else if (any(err > 1e-6, na.rm = TRUE)) {
    cli::cli_inform(c(
      "EAF stores integer milliseconds; boundaries rounded (max error {signif(max(err, na.rm = TRUE), 3)} ms)."),
      .frequency = "once", .frequency_id = "reindeer_eaf_rounding")
  }

  if (derived) parents <- .eaf_prune_parents(df, parents)
  .eaf_check_tiers(df, parents)

  ann <- tibble::tibble(
    tier = df$level, ann_id = paste0("a", seq_len(nrow(df))), kind = "alignable",
    start_ms = df$.start_ms, end_ms = df$.end_ms,
    label = as.character(df$labels), parent_ann = NA_character_)
  par <- if (length(parents) == 0L) rep(NA_character_, length(levels)) else unname(parents[levels])
  tiers <- tibble::tibble(
    tier = levels, parent = par,
    lt = ifelse(is.na(par), "default-lt", "included-lt"))
  # exact sample positions of SEGMENT rows, so an archive round trip is lossless
  .eaf_doc_from_tiers(ann, tiers, props = .eaf_sample_props(df),
                      media_url = media_url, author = author)
}

#' Write a segment_list as an ELAN .eaf file
#'
#' Writes a minimal EAF 3.0 document derived from a
#' `segment_list` (or compatible tibble). Each requested level becomes a
#' `<TIER>`; all annotations are `ALIGNABLE_ANNOTATION` referring to
#' a pair of `<TIME_SLOT>`s of its own (EAF forbids sharing slots between
#' independent annotations).
#'
#' An EAF file describes one recording: a `seg` spanning several bundles is
#' an error, as is an overlap within a tier. Tiers are flat unless `parents`
#' names a hierarchy.
#'
#' @param seg A `segment_list` or compatible tibble.
#' @param path Output file path.
#' @param levels Optional character vector of levels to include. Default:
#'   all levels present in `seg`.
#' @param parents Named character vector mapping a child level to its parent
#'   level, e.g. `c(Phonetic = "Word")`. Written as `PARENT_REF` with the
#'   `Included_In` constraint; each child must lie inside a parent.
#'   Default `NULL`: for a `segment_list`, take the hierarchy from the
#'   corpus' `_DBconfig.json` links (nearest written ancestor; children not
#'   nested in it are written flat, with a warning). `character()` forces
#'   flat tiers.
#' @param media_url Optional URL or relative path written into the EAF
#'   media descriptor.
#' @param author Author string written into the EAF root element.
#' @return The file path, invisibly.
#' @examplesIf interactive()
#' segs <- query(corp, "Phonetic == V") |> collect()
#' write_eaf(segs, "phonetic.eaf", media_url = "audio/clip.wav")
#' @noRd
write_eaf <- function(seg, path, levels = NULL,
                       media_url = NULL, author = "reindeer", parents = NULL) {
    if (!is.data.frame(seg)) {
    cli::cli_abort("{.arg seg} must be a data.frame")
  }
  required <- c("start", "end", "labels", "level")
  missing <- setdiff(required, names(seg))
  if (length(missing) > 0L) {
    cli::cli_abort("{.arg seg} missing column{?s}: {.val {missing}}")
  }
  keys <- intersect(c("session", "bundle"), names(seg))
  n_bundles <- nrow(unique(as.data.frame(seg)[, keys, drop = FALSE]))
  if (length(keys) > 0L && n_bundles > 1L) {
    .eaf_abort(c(
      "{.arg seg} spans {n_bundles} bundles; one EAF file holds one recording.",
      "i" = "Write each bundle to its own file, or pass a directory to {.fn write_annotations}."))
  }
  derived <- is.null(parents) && S7::S7_inherits(seg, segment_list) &&
    length(seg@db_path) == 1L && dir.exists(seg@db_path)
  if (derived) {
    lv <- unique(seg$level)
    parents <- .eaf_derive_parents(seg@db_path, if (is.null(levels)) lv else intersect(levels, lv))
  }
  doc <- .build_eaf_doc(seg, levels = levels, media_url = media_url,
                        author = author, parents = parents, derived = derived)
  xml2::write_xml(doc, path, options = c("format", "as_xml"))
  invisible(path)
}
