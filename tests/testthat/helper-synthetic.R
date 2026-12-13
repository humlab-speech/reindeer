# A synthetic emuDB that exercises what `ae` lacks. Built at test time from a
# fixed seed (no emuR needed to build it, emuR is only the oracle for parity):
#
#   Utt > Phrase > Word > Syl > Seg ~ Phon   (Seg ~ Phon is MANY_TO_MANY)
#   Syl > Tone (EVENT, only some syllables)
#   Utt > Foot > Syl                          (Syl has two parents)
#
# 3 sessions, 4 bundles, two sample rates, repeated and empty labels, a
# bundle with no events, a bundle with one word. Used by the parity test and
# by tools/make-eql-golden.R, which sources this file.

syn_levels <- list(
  list(name = "Utt",    type = "ITEM",    attrs = "Utt"),
  list(name = "Phrase", type = "ITEM",    attrs = "Phrase"),
  list(name = "Foot",   type = "ITEM",    attrs = "Foot"),
  list(name = "Word",   type = "ITEM",    attrs = c("Word", "Cat", "Text")),
  list(name = "Syl",    type = "ITEM",    attrs = "Syl"),
  list(name = "Seg",    type = "ITEM",    attrs = "Seg"),
  list(name = "Phon",   type = "SEGMENT", attrs = "Phon"),
  list(name = "Tone",   type = "EVENT",   attrs = "Tone")
)
syn_links <- list(
  c("ONE_TO_MANY", "Utt", "Phrase"), c("ONE_TO_MANY", "Phrase", "Word"),
  c("ONE_TO_MANY", "Word", "Syl"), c("ONE_TO_MANY", "Syl", "Seg"),
  c("MANY_TO_MANY", "Seg", "Phon"), c("ONE_TO_MANY", "Syl", "Tone"),
  c("ONE_TO_MANY", "Utt", "Foot"), c("ONE_TO_MANY", "Foot", "Syl")
)

.syn_write_wav <- function(path, n, rate) {
  con <- file(path, "wb"); on.exit(close(con))
  writeChar("RIFF", con, 4, eos = NULL); writeBin(as.integer(36L + 2L * n), con, 4)
  writeChar("WAVEfmt ", con, 8, eos = NULL); writeBin(16L, con, 4)
  writeBin(1L, con, 2); writeBin(1L, con, 2); writeBin(as.integer(rate), con, 4)
  writeBin(as.integer(rate * 2L), con, 4); writeBin(2L, con, 2); writeBin(16L, con, 2)
  writeChar("data", con, 4, eos = NULL); writeBin(as.integer(2L * n), con, 4)
  writeBin(integer(n), con, 2)
}

# One bundle's annot.json content. `spec` = list(words = list(list(cat, text,
# syl = list(list(segs = chr vector)))), tone = logical per syllable).
.syn_annot <- function(name, rate, spec, rng) {
  id <- 0L
  nid <- function() { id <<- id + 1L; id }
  lab <- function(n, v) list(list(name = n, value = v))
  items <- list(); links <- list()
  add <- function(level, it) items[[level]] <<- c(items[[level]], list(it))
  link <- function(a, b) links[[length(links) + 1L]] <<- list(fromID = a, toID = b)

  utt <- nid(); add("Utt", list(id = utt, labels = lab("Utt", "")))
  # phrases: words split in two phrases when there are >= 3 words
  nw <- length(spec$words)
  phrase_of <- if (nw >= 3) seq_len(nw) > nw %/% 2 else rep(FALSE, nw)
  ph_ids <- c()
  for (k in unique(phrase_of)) {
    p <- nid(); ph_ids[as.character(k)] <- p
    add("Phrase", list(id = p, labels = lab("Phrase", if (k) "IP" else "ip"))); link(utt, p)
  }
  foot_id <- NULL; syl_count <- 0L
  pos <- 1000L; seg_phon <- list()
  for (w in seq_len(nw)) {
    sw <- spec$words[[w]]; wid <- nid()
    add("Word", list(id = wid, labels = list(
      list(name = "Word", value = sw$word), list(name = "Cat", value = sw$cat),
      list(name = "Text", value = sw$text))))
    link(ph_ids[[as.character(phrase_of[w])]], wid)
    for (sy in sw$syl) {
      sid <- nid(); syl_count <- syl_count + 1L
      add("Syl", list(id = sid, labels = lab("Syl", sy$stress))); link(wid, sid)
      if (is.null(foot_id) || syl_count %% 3L == 1L) {
        foot_id <- nid(); add("Foot", list(id = foot_id, labels = lab("Foot", "F"))); link(utt, foot_id)
      }
      link(foot_id, sid)
      if (isTRUE(sy$tone)) {
        tid <- nid(); add("Tone", list(id = tid, samplePoint = pos + 200L, labels = lab("Tone", sy$tone_label)))
        link(sid, tid)
      }
      prev_phon <- NULL
      for (sg in sy$segs) {
        gid <- nid(); add("Seg", list(id = gid, labels = lab("Seg", sg$seg))); link(sid, gid)
        # each Seg gets its own Phon, except `shared` (links to the previous Phon too)
        if (isTRUE(sg$shared) && !is.null(prev_phon)) {
          link(gid, prev_phon)
        } else {
          dur <- sg$dur
          pid <- nid()
          add("Phon", list(id = pid, sampleStart = pos, sampleDur = dur,
                           labels = lab("Phon", sg$phon)))
          pos <- pos + dur + sg$gap
          link(gid, pid); prev_phon <- pid
          if (isTRUE(sg$split)) {   # one Seg -> two Phons
            pid2 <- nid()
            add("Phon", list(id = pid2, sampleStart = pos, sampleDur = dur,
                             labels = lab("Phon", paste0(sg$phon, "h"))))
            pos <- pos + dur + sg$gap
            link(gid, pid2); prev_phon <- pid2
          }
        }
      }
    }
  }
  levels <- lapply(syn_levels, function(l) list(name = l$name, type = l$type, items = items[[l$name]] %||% list()))
  list(annot = list(name = name, annotates = paste0(name, ".wav"), sampleRate = as.integer(rate),
                    levels = levels, links = links), n_samples = pos + 4000L)
}

`%||%` <- function(a, b) if (is.null(a)) b else a

# Random but reproducible content for one bundle.
.syn_spec <- function(n_words, tones = TRUE, seed) {
  old <- if (exists(".Random.seed", globalenv())) get(".Random.seed", globalenv())
  on.exit(if (!is.null(old)) assign(".Random.seed", old, globalenv()), add = TRUE)
  set.seed(seed)
  segs <- c("p", "t", "k", "a", "i", "s", "n", "t", "a")   # repeated labels on purpose
  words <- lapply(seq_len(n_words), function(i) {
    syl <- lapply(seq_len(sample(1:3, 1)), function(j) {
      ns <- sample(1:4, 1)
      list(stress = sample(c("S", "W"), 1), tone = tones && runif(1) < .5,
           tone_label = sample(c("H*", "L*", "H*"), 1),
           segs = lapply(seq_len(ns), function(k) {
             s <- sample(segs, 1)
             list(seg = s, phon = if (runif(1) < .1) "" else s,   # some unlabelled Phon
                  dur = sample(300:900, 1), gap = sample(c(0, 0, 50), 1),
                  shared = k > 1 && runif(1) < .15, split = runif(1) < .1)
           }))
    })
    list(word = sample(c("C", "F", "C"), 1), cat = sample(c("N", "V", "P"), 1),
         text = sample(c("the", "cat", "sat", "a", "mat", "the"), 1), syl = syl)
  })
  list(words = words)
}

#' Build the synthetic corpus under `dir`; returns the `syn_emuDB` path.
make_synthetic_emudb <- function(dir) {
  db <- file.path(dir, "syn_emuDB")
  dir.create(db, recursive = TRUE, showWarnings = FALSE)
  lvl_def <- lapply(syn_levels, function(l) list(
    name = l$name, type = l$type,
    attributeDefinitions = lapply(l$attrs, function(a) list(name = a, type = "STRING"))))
  cfg <- list(name = "syn", UUID = "5f0c0a4e-6f2a-4f43-9d2e-0a1b2c3d4e5f",
              mediafileExtension = "wav", ssffTrackDefinitions = list(),
              levelDefinitions = lvl_def,
              linkDefinitions = lapply(syn_links, function(l)
                list(type = l[1], superlevelName = l[2], sublevelName = l[3])),
              EMUwebAppConfig = list(perspectives = list(list(
                name = "default", signalCanvases = list(order = list("OSCI", "SPEC"), assign = list(), contourLims = list()),
                levelCanvases = list(order = list("Phon", "Tone")), twoDimCanvases = list(order = list()))),
                restrictions = list(showPerspectivesSidebar = TRUE),
                activeButtons = list(saveBundle = TRUE, showHierarchy = TRUE)))
  jsonlite::write_json(cfg, file.path(db, "syn_DBconfig.json"), auto_unbox = TRUE, pretty = TRUE)
  bundles <- list(
    list(ses = "s1", bndl = "b1", rate = 16000, spec = .syn_spec(5, TRUE, 11)),
    list(ses = "s1", bndl = "b2", rate = 16000, spec = .syn_spec(3, FALSE, 12)),  # no events
    list(ses = "s2", bndl = "b3", rate = 20000, spec = .syn_spec(1, TRUE, 13)),   # one word
    list(ses = "s3", bndl = "b4", rate = 16000, spec = .syn_spec(6, TRUE, 14))
  )
  for (b in bundles) {
    d <- file.path(db, paste0(b$ses, "_ses"), paste0(b$bndl, "_bndl"))
    dir.create(d, recursive = TRUE, showWarnings = FALSE)
    a <- .syn_annot(b$bndl, b$rate, b$spec)
    jsonlite::write_json(a$annot, file.path(d, paste0(b$bndl, "_annot.json")),
                         auto_unbox = TRUE, pretty = TRUE, digits = NA)
    .syn_write_wav(file.path(d, paste0(b$bndl, ".wav")), a$n_samples, b$rate)
  }
  db
}
