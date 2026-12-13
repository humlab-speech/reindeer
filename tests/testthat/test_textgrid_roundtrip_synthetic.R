# T6: TextGrid round trip of the time levels of the synthetic corpus
# (SEGMENT with repeated and empty labels, EVENT, a 20 kHz bundle).

tg_round_trip <- function(bundle, levels = c("Phon", "Tone")) {
  skip_if_not_installed("pladdrr")
  src <- create_shared_syn_corpus()
  segs <- do.call(rbind, lapply(levels, function(l) {
    r <- collect(query(src, paste0(l, " =~ .*"))); r[r$bundle == bundle, ]
  }))
  tg <- withr::local_tempfile(fileext = ".TextGrid", .local_envir = parent.frame())
  write_textgrid(segs, tg)
  wav <- list.files(src@basePath, paste0("^", bundle, "\\.wav$"), recursive = TRUE, full.names = TRUE)[1]
  root <- withr::local_tempdir(.local_envir = parent.frame())
  dst <- corpus(file.path(root, "tg_emuDB"), create = TRUE)
  import_media(dst, wav, session = "S1", annotations = tg)
  list(src = segs, dst = dst)
}

for (b in c("b1", "b3")) {
  test_that(paste("segment level keeps non-empty labels and exact samples:", b), {
    rt <- tg_round_trip(b)
    a <- rt$src[rt$src$level == "Phon" & nzchar(rt$src$labels), ]
    z <- collect(query(rt$dst, "Phon =~ .+"))
    expect_equal(z$labels, a$labels)
    expect_equal(z$sample_start, a$sample_start)
    expect_equal(z$sample_end, a$sample_end)
  })

  test_that(paste("event level survives with its times:", b), {
    rt <- tg_round_trip(b)
    a <- rt$src[rt$src$level == "Tone", ]
    z <- collect(query(rt$dst, "Tone =~ .*"))
    expect_equal(nrow(z), nrow(a))
    expect_equal(z$labels, a$labels)
    expect_equal(z$start, a$start, tolerance = 1e-3)
    defs <- load_DBconfig(rt$dst)$levelDefinitions
    expect_equal(vapply(defs, `[[`, "", "type")[vapply(defs, `[[`, "", "name") == "Tone"], "EVENT")
  })
}

test_that("empty-labelled segments are not imported as items", {
  rt <- tg_round_trip("b1", levels = "Phon")
  all_src <- sum(rt$src$level == "Phon")
  empty_src <- sum(!nzchar(rt$src$labels))
  expect_gt(empty_src, 0)  # the synthetic corpus does contain unlabelled Phons
  expect_equal(nrow(collect(query(rt$dst, "Phon =~ .*"))), all_src - empty_src)
})
