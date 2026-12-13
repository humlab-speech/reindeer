# T6: EAF archive round trip over the synthetic corpus (EVENT level, M:N link,
# two parents per syllable, 20 kHz bundle), not only `ae`.

round_trip <- function(bundle) {
  src <- create_shared_syn_corpus()
  d <- withr::local_tempdir(.local_envir = parent.frame())
  f <- write_annotations(src, d, format = "eaf", bundle = bundle)
  wav <- list.files(src@basePath, paste0("^", bundle, "\\.wav$"), recursive = TRUE, full.names = TRUE)[1]
  file.copy(wav, d)
  root <- withr::local_tempdir(.local_envir = parent.frame())
  dst <- corpus(file.path(root, "rt_emuDB"), create = TRUE)
  import_media(dst, session = "S1", annotations = f)
  list(src = src, dst = dst, bundle = bundle)
}

count <- function(corp, q, bundle) {
  r <- collect(query(corp, q)); sum(r$bundle == bundle)
}

for (b in c("b1", "b3")) {
  test_that(paste("labelled item counts survive an EAF round trip:", b), {
    rt <- round_trip(b)
    for (q in c("Phon =~ .*", "Syl =~ .*", "Word =~ .*", "Seg =~ .*", "Tone =~ .*", "Foot =~ .*"))
      expect_equal(count(rt$dst, q, b), count(rt$src, q, b), info = paste(b, q))
  })

  test_that(paste("times and labels of the time level survive:", b), {
    rt <- round_trip(b)
    a <- collect(query(rt$src, "Phon =~ .*")); a <- a[a$bundle == b, ]
    z <- collect(query(rt$dst, "Phon =~ .*")); z <- z[z$bundle == b, ]
    expect_equal(sort(z$labels), sort(a$labels))
    expect_equal(sort(z$start), sort(a$start), tolerance = 0.1)   # ms; sample-exact map in the header
    expect_equal(sort(z$end), sort(a$end), tolerance = 0.1)
  })

  test_that(paste("hierarchy queries agree after the round trip:", b), {
    rt <- round_trip(b)
    for (q in c("Syl =~ .* ^ Phon =~ .*", "Word =~ .* ^ Syl =~ .*", "Num(Syl, Seg) > 1",
                "[Phon =~ .* -> Phon =~ .*]"))
      expect_equal(count(rt$dst, q, b), count(rt$src, q, b), info = paste(b, q))
  })
}
