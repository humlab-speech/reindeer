test_that("extract_samples writes exact audio slices in session/bundle folders", {
  skip_if_not_installed("av")
  corp <- corpus(make_synthetic_emudb(tempfile("syn_")), verbose = FALSE)
  segs <- collect(query(corp, "Phon =~ .*")) |> dplyr::filter(bundle == "b1")
  segs <- segs[seq_len(min(4L, nrow(segs))), ]
  df <- as.data.frame(segs)

  out <- tempfile("extract_")
  paths <- extract_samples(segs, out, include_labels = TRUE)

  expect_length(paths, nrow(df))
  expect_true(all(file.exists(paths)))
  expect_true(all(startsWith(
    paths,
    file.path(out, df$session, df$bundle)
  )))
  expect_identical(
    basename(paths),
    paste0(
      df$bundle, "_", trimws(df$labels), "_",
      df$sample_start, "_", df$sample_end, "_", df$sample_rate, ".wav"
    )
  )

  for (i in seq_len(nrow(df))) {
    samples <- av::read_audio_bin(paths[i])
    expect_length(samples, df$sample_end[i] - df$sample_start[i])
    expect_true(all(samples == 0L))  # synthetic corpus is silent
    info <- av::av_media_info(paths[i])$audio
    expect_equal(info$sample_rate, df$sample_rate[i])
    expect_equal(info$channels, 1L)
  }
})

test_that("extract_samples honours the subdirectory and label options", {
  skip_if_not_installed("av")
  corp <- corpus(make_synthetic_emudb(tempfile("syn_")), verbose = FALSE)
  segs <- collect(query(corp, "Phon == p"))
  segs <- segs[1, ]
  df <- as.data.frame(segs)

  out <- tempfile("extract_")
  paths <- extract_samples(
    segs, out,
    include_labels = FALSE,
    create_session_subdir = FALSE,
    create_bundle_subdir = FALSE,
    field_separator = ".."
  )
  expect_equal(normalizePath(dirname(paths), "/"), normalizePath(path.expand(out), "/"))
  expect_identical(
    basename(paths),
    paste0(
      df$bundle, "..",
      df$sample_start, "..", df$sample_end, "..", df$sample_rate, ".wav"
    )
  )
})

test_that("extract_samples appends metadata fields and rejects unknown ones", {
  skip_if_not_installed("av")
  corp <- corpus(make_synthetic_emudb(tempfile("syn_")), verbose = FALSE)
  set_metadata(corp, list(Gender = "F", Age = 30),
               session = "s1", bundle = "b1")
  segs <- collect(query(corp, "Phon =~ .*")) |> dplyr::filter(bundle == "b1")
  segs <- segs[1, ]
  df <- as.data.frame(segs)

  out <- tempfile("extract_")
  paths <- extract_samples(
    segs, out,
    include_labels = TRUE,
    include_metadata_fields = c("Gender", "Age")
  )
  expect_identical(
    basename(paths),
    paste0(
      "b1_", trimws(df$labels), "_F_30_",
      df$sample_start, "_", df$sample_end, "_", df$sample_rate, ".wav"
    )
  )

  paths_all <- extract_samples(
    segs, tempfile("extract_"),
    include_metadata_fields = TRUE
  )
  expect_match(basename(paths_all), "_30_F_")

  expect_error(
    extract_samples(segs, tempfile("extract_"),
                    include_metadata_fields = "NoSuchField"),
    "metadata fields"
  )
})

test_that("extract_samples hashes the bundle name for encode_name = TRUE", {
  skip_if_not_installed("av")
  corp <- corpus(make_synthetic_emudb(tempfile("syn_")), verbose = FALSE)
  segs <- collect(query(corp, "Phon == p"))
  segs <- segs[1, ]
  hashed <- digest::digest(as.character(segs$bundle), algo = "md5",
                           serialize = FALSE)

  out <- tempfile("extract_")
  paths <- extract_samples(segs, out, encode_name = TRUE, include_labels = TRUE)
  expect_true(file.exists(paths))
  expect_true(all(grepl(hashed, paths, fixed = TRUE)))
  expect_false(grepl(paste0("/", as.character(segs$bundle), "_bndl/"),
                     paths, fixed = TRUE))
  expect_equal(basename(dirname(paths)), hashed)
})

test_that("extract_samples collects lazy segment lists and matches source audio", {
  skip_if_not_installed("av")
  corp <- demo_corpus()
  segs <- query(corp, "Phonetic == n")
  first <- collect(segs)[1, ]
  out <- tempfile("extract_")
  paths <- extract_samples(segs, out, include_labels = TRUE)

  expect_true(all(file.exists(paths)))
  picked <- paths[1]
  full <- av::read_audio_bin(file.path(
    corp@basePath, paste0(first$session, "_ses"),
    paste0(first$bundle, "_bndl"), paste0(first$bundle, ".wav")
  ))
  got <- av::read_audio_bin(picked)
  expect_identical(
    as.integer(got),
    as.integer(full[(first$sample_start + 1L):first$sample_end])
  )
})

test_that("extract_samples handles m4a bundle media", {
  skip_if_not_installed("av")
  d <- tempfile("syn_m4a_")
  db <- make_synthetic_emudb(d)
  w <- list.files(file.path(db, "s1_ses", "b1_bndl"),
                  pattern = "[.]wav$", full.names = TRUE)
  m <- sub("[.]wav$", ".m4a", w)
  av::av_audio_convert(w, output = m, verbose = FALSE)
  unlink(w)

  af <- sub("[.]wav$", "_annot.json", w)
  a <- jsonlite::read_json(af, simplifyVector = FALSE)
  a$annotates <- sub("[.]wav$", ".m4a", a$annotates)
  jsonlite::write_json(a, af, auto_unbox = TRUE, pretty = TRUE, digits = NA)

  cfg_path <- file.path(db, "syn_DBconfig.json")
  cfg <- jsonlite::read_json(cfg_path, simplifyVector = FALSE)
  cfg$mediafileExtension <- "m4a"
  jsonlite::write_json(cfg, cfg_path, auto_unbox = TRUE, pretty = TRUE)

  corp <- corpus(db, verbose = FALSE)
  segs <- collect(query(corp, "Phon =~ .*")) |>
    dplyr::filter(bundle == "b1")
  segs <- segs[1:3, ]
  df <- as.data.frame(segs)

  out <- tempfile("extract_")
  paths <- extract_samples(segs, out, include_labels = TRUE)

  expect_length(paths, 3L)
  expect_true(all(file.exists(paths)))
  expect_true(all(tools::file_ext(paths) == "m4a"))
  expect_identical(
    basename(paths),
    paste0(
      df$bundle, "_", trimws(df$labels), "_",
      df$sample_start, "_", df$sample_end, "_", df$sample_rate, ".m4a"
    )
  )
  for (i in seq_len(nrow(df))) {
    info <- av::av_media_info(paths[i])$audio
    expect_equal(info$sample_rate, df$sample_rate[i])
    expect_gte(length(av::read_audio_bin(paths[i])),
               df$sample_end[i] - df$sample_start[i])
  }
})

test_that("extract_samples accepts the old handle-first signature and dotted names", {
  skip_if_not_installed("av")
  skip_if_no_emuR()
  corp <- create_isolated_ae_corpus()
  handle <- emuR::load_emuDB(corp@basePath, verbose = FALSE)
  segs <- suppressMessages(
    emuR::query(handle, "Phonetic == n", resultType = "tibble")
  )
  segs <- segs[1, ]
  out <- tempfile("extract_")

  expect_warning(
    paths <- extract_samples(handle, segs, output.directory = out,
                             include.labels = TRUE),
    class = "reindeer_deprecated"
  )
  expect_true(file.exists(paths))
  expect_match(basename(paths), paste0("^", segs$bundle, "_", segs$labels, "_"))

  hashed <- digest::digest(as.character(segs$bundle), algo = "md5",
                           serialize = FALSE)
  out2 <- tempfile("extract_")
  expect_warning(
    paths2 <- extract_samples(
      handle, segs, output.directory = out2,
      include.labels = TRUE,
      include.metadata.fields = FALSE,
      create.session.subdir = FALSE,
      create.bundle.subdir = FALSE,
      encode.name = TRUE,
      field.separator = ".."
    ),
    class = "reindeer_deprecated"
  )
  expect_true(file.exists(paths2))
  expect_equal(normalizePath(dirname(paths2), "/"), normalizePath(out2, "/"))
  expect_match(basename(paths2),
               paste0("^", hashed, "[.][.]", trimws(segs$labels), "[.][.]"))

  out3 <- tempfile("extract_")
  paths3 <- suppressWarnings(
    extract_samples(handle, segs, out3, TRUE, FALSE, FALSE, FALSE, TRUE, "..")
  )
  expect_identical(basename(paths3), basename(paths2))
})
