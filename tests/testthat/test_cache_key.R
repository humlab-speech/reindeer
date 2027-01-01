# A5: the persistent quantify cache key must change with the function, the
# signal file and the parameters.

dsp_a <- function(listOfFiles, beginTime, endTime, toFile = FALSE, verbose = FALSE, ...) {
  data.frame(v = 1)
}
dsp_b <- function(listOfFiles, beginTime, endTime, toFile = FALSE, verbose = FALSE, ...) {
  data.frame(v = 2)
}

cache_setup <- function() {
  corp <- create_isolated_ae_corpus()
  segs <- collect(query(corp, "Phoneme =~ .+"))[1:6, ]
  list(corp = corp, segs = segs, dir = tempfile("qcache_"))
}
status <- function(x) unique(as.data.frame(x)$.cache_status)

test_that("replacing the signal file invalidates cached results", {
  skip_if_no_emuR()
  fx <- cache_setup()
  q <- function() quantify(fx$segs, dsp_a, .use_cache = TRUE, .cache_dir = fx$dir)
  expect_equal(status(q()), "miss")
  expect_equal(status(q()), "hit")
  wavs <- list.files(fx$corp@basePath, "\\.wav$", recursive = TRUE, full.names = TRUE)
  Sys.setFileTime(wavs, Sys.time() + 5)
  expect_equal(status(q()), "miss")
})

test_that("a different function under the same name misses", {
  skip_if_no_emuR()
  fx <- cache_setup()
  f <- dsp_a
  r1 <- quantify(fx$segs, f, .use_cache = TRUE, .cache_dir = fx$dir)
  f <- dsp_b
  r2 <- quantify(fx$segs, f, .use_cache = TRUE, .cache_dir = fx$dir)
  expect_equal(status(r2), "miss")
  expect_equal(unique(as.data.frame(r2)$v), 2)
})

test_that("the same function under another name hits", {
  skip_if_no_emuR()
  fx <- cache_setup()
  quantify(fx$segs, dsp_a, .use_cache = TRUE, .cache_dir = fx$dir)
  g <- dsp_a
  r <- quantify(fx$segs, g, .use_cache = TRUE, .cache_dir = fx$dir)
  expect_equal(status(r), "hit")
})

test_that("bundle-table cache: warm re-run hits, and changing .at or the segment set still hits", {
  skip_if_no_emuR(); skip_if_no_superassp()
  fx <- cache_setup()
  segs <- collect(query(fx$corp, "Phonetic =~ .*"))
  q <- function(s, ...) quantify(s, superassp::trk_formant_forest, .cache_dir = fx$dir,
                                 .use_metadata = FALSE, ...)
  expect_equal(status(suppressWarnings(q(segs, .at = 0.5))), "miss")
  expect_equal(status(suppressWarnings(q(segs, .at = 0.5))), "hit")
  expect_equal(status(suppressWarnings(q(segs, .at = 0.25))), "hit")
  expect_equal(status(suppressWarnings(q(segs[1:10, ], .at = 0.5))), "hit")
})

test_that("closures differing only in a captured helper function get distinct keys (F1.2)", {
  mk <- function(helper) {
    force(helper)
    function(x) helper(x) + 1
  }
  a <- mk(function(x) x * 2)
  b <- mk(function(x) x * 3)
  expect_false(identical(reindeer:::.fn_identity(a), reindeer:::.fn_identity(b)))
  expect_identical(reindeer:::.fn_identity(a), reindeer:::.fn_identity(mk(function(x) x * 2)))
})

test_that("global-env routines depend on the globals and helpers they use (F1.2)", {
  env <- globalenv()
  on.exit(rm(list = c("..h", "..k"), envir = env), add = TRUE)
  assign("..h", function(x) x + 1, env); assign("..k", 1, env)
  f <- function(x) ..h(x) * ..k
  environment(f) <- env
  id1 <- reindeer:::.fn_identity(f)
  assign("..k", 2, env)
  expect_false(identical(id1, reindeer:::.fn_identity(f)))
  assign("..k", 1, env); assign("..h", function(x) x + 2, env)
  expect_false(identical(id1, reindeer:::.fn_identity(f)))
})

# superassp routines are S7 generics: the generic's own body is only
# S7_dispatch(), so the identity has to come from the registered methods.

trk <- function(name) getExportedValue("superassp", name)

test_that("superassp routines with the same formals have distinct identities", {
  skip_if_no_superassp()
  ids <- vapply(c("trk_arf", "trk_lar", "trk_rfc", "trk_lpc"),
                function(n) reindeer:::.fn_identity(trk(n)), character(1))
  expect_identical(anyDuplicated(ids), 0L)
  expect_false(identical(reindeer:::.fn_identity(trk("trk_pitch_dio")),
                         reindeer:::.fn_identity(trk("trk_pitch_harvest"))))
  f <- trk("trk_arf")
  expect_identical(reindeer:::.fn_identity(f), reindeer:::.fn_identity(trk("trk_arf")))
})

test_that("same-named S7 generics differ by their method bodies", {
  mk <- function(method) {
    g <- S7::new_generic("g", "x")
    S7::method(g, S7::class_character) <- method
    g
  }
  a <- mk(function(x) 1)
  b <- mk(function(x) 2)
  expect_false(identical(reindeer:::.fn_identity(a), reindeer:::.fn_identity(b)))
  expect_identical(reindeer:::.fn_identity(a), reindeer:::.fn_identity(mk(function(x) 1)))
})

test_that("a method that calls its own generic has an identity", {
  g <- S7::new_generic("g", "x")
  S7::method(g, S7::class_character) <- function(x) x
  S7::method(g, S7::class_numeric) <- function(x) g(as.character(x))
  expect_type(reindeer:::.fn_identity(g), "character")
})

test_that("a wrapper depends on which S7 routine it has captured", {
  skip_if_no_superassp()
  wrap <- function(f) {
    force(f)
    function(listOfFiles, ...) f(listOfFiles, ...)
  }
  expect_false(identical(reindeer:::.fn_identity(wrap(trk("trk_arf"))),
                         reindeer:::.fn_identity(wrap(trk("trk_lar")))))
})

for (mode in c("bundle", "window")) {
  test_that(paste("a cached superassp table is not served to another routine:", mode), {
    skip_if_no_emuR(); skip_if_no_superassp()
    fx <- cache_setup()
    q <- function(f) quantify(fx$segs, f, .cache_dir = fx$dir, .use_metadata = FALSE,
                              .mode = mode)
    expect_equal(status(q(trk("trk_arf"))), "miss")
    lar <- q(trk("trk_lar"))
    expect_equal(status(lar), "miss")
    expect_length(grep("^ARF_", names(lar)), 0L)
  })
}

test_that("corpus mode recomputes for another routine writing the same extension", {
  skip_if_no_emuR(); skip_if_no_superassp(); skip_if_not_installed("worldr")
  corp <- create_isolated_ae_corpus()
  cache <- tempfile("qcache_")
  run <- function(routine) {
    quantify(corp, trk(routine), bundle_pattern = "^msajc003$", overwrite = TRUE,
             .cache_dir = cache, .verbose = FALSE)
    list.files(corp@basePath, "^msajc003\\.f0$", recursive = TRUE, full.names = TRUE)
  }
  # dio and harvest can give the same numbers, so look at whether the file was
  # written again rather than at what is in it
  old <- as.POSIXct("2000-01-01", tz = "UTC")
  Sys.setFileTime(run("trk_pitch_dio"), old)
  expect_gt(as.numeric(file.mtime(run("trk_pitch_harvest"))), as.numeric(old))
})

test_that("wrappers of different package functions have distinct identities", {
  wrap <- function(f) {
    force(f)
    function(x) f(x)
  }
  id <- reindeer:::.fn_identity
  expect_false(identical(id(wrap(wrassp::forest)), id(wrap(wrassp::ksvF0))))
  expect_false(identical(id(wrap(sum)), id(wrap(max))))
  expect_false(identical(id(wrap(wrap(wrassp::forest))), id(wrap(wrap(wrassp::ksvF0)))))
  expect_identical(id(wrap(wrassp::forest)), id(wrap(wrassp::forest)))
})

test_that("helpers that call each other have an identity", {
  env <- globalenv()
  on.exit(rm(list = c("..even", "..odd"), envir = env), add = TRUE)
  evalq({
    ..even <- function(n) if (n == 0) TRUE else ..odd(n - 1)
    ..odd <- function(n) if (n == 0) FALSE else ..even(n - 1)
  }, env)
  expect_type(reindeer:::.fn_identity(get("..even", env)), "character")
})

test_that("source references are not part of an identity", {
  code <- paste("function(x, y = {", "  1", "}) {", "  g <- function(z) {",
                "    z", "  }", "  g(x) + y", "}", sep = "\n")
  # every parse makes new srcref/srcfile objects, as every new session does
  def <- function(pad = "") {
    eval(parse(text = paste0(pad, code), keep.source = TRUE), globalenv())
  }
  id <- reindeer:::.fn_identity
  expect_identical(id(def()), id(def("\n\n")))
  generic <- function(method) {
    g <- S7::new_generic("g", "x")
    S7::method(g, S7::class_character) <- method
    g
  }
  expect_identical(id(generic(def())), id(generic(def("\n\n"))))
})

test_that("a user's globals are not part of a package routine's identity", {
  skip_if_no_superassp()
  env <- globalenv()
  names <- c("temp_file", "forwarded", "original_fn")
  stopifnot(!any(vapply(names, exists, logical(1), envir = env, inherits = FALSE)))
  on.exit(suppressWarnings(rm(list = names, envir = env)), add = TRUE)
  before <- reindeer:::.fn_identity(trk("trk_arf"))
  for (n in names) assign(n, "mine", env)
  expect_identical(reindeer:::.fn_identity(trk("trk_arf")), before)
})

test_that("captured formulas and quosures count with their environments", {
  q <- function(v) {
    force(v)
    z <- rlang::quo(v * 2)
    function() rlang::eval_tidy(z)
  }
  fo <- function(k) {
    f <- local({
      k <- k
      ~ x * k
    })
    function(x) eval(f[[2]], list(x = x), environment(f))
  }
  id <- reindeer:::.fn_identity
  expect_false(identical(id(q(1)), id(q(2))))
  expect_false(identical(id(fo(1)), id(fo(2))))
})

test_that("functions named in default arguments are part of the identity", {
  wrap <- function(f) {
    force(f)
    function(x, g = f) g(x)
  }
  id <- reindeer:::.fn_identity
  expect_false(identical(id(wrap(sin)), id(wrap(cos))))
  expect_identical(id(wrap(sin)), id(wrap(sin)))
})
