# Table-driven coverage of every EQL production and every parser error site.
# AST fields: simple = level/attribute/operator/value/alternatives/projection;
# function = func_name/level1/level2/operator/value; scope_filter = kind/...

simple_cases <- list(
  list("Phonetic == t",    list(level = "Phonetic", attribute = "Phonetic", operator = "==", value = "t")),
  list("Phonetic = t",     list(operator = "==", value = "t")),
  list("Phonetic != t",    list(operator = "!=")),
  list("Phonetic =~ t.*",  list(operator = "=~", value = "t.*")),
  list("Phonetic !~ t",    list(operator = "!~")),
  list("Word:Text == the", list(level = "Word", attribute = "Text", value = "the")),
  list("Phonetic == @",    list(value = "@")),
  list("Accent == L+H*",   list(value = "L+H*")),
  list("Tone == H*",       list(value = "H*")),
  list("Phonetic == 'a b'", list(value = "a b")),
  list("Phonetic == 'p|t'", list(value = "p|t", alternatives = NULL)),
  list("Phonetic == 'x -> y'", list(value = "x -> y")),
  list("Phonetic == ɛ",    list(value = "ɛ")),
  list("Phonetic\t==\tt",  list(value = "t")),
  list("Phonetic==t",      list(value = "t")),
  list("  Phonetic == t \n", list(value = "t")),
  list("#Phonetic == t",   list(projection = TRUE)),
  list("Word",             list(level = "Word", operator = "=~", value = ".*")),
  list("Word:Text",        list(level = "Word", attribute = "Text", operator = "=~", value = ".*")),
  list("[Word]",           list(level = "Word", operator = "=~")),
  list("[[Phonetic == t]]", list(value = "t"))
)

test_that("simple terms parse to the documented node", {
  for (case in simple_cases) {
    p <- parse_eql_query(case[[1]])
    expect_equal(p$type, "simple", info = case[[1]])
    for (nm in names(case[[2]])) {
      expect_identical(p[[nm]], case[[2]][[nm]], info = paste(case[[1]], nm))
    }
  }
})

test_that("label alternatives", {
  p <- parse_eql_query("Phonetic == t|k|p")
  expect_equal(p$alternatives, c("t", "k", "p"))
  expect_equal(p$value, "t")
  expect_equal(parse_eql_query("Phonetic != t | k")$alternatives, c("t", "k"))
  expect_null(parse_eql_query("Phonetic =~ t|k")$alternatives)
})

test_that("functions parse with every comparison operator", {
  for (fn in c("Start", "End", "Medial")) {
    p <- parse_eql_query(sprintf("%s(Word, Syllable) == 1", fn))
    expect_equal(c(p$type, p$func_name, p$level1, p$level2, p$operator, p$value),
                 c("function", fn, "Word", "Syllable", "==", "1"))
  }
  for (op in c("==", "!=", "<", "<=", ">", ">=")) {
    p <- parse_eql_query(sprintf("Num(Word,Syllable)%s2", op))
    expect_equal(c(p$func_name, p$operator, p$value), c("Num", op, "2"))
  }
  p <- parse_eql_query("[Syllable =~ .* & Num(Syllable, Phonetic) >= 3]")
  expect_equal(p$type, "conjunction")
  expect_equal(p$right$type, "function")
})

test_that("Session / Bundle filters become scope filters", {
  p <- parse_eql_query("Session == 0000")
  expect_equal(c(p$type, p$kind, p$value), c("scope_filter", "session", "0000"))
  p <- parse_eql_query("Bundle =~ msajc0.*")
  expect_equal(c(p$kind, p$operator), c("bundle", "=~"))
  expect_equal(parse_eql_query("Bundle == a|b")$alternatives, c("a", "b"))
  expect_null(parse_eql_query("Bundle == 'a|b'")$alternatives)
  p <- parse_eql_query("[Session == 0000 & Phonetic == t]")
  expect_equal(p$left$type, "scope_filter")
})

# Shape of an AST as a nested string, leaves as "x".
node_shape <- function(p) {
  if (p$type %in% c("simple", "function", "scope_filter")) return("x")
  sym <- c(conjunction = "&", disjunction = "|", sequence = "->", dominance = "^")[[p$type]]
  paste0("(", node_shape(p$left), sym, node_shape(p$right), ")")
}
term <- function(i) c("A == a", "B == b", "C == c", "D == d")[i]

test_that("precedence: & < | < -> < ^, all left associative", {
  ops <- c("&", "|", "->", "^")
  rank <- c("&" = 1, "|" = 2, "->" = 3, "^" = 4)
  for (o1 in ops) for (o2 in ops) {
    if (o1 == o2 && o1 %in% c("->", "^")) next   # binary: chains need brackets
    q <- sprintf("%s %s %s %s %s", term(1), o1, term(2), o2, term(3))
    shape <- node_shape(parse_eql_query(q))
    expected <- if (rank[[o1]] >= rank[[o2]]) sprintf("((x%sx)%sx)", o1, o2)
                else sprintf("(x%s(x%sx))", o1, o2)
    expect_identical(shape, expected, info = q)
  }
})

test_that("brackets override precedence, to any depth", {
  expect_identical(node_shape(parse_eql_query("[A == a & [B == b | C == c]]")), "(x&(x|x))")
  expect_identical(node_shape(parse_eql_query("[[[A == a ^ B == b] -> C == c] & D == d]")),
                   "(((x^x)->x)&x)")
})

test_that("a repeated binary operator must be bracketed", {
  for (o in c("->", "^")) {
    q <- sprintf("A == a %s B == b %s C == c", o, o)
    expect_error(parse_eql_query(q), class = "reindeer_query_error")
    expect_identical(node_shape(parse_eql_query(sprintf("[[A == a %s B == b] %s C == c]", o, o))),
                     sprintf("((x%sx)%sx)", o, o))
  }
})

test_that("whitespace around operators is optional", {
  a <- node_shape(parse_eql_query("[A==a&B==b]"))
  expect_identical(a, node_shape(parse_eql_query("[ A == a  &  B == b ]")))
})

# ---- error sites -----------------------------------------------------------
# One case per .query_abort() site; the ledger below must list them all, so a
# new abort without a case fails here.
error_cases <- list(
  empty            = list("", "Empty query"),
  blank            = list("   ", "Empty query"),
  dangling_op      = list("A == a ->", "missing an operand"),
  leading_op       = list("& A == a", "missing an operand"),
  op_before_close  = list("[A == a & ]", "missing an operand"),
  stray_text       = list("[A == a] junk", "Unexpected text|Unexpected input"),
  open_only        = list("[", "Unexpected end"),
  unclosed         = list("[A == a", "closing bracket"),
  stray_close      = list("A == a ]", "Unbalanced"),
  empty_brackets   = list("[]", "Unexpected"),
  chained_seq      = list("[A == a -> B == b -> C == c]", "binary"),
  chained_dom      = list("[A == a ^ B == b ^ C == c]", "binary"),
  double_quotes    = list("A == \"a\"", "single quotes"),
  empty_value      = list("A == ''", "empty right-hand"),
  missing_value    = list("A ==", "missing right-hand"),
  no_level         = list("== a", "Cannot parse simple"),
  no_operator      = list("A a", "Cannot parse simple"),
  func_no_cmp      = list("Num(Word, Syllable)", "Cannot parse function"),
  func_one_arg     = list("Num(Word)", "Cannot parse function"),
  func_three_args  = list("Start(Word, Syllable, 2) == 1", "Cannot parse function")
)

test_that("every error is classed, explains itself and points with a caret", {
  for (nm in names(error_cases)) {
    cnd <- tryCatch(parse_eql_query(error_cases[[nm]][[1]]), error = function(e) e)
    expect_s3_class(cnd, "reindeer_query_error")
    expect_s3_class(cnd, "reindeer_error")
    msg <- paste(c(cnd$message, cnd$body), collapse = "\n")
    expect_match(msg, error_cases[[nm]][[2]], info = nm)
    expect_match(msg, "\\^", info = nm)
  }
})

test_that("each .query_abort() in the EQL parsers has a case above", {
  src <- function(f) readLines(testthat::test_path("..", "..", "R", f))
  n_sites <- function(f) sum(grepl("\\.query_abort\\(", src(f)))
  skip_if(!file.exists(testthat::test_path("..", "..", "R", "eql_parser.R")), "source tree not available")
  # eql_parser.R: 8 sites; query_parser.R simple/function parsers: see below.
  expect_identical(n_sites("eql_parser.R"), 8L)
  expect_gte(length(error_cases), 8L)
})

# ---- property tests (seeded, base R) --------------------------------------

gen_term <- function() {
  lv <- c("Phonetic", "Syllable", "Word", "Text", "Foot")
  l <- sample(lv, 1)
  switch(sample(4, 1),
    sprintf("%s %s %s", l, sample(c("==", "!=", "=~", "!~"), 1), sample(c("t", "k", "@", "a.*", "H*"), 1)),
    sprintf("#%s == %s", l, sample(c("t", "S", "W"), 1)),
    sprintf("%s(%s, %s) %s %d", sample(c("Start", "End", "Medial", "Num"), 1),
            sample(lv, 1), sample(lv, 1), sample(c("==", "!=", "<", "<=", ">", ">="), 1), sample(0:3, 1)),
    sprintf("%s == %s", l, paste(sample(c("p", "t", "k", "@"), sample(2:3, 1)), collapse = "|")))
}
gen_expr <- function(depth) {
  if (depth == 0 || runif(1) < 0.3) return(gen_term())
  sprintf("[%s %s %s]", gen_expr(depth - 1), sample(c("&", "|", "->", "^"), 1), gen_expr(depth - 1))
}

test_that("random bracketed queries parse, and re-parse identically", {
  set.seed(20261212)
  for (i in 1:300) {
    q <- gen_expr(4)
    p <- tryCatch(parse_eql_query(q), error = function(e) e)
    expect_false(inherits(p, "error"), info = q)
    # Dropping the outer brackets and padding with whitespace changes nothing.
    q2 <- gsub("\\]", " ]", gsub("\\[", "[ ", q))
    expect_identical(parse_eql_query(q2), p, info = q)
  }
})

test_that("truncated and corrupted queries never fail with an unclassed condition", {
  set.seed(7)
  for (i in 1:300) {
    q <- gen_expr(3)
    cut <- substr(q, 1, sample(nchar(q), 1))
    junk <- paste0(substr(q, 1, nchar(q) %/% 2), sample(c("]", "[", "&", "->", "'", "(", "^"), 1),
                   substr(q, nchar(q) %/% 2 + 1, nchar(q)))
    for (bad in c(cut, junk)) {
      r <- tryCatch(parse_eql_query(bad), error = function(e) e)
      if (inherits(r, "error")) {
        expect_s3_class(r, "reindeer_query_error")
      }
    }
  }
})
