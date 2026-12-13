# T3: invariants over a spread of queries and navigation results, on ae and
# on the synthetic corpus (EVENT level, M:N links, two sample rates).

qs_ae <- c("Phonetic == n", "Phonetic =~ [aeiou]", "Phonetic != @",
           "[Phonetic == t -> Phonetic =~ [aeiou]]", "[Syllable == S ^ Phonetic == n]",
           "Word == C ^ Phonetic == t", "Num(Word, Syllable) == 2",
           "Start(Word, Syllable) == 1", "Phonetic == n | Phonetic == m",
           "Text =~ .*", "Intonational =~ .*")
qs_syn <- c("Phon == t", "Tone =~ .*", "[Tone == H* -> Tone == L*]",
            "Num(Syl, Seg) > 1", "Syl == S ^ Phon =~ [aeiou]", "Seg == a ^ Phon == a",
            "Word:Cat == N", "End(Word, Syl) == 1", "[Phon == a -> Phon == t]")

test_that("every ae query result is structurally valid", {
  corp <- create_shared_ae_corpus()
  for (q in qs_ae) expect_valid_segment_list(collect(query(corp, q)), q)
})

test_that("every synthetic-corpus result is structurally valid", {
  skip_if_not_installed("emuR")
  corp <- create_shared_syn_corpus()
  for (q in qs_syn) expect_valid_segment_list(collect(query(corp, q)), q)
})

test_that("navigation results are structurally valid", {
  corp <- create_shared_ae_corpus()
  s <- collect(query(corp, "Phonetic == n"))
  expect_valid_segment_list(scout(s, 1), "scout +1")
  expect_valid_segment_list(scout(s, -1, capture = 2), "scout -1 x2")
  expect_valid_segment_list(move_to(s, "Syllable"), "ascend")
  expect_valid_segment_list(move_to(collect(query(corp, "Word == C")), "Phonetic"), "descend")
})

test_that("provenance grows by exactly one step per verb", {
  corp <- create_shared_ae_corpus()
  s <- collect(query(corp, "Phonetic == n"))
  n0 <- nrow(provenance(s))
  expect_equal(nrow(provenance(scout(s, 1))), n0 + 1L)
  expect_equal(nrow(provenance(move_to(s, "Syllable"))), n0 + 1L)
})
