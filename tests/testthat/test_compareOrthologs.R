# translateFeatureTable(): the expansion and collapse step compareSignatures()
# applies to a signature's feature table and difexp when map_orthologs = TRUE.
# Pure; no database.

tbl <- data.frame(
  feature_name = c("a", "b", "c", "d"), score = c(2, -3, 1, 5),
  group_label = c("Up", "Dn", "Up", "Up"), stringsAsFactors = FALSE
)
# "a" and "c" both land on X (c also on Z); "d" has no ortholog.
mapping <- data.frame(query = c("A", "b", "c", "c"), target = c("X", "Y", "X", "Z"), stringsAsFactors = FALSE)

test_that("translateFeatureTable expands one feature to all its orthologs", {
  out <- translateFeatureTable(tbl, mapping, "feature_name", "group_label", prefer_col = "score", prefer = "max_abs")
  expect_setequal(out$table$feature_name, c("X", "Y", "Z"))
  expect_equal(out$n_input, 4)
  expect_equal(out$n_unmapped, 1)
  expect_equal(out$n_output, 3)
})

test_that("translateFeatureTable collapses duplicates per group keeping the largest absolute score", {
  out <- translateFeatureTable(tbl, mapping, "feature_name", "group_label", prefer_col = "score", prefer = "max_abs")
  x <- out$table[out$table$feature_name == "X", ]
  expect_equal(nrow(x), 1)
  expect_equal(x$score, 2)   # a (2) beats c (1) inside group Up
  expect_equal(x$group_label, "Up")
})

test_that("translateFeatureTable keeps duplicates apart when they sit in different groups", {
  two_groups <- tbl
  two_groups$group_label[3] <- "Dn"     # c now in Dn, a stays in Up; both map to X
  out <- translateFeatureTable(two_groups, mapping, "feature_name", "group_label", prefer_col = "score", prefer = "max_abs")
  expect_equal(sum(out$table$feature_name == "X"), 2)
})

test_that("translateFeatureTable keeps the smallest p-value when asked", {
  dif <- data.frame(feature_name = c("a", "c"), p_value = c(0.5, 0.01), stringsAsFactors = FALSE)
  out <- translateFeatureTable(dif, mapping, "feature_name", NULL, prefer_col = "p_value", prefer = "min")
  expect_equal(out$table$p_value[out$table$feature_name == "X"], 0.01)
  expect_equal(out$n_output, 2)   # X and Z
})

test_that("translateFeatureTable matches queries case-insensitively and trimmed", {
  spaced <- tbl
  spaced$feature_name <- c(" a ", "B", "c", "d")
  out <- translateFeatureTable(spaced, mapping, "feature_name", "group_label", prefer_col = "score", prefer = "max_abs")
  expect_setequal(out$table$feature_name, c("X", "Y", "Z"))
})

test_that("translateFeatureTable without a prefer column keeps the first row", {
  out <- translateFeatureTable(tbl[, c("feature_name", "group_label")], mapping, "feature_name", "group_label", prefer_col = "score", prefer = "max_abs")
  expect_equal(sum(out$table$feature_name == "X"), 1)
  expect_equal(out$n_output, 3)
})

test_that("translateFeatureTable returns an empty table when nothing maps", {
  out <- translateFeatureTable(tbl, mapping[0, ], "feature_name", "group_label", prefer_col = "score", prefer = "max_abs")
  expect_equal(nrow(out$table), 0)
  expect_equal(colnames(out$table), colnames(tbl))
  expect_equal(out$n_unmapped, 4)
})

## selectOrthologTargets (#305) ####

# mapOrthologs() order: per query, best supported first, then by symbol.
# g1 has three orthologs (support 12, 5, 5), g2 one, g3 none, g4 two that tie
# on support, g5's best ortholog has no Ensembl id.
ortholog_rows <- function() {
  data.frame(
    query = c("g1", "g1", "g1", "g2", "g3", "g4", "g4", "g5", "g5"),
    symbol = c("A1", "A2", "A3", "B", NA, "C1", "C2", "D1", "D2"),
    ensembl = c("E_A1", "E_A2", "E_A3", "E_B", NA, "E_C1", "E_C2", NA, "E_D2"),
    support_n = c(12, 5, 5, 9, NA, 4, 4, 10, 2),
    ambiguous = c(TRUE, TRUE, TRUE, FALSE, FALSE, TRUE, TRUE, TRUE, TRUE),
    stringsAsFactors = FALSE
  )
}

test_that("'best' keeps one target per query, the best supported", {
  out <- SigRepo:::selectOrthologTargets(ortholog_rows(), "symbol", "best")
  expect_identical(out$query, c("g1", "g2", "g4", "g5"))
  expect_identical(out$target, c("A1", "B", "C1", "D1"))
  expect_setequal(attr(out, "ambiguous_queries"), c("g1", "g4", "g5"))
})

test_that("'best' ties on support go to the first symbol in mapOrthologs order", {
  out <- SigRepo:::selectOrthologTargets(ortholog_rows(), "symbol", "best")
  expect_identical(out$target[out$query == "g4"], "C1")
})

test_that("'best' picks the best supported ortholog that has an id in the target space", {
  out <- SigRepo:::selectOrthologTargets(ortholog_rows(), "ensembl", "best")
  expect_identical(out$target[out$query == "g5"], "E_D2")
  expect_identical(out$target[out$query == "g1"], "E_A1")
})

test_that("'unique' keeps only queries with exactly one ortholog", {
  out <- SigRepo:::selectOrthologTargets(ortholog_rows(), "symbol", "unique")
  expect_identical(out$query, "g2")
  expect_identical(out$target, "B")
})

test_that("'all' keeps every ortholog with a target", {
  out <- SigRepo:::selectOrthologTargets(ortholog_rows(), "symbol", "all")
  expect_identical(nrow(out), 8L)
  expect_identical(out$target[out$query == "g1"], c("A1", "A2", "A3"))
})

test_that("without an ambiguous column, a query with several rows counts as ambiguous", {
  rows <- ortholog_rows()
  rows$ambiguous <- NULL
  out <- SigRepo:::selectOrthologTargets(rows, "symbol", "unique")
  expect_identical(out$query, "g2")
  expect_setequal(attr(out, "ambiguous_queries"), c("g1", "g4", "g5"))
})

test_that("the verbose note describes what happened to ambiguous features", {
  expect_identical(SigRepo:::orthologAmbiguityNote(0L, "best"), "")
  expect_identical(SigRepo:::orthologAmbiguityNote(NULL, "best"), "")
  expect_match(SigRepo:::orthologAmbiguityNote(3L, "best"), "3 feature\\(s\\) had several orthologs: kept the best supported one")
  expect_match(SigRepo:::orthologAmbiguityNote(3L, "unique"), "left out")
  expect_match(SigRepo:::orthologAmbiguityNote(3L, "all"), "kept all of them")
})
