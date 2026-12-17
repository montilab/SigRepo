# Offline checks for the helpers createOmicSignature() uses to rebuild a
# signature fetched from the database.

test_that("alignSignatureFeatureNames takes the difexp spelling when names differ only in case (#209)", {
  signature <- base::data.frame(
    probe_id = c("p1", "p2", "p3"),
    feature_name = c("ENSMUSG00000000001", "ENSMUSG00000000002", "ENSMUSG00000000003"),
    stringsAsFactors = FALSE
  )
  difexp <- base::data.frame(
    probe_id = c("p3", "p2", "p1", "p4"),
    feature_name = c("ENSMUSG00000000003", "ensmusg00000000002", "ensmusg00000000001", "ensmusg00000000004"),
    stringsAsFactors = FALSE
  )

  aligned <- SigRepo:::alignSignatureFeatureNames(signature = signature, difexp = difexp)

  expect_equal(aligned$feature_name, c("ensmusg00000000001", "ensmusg00000000002", "ENSMUSG00000000003"))
})

test_that("alignSignatureFeatureNames leaves names that differ by more than case alone", {
  signature <- base::data.frame(probe_id = c("p1", "p2"), feature_name = c("GeneA", NA), stringsAsFactors = FALSE)
  difexp <- base::data.frame(probe_id = c("p1", "p2"), feature_name = c("GeneB", "geneb"), stringsAsFactors = FALSE)

  aligned <- SigRepo:::alignSignatureFeatureNames(signature = signature, difexp = difexp)
  expect_equal(aligned$feature_name, c("GeneA", NA))

  expect_identical(SigRepo:::alignSignatureFeatureNames(signature = signature, difexp = NULL), signature)
})

test_that("parseDifexpResponse reads the column format and an older server's double-encoded rows alike (#261)", {
  difexp <- data.frame(
    probe_id = c("p1", "p2", "p3"),
    feature_name = c("TP53", NA, "MYC"),
    score = c(1.807553, -2.123456, NA),
    p_value = c(1.5e-12, 0.5, 1e-300),
    group_label = c("Older", "Younger", "Older"),
    stringsAsFactors = FALSE
  )

  # SigRepo_Server#174, format=columns: the table once, column-oriented
  columns_body <- as.character(jsonlite::toJSON(difexp, dataframe = "columns", digits = NA, na = "null"))
  # A server without #174: row JSON that plumber wraps as a JSON string
  legacy_body <- as.character(jsonlite::toJSON(
    as.character(jsonlite::toJSON(difexp, pretty = TRUE, digits = NA)),
    auto_unbox = TRUE
  ))

  from_columns <- SigRepo:::parseDifexpResponse(columns_body)
  from_legacy <- SigRepo:::parseDifexpResponse(legacy_body)

  expect_s3_class(from_columns, "data.frame")
  expect_identical(from_columns, from_legacy)
  expect_identical(from_columns$feature_name, difexp$feature_name)
  expect_equal(from_columns$p_value, difexp$p_value, tolerance = 1e-14)
})

test_that("parseDifexpResponse keeps a one-row table a data frame (#261)", {
  one_row <- data.frame(probe_id = "p1", score = 2.5, stringsAsFactors = FALSE)
  body <- as.character(jsonlite::toJSON(one_row, dataframe = "columns", digits = NA, na = "null"))
  parsed <- SigRepo:::parseDifexpResponse(body)
  expect_s3_class(parsed, "data.frame")
  expect_identical(parsed$probe_id, "p1")
})
