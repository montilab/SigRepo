# updateSignatureMetadata() changes descriptive fields of a stored signature in
# place (#292). These tests cover the parts that need no database: which
# arguments are accepted, and the UPDATE statement they become. DBI::ANSI()
# stands in for the connection, as in test_lookup_where_clause.R: it escapes a
# single quote by doubling it where RMySQL uses a backslash, and both are safe.

check_fields <- function(...) SigRepo:::check_signature_metadata_fields(base::list(...))
update_sql <- function(...) SigRepo:::build_signature_metadata_update_sql(DBI::ANSI(), ...)
matches_labels <- function(...) SigRepo:::phenotype_matches_group_labels(...)

# Argument validation ####

test_that("at least one field has to be named", {
  expect_error(check_fields(), "At least one of")
  expect_error(check_fields(phenotype = NULL, keywords = NULL), "At least one of")
})

test_that("only the fields that were named are returned", {
  expect_identical(
    check_fields(phenotype = "Older vs Younger", description = NULL),
    list(phenotype = "Older vs Younger")
  )
})

test_that("a field outside the editable set is refused by name", {
  expect_error(check_fields(signature_name = "x"), "signature_name")
  expect_error(check_fields(organism = "Homo sapiens"), "organism")
})

test_that("text values are trimmed", {
  expect_identical(check_fields(phenotype = "  Older vs Younger ")$phenotype, "Older vs Younger")
})

test_that("phenotype, sample_type and platform cannot be empty or missing", {
  for(field in c("phenotype", "sample_type", "platform")){
    expect_error(do.call(check_fields, stats::setNames(list(""), field)), field)
    expect_error(do.call(check_fields, stats::setNames(list("   "), field)), field)
    expect_error(do.call(check_fields, stats::setNames(list(NA), field)), field)
    expect_error(do.call(check_fields, stats::setNames(list(c("a", "b")), field)), field)
    expect_error(do.call(check_fields, stats::setNames(list(1), field)), field)
  }
})

test_that("description and cutoff_description take one string", {
  expect_identical(check_fields(description = "A longer text")$description, "A longer text")
  expect_error(check_fields(description = c("a", "b")), "description")
  expect_error(check_fields(cutoff_description = list("a")), "cutoff_description")
})

test_that("keywords and covariates are joined the way an upload stores them", {
  expect_identical(check_fields(keywords = c("aging", " longevity "))$keywords, "aging, longevity")
  expect_identical(check_fields(covariates = c("sex", "batch"))$covariates, "sex, batch")
  expect_identical(check_fields(keywords = "aging,longevity")$keywords, "aging,longevity")
  expect_error(check_fields(keywords = c("aging", NA)), "keywords")
  expect_error(check_fields(keywords = c("aging", "")), "keywords")
})

test_that("PMID and year must be whole numbers", {
  expect_identical(check_fields(PMID = 12345678)$PMID, "12345678")
  expect_identical(check_fields(year = "2023")$year, "2023")
  expect_error(check_fields(PMID = "PMC123"), "PMID")
  expect_error(check_fields(year = 2023.5), "year")
  expect_error(check_fields(year = c(2022, 2023)), "year")
  expect_error(check_fields(year = -5), "year")
})

test_that("NA clears an optional field", {
  cleared <- check_fields(description = NA, keywords = NA, PMID = NA, year = NA)
  expect_true(all(vapply(cleared, is.na, logical(1))))
  expect_true(all(vapply(cleared, is.character, logical(1))))
})

# The UPDATE statement ####

test_that("the statement sets only the named columns for one signature", {
  expect_identical(
    update_sql(42, list(phenotype_id = 7, keywords = "aging,longevity")),
    "UPDATE signatures SET phenotype_id = '7', keywords = 'aging,longevity' WHERE signature_id = '42'"
  )
})

test_that("values are quoted, including quotes and injection attempts", {
  expect_identical(
    update_sql(42, list(description = "Alzheimer's'; DROP TABLE signatures; --")),
    "UPDATE signatures SET description = 'Alzheimer''s''; DROP TABLE signatures; --' WHERE signature_id = '42'"
  )
  expect_identical(
    update_sql("42 OR 1=1", list(year = "2023")),
    "UPDATE signatures SET year = '2023' WHERE signature_id = '42 OR 1=1'"
  )
})

test_that("a missing value becomes SQL NULL, not the string 'NA'", {
  expect_identical(
    update_sql(42, list(PMID = NA_character_)),
    "UPDATE signatures SET PMID = NULL WHERE signature_id = '42'"
  )
})

test_that("columns that must never change cannot reach the statement", {
  for(column in c("signature_name", "organism_id", "type", "assay_type", "user_name", "visibility", "signature_hashkey", "has_difexp", "keywords = 'x', user_name")){
    expect_error(update_sql(42, stats::setNames(list("x"), column)), "cannot be updated")
  }
  expect_error(update_sql(42, list()), "No columns")
  expect_error(update_sql(c(1, 2), list(year = "2023")), "signature_id")
})

# The phenotype rule for two group signatures ####

test_that("a phenotype matches when it reads '<A> vs <B>' for the two group labels", {
  expect_true(matches_labels("Older vs Younger", c("Older", "Younger")))
  expect_true(matches_labels("Older vs Younger", c("Younger", "Older")))
  expect_true(matches_labels(" Older vs Younger ", c("Older ", "Younger")))
})

test_that("anything else does not match", {
  expect_false(matches_labels("Aging", c("Older", "Younger")))
  expect_false(matches_labels("older vs younger", c("Older", "Younger")))
  expect_false(matches_labels("Older versus Younger", c("Older", "Younger")))
  expect_false(matches_labels("Older vs Younger", c("Old", "Young")))
  expect_false(matches_labels("Older vs Younger", c("Older", "Younger", "Middle")))
  expect_false(matches_labels("Older vs Older", "Older"))
  expect_false(matches_labels("Older vs Younger", character()))
})

# A phenotype the database already holds under different letter case ####
# The phenotypes table compares without regard to case, so 'arecoline vs PBS'
# and 'Arecoline vs PBS' are one row. Pointing the signature at that row would
# report success while the stored text stayed as it was.

row_action <- function(...) SigRepo:::phenotype_row_action(...)

test_that("a phenotype that is not stored yet is added", {
  expect_identical(row_action(stored = character(), asked = "Arecoline vs PBS", other_signatures = 0), "add")
})

test_that("a phenotype stored with exactly this text is used as it is", {
  expect_identical(row_action(stored = "Arecoline vs PBS", asked = "Arecoline vs PBS", other_signatures = 12), "use")
})

test_that("a stored phenotype that differs only by case is renamed when no other signature uses it", {
  expect_identical(row_action(stored = "arecoline vs PBS", asked = "Arecoline vs PBS", other_signatures = 0), "rename")
})

test_that("a stored phenotype that differs only by case is refused when other signatures use it", {
  expect_identical(row_action(stored = "arecoline vs PBS", asked = "Arecoline vs PBS", other_signatures = 3), "refuse")
})
