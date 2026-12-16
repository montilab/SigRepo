# Database-backed tests for updateSignatureMetadata() (#292). They upload and
# delete a signature, so they only run against a test stack (CI's ephemeral
# one, or the local Docker stack via SIGREPO_TEST_*), never production.

metadata_test_conn <- function(){
  test_conn <- test_database_conn()
  testthat::skip_if(
    test_conn$host %in% c("sigrepo.org", "142.93.67.157"),
    "refusing to run database tests against production at sigrepo.org / 142.93.67.157"
  )
  test_conn
}

metadata_db_query <- function(test_conn, sql){
  conn <- SigRepo::conn_init(conn_handler = test_conn)
  on.exit(base::suppressWarnings(DBI::dbDisconnect(conn)), add = TRUE)
  base::suppressWarnings(DBI::dbGetQuery(conn, sql))
}

# Uploads the transcriptomics fixture (bi-directional, group labels
# 'MYC Reduce' and 'WT') under a unique name and returns its id.
upload_metadata_fixture <- function(test_conn){
  fixture <- base::readRDS(testthat::test_path("test_data", "test_data_transcriptomics.rds"))
  metadata <- fixture$metadata
  metadata$signature_name <- base::paste0("test_metadata_update_", base::format(base::Sys.time(), "%Y%m%d%H%M%S"), "_", base::sample.int(1e6, 1))
  sig <- OmicSignature::OmicSignature$new(metadata = metadata, signature = fixture$signature, difexp = fixture$difexp, print_message = FALSE)
  id <- SigRepo::addSignature(conn_handler = test_conn, omic_signature = sig, return_signature_id = TRUE, verbose = FALSE)
  if(base::is.null(id) || base::length(id) != 1 || !base::grepl("^[0-9]+$", base::as.character(id))){
    testthat::skip("the test database could not accept the signature (reference features missing)")
  }
  base::as.integer(id)
}

signature_row <- function(test_conn, id) metadata_db_query(test_conn, base::sprintf("SELECT * FROM signatures WHERE signature_id = %d", id))
feature_rows <- function(test_conn, id) metadata_db_query(test_conn, base::sprintf("SELECT * FROM signature_feature_set WHERE signature_id = %d ORDER BY sig_feature_hashkey", id))

test_that("updateSignatureMetadata changes only the named fields and leaves features and difexp alone", {
  test_conn <- metadata_test_conn()

  # Phenotypes this test may add (the upload adds the fixture's, the legacy
  # step below may add 'Myc_reduce'); take them out again afterwards where the
  # test account is allowed to (deletePhenotype() needs an admin). The checks
  # come before the upload, the cleanups after the signature's deletion.
  phenotype_absent <- function(p) base::nrow(metadata_db_query(test_conn, base::sprintf("SELECT 1 FROM phenotypes WHERE phenotype = '%s'", p))) == 0
  rule_is_new <- phenotype_absent("MYC Reduce vs WT")
  legacy_is_new <- phenotype_absent("Myc_reduce")

  id <- upload_metadata_fixture(test_conn)
  on.exit(base::try(SigRepo::deleteSignature(conn_handler = test_conn, signature_id = id, verbose = FALSE), silent = TRUE), add = TRUE)
  on.exit(if(rule_is_new) base::try(SigRepo::deletePhenotype(conn_handler = test_conn, phenotype = "MYC Reduce vs WT", verbose = FALSE), silent = TRUE), add = TRUE)
  on.exit(if(legacy_is_new) base::try(SigRepo::deletePhenotype(conn_handler = test_conn, phenotype = "Myc_reduce", verbose = FALSE), silent = TRUE), add = TRUE)

  # The upload now has to follow the phenotype rule (#291), so give the
  # signature the free text phenotype a legacy stored signature carries.
  base::suppressWarnings(SigRepo::updateSignatureMetadata(conn_handler = test_conn, signature_id = id, phenotype = "Myc_reduce", verbose = FALSE))

  row_before <- signature_row(test_conn, id)
  features_before <- feature_rows(test_conn, id)
  object_before <- SigRepo::getSignature(conn_handler = test_conn, signature_id = id, verbose = FALSE)[[1]]

  # Reads '<A> vs <B>' for the fixture's two group labels, so no warning
  changes <- expect_no_warning(
    SigRepo::updateSignatureMetadata(
      conn_handler = test_conn,
      signature_id = id,
      phenotype = "MYC Reduce vs WT",
      keywords = c("Myc", "haploinsufficiency"),
      verbose = FALSE
    )
  )

  expect_equal(base::nrow(changes), 1)
  expect_equal(changes$phenotype_before, "Myc_reduce")
  expect_equal(changes$phenotype_after, "MYC Reduce vs WT")
  expect_equal(changes$keywords_after, "Myc, haploinsufficiency")

  found <- SigRepo::searchSignature(conn_handler = test_conn, signature_id = id, verbose = FALSE)
  expect_equal(found$phenotype, "MYC Reduce vs WT")
  expect_equal(found$keywords, "Myc, haploinsufficiency")

  row_after <- signature_row(test_conn, id)
  unchanged <- base::setdiff(base::colnames(row_before), c("phenotype_id", "keywords"))
  expect_identical(row_after[unchanged], row_before[unchanged])
  expect_identical(feature_rows(test_conn, id), features_before)

  object_after <- SigRepo::getSignature(conn_handler = test_conn, signature_id = id, verbose = FALSE)[[1]]
  expect_equal(object_after$metadata$phenotype, "MYC Reduce vs WT")
  expect_identical(object_after$signature, object_before$signature)
  expect_identical(object_after$difexp, object_before$difexp)
})

test_that("updateSignatureMetadata warns when a two group phenotype does not match the group labels", {
  test_conn <- metadata_test_conn()
  legacy_is_new <- base::nrow(metadata_db_query(test_conn, "SELECT 1 FROM phenotypes WHERE phenotype = 'Myc_reduce'")) == 0
  id <- upload_metadata_fixture(test_conn)
  on.exit(base::try(SigRepo::deleteSignature(conn_handler = test_conn, signature_id = id, verbose = FALSE), silent = TRUE), add = TRUE)
  on.exit(if(legacy_is_new) base::try(SigRepo::deletePhenotype(conn_handler = test_conn, phenotype = "Myc_reduce", verbose = FALSE), silent = TRUE), add = TRUE)

  expect_warning(
    SigRepo::updateSignatureMetadata(conn_handler = test_conn, signature_id = id, phenotype = "Myc_reduce", verbose = FALSE),
    "does not read '<A> vs <B>'"
  )
  expect_equal(SigRepo::searchSignature(conn_handler = test_conn, signature_id = id, verbose = FALSE)$phenotype, "Myc_reduce")
})

test_that("a failing updateSignatureMetadata changes nothing", {
  test_conn <- metadata_test_conn()
  id <- upload_metadata_fixture(test_conn)
  on.exit(base::try(SigRepo::deleteSignature(conn_handler = test_conn, signature_id = id, verbose = FALSE), silent = TRUE), add = TRUE)

  row_before <- signature_row(test_conn, id)
  new_phenotype <- base::paste0("rolled back ", base::sample.int(1e6, 1), " vs nothing")

  # The new phenotype is inserted inside the transaction, then the year
  # overflows its INT column and the UPDATE fails.
  expect_error(
    base::suppressWarnings(SigRepo::updateSignatureMetadata(
      conn_handler = test_conn,
      signature_id = id,
      phenotype = new_phenotype,
      description = "must not be saved",
      year = 99999999999,
      verbose = FALSE
    )),
    "nothing has been changed"
  )
  expect_identical(signature_row(test_conn, id), row_before)
  expect_equal(base::nrow(metadata_db_query(test_conn, base::sprintf("SELECT 1 FROM phenotypes WHERE phenotype = '%s'", new_phenotype))), 0)

  # Unknown lookups are errors that name the value, before anything is written
  expect_error(
    SigRepo::updateSignatureMetadata(conn_handler = test_conn, signature_id = id, description = "must not be saved", platform = "no such platform", verbose = FALSE),
    "no such platform"
  )
  expect_error(
    SigRepo::updateSignatureMetadata(conn_handler = test_conn, signature_id = id, description = "must not be saved", sample_type = "no such sample type", verbose = FALSE),
    "no such sample type"
  )
  expect_identical(signature_row(test_conn, id), row_before)
})

phenotype_text <- function(test_conn, id) metadata_db_query(test_conn, base::sprintf(
  "SELECT p.phenotype FROM signatures s JOIN phenotypes p ON p.phenotype_id = s.phenotype_id WHERE s.signature_id = %d", id
))$phenotype

test_that("a phenotype change that differs only by letter case is applied", {
  test_conn <- metadata_test_conn()
  id <- upload_metadata_fixture(test_conn)
  on.exit(base::try(SigRepo::deleteSignature(conn_handler = test_conn, signature_id = id, verbose = FALSE), silent = TRUE), add = TRUE)

  # A phenotype only this signature uses, in lower case first
  tag <- base::sample.int(1e6, 1)
  lower <- base::sprintf("casetest%d vs wt", tag)
  proper <- base::sprintf("CaseTest%d vs WT", tag)
  on.exit(base::try(SigRepo::deletePhenotype(conn_handler = test_conn, phenotype = proper, verbose = FALSE), silent = TRUE), add = TRUE)

  base::suppressWarnings(SigRepo::updateSignatureMetadata(conn_handler = test_conn, signature_id = id, phenotype = lower, verbose = FALSE))
  expect_identical(phenotype_text(test_conn, id), lower)

  changes <- base::suppressWarnings(SigRepo::updateSignatureMetadata(conn_handler = test_conn, signature_id = id, phenotype = proper, verbose = FALSE))

  expect_identical(changes$phenotype_before, lower)
  expect_identical(changes$phenotype_after, proper)
  expect_identical(phenotype_text(test_conn, id), proper)
  # The row was renamed, not duplicated
  expect_equal(metadata_db_query(test_conn, base::sprintf("SELECT COUNT(*) AS n FROM phenotypes WHERE phenotype = '%s'", proper))$n, 1)
})

test_that("a case only phenotype change is refused when other signatures share the phenotype", {
  test_conn <- metadata_test_conn()
  id <- upload_metadata_fixture(test_conn)
  on.exit(base::try(SigRepo::deleteSignature(conn_handler = test_conn, signature_id = id, verbose = FALSE), silent = TRUE), add = TRUE)
  other_id <- upload_metadata_fixture(test_conn)
  on.exit(base::try(SigRepo::deleteSignature(conn_handler = test_conn, signature_id = other_id, verbose = FALSE), silent = TRUE), add = TRUE)

  # Both uploads carry the fixture's phenotype, 'MYC Reduce vs WT'
  row_before <- signature_row(test_conn, id)
  expect_identical(phenotype_text(test_conn, id), "MYC Reduce vs WT")

  expect_error(
    base::suppressWarnings(SigRepo::updateSignatureMetadata(conn_handler = test_conn, signature_id = id, phenotype = "myc reduce vs wt", verbose = FALSE)),
    "differs only by letter case"
  )
  expect_identical(signature_row(test_conn, id), row_before)
  expect_identical(phenotype_text(test_conn, id), "MYC Reduce vs WT")
  expect_identical(phenotype_text(test_conn, other_id), "MYC Reduce vs WT")
})
