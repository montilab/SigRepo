# Offline checks for the phenotype rule (#291): a bi-directional signature's
# phenotype is "<treatment> vs <control>", built from its two group_label
# values, with positive scores on the treatment. No database connection.

phenotype_rule_sig <- function(phenotype = "Old vs Young",
                               type = "bi-directional",
                               labels = c("Old", "Old", "Young", "Young"),
                               score = c(2, 1, -1, -2)) {
  signature <- base::data.frame(
    probe_id = base::paste0("p", base::seq_along(labels)),
    feature_name = base::paste0("ENSG", base::seq_along(labels)),
    stringsAsFactors = FALSE
  )
  if (!base::is.null(score)) signature$score <- score
  signature$group_label <- base::factor(labels)

  metadata <- base::list(
    signature_name = "phenotype_rule_sig",
    organism = "Homo sapiens",
    type = type,
    assay_type = "transcriptomics",
    phenotype = phenotype
  )
  if (type == "categorical") metadata$category_num <- base::length(base::unique(labels))

  OmicSignature::OmicSignature$new(metadata = metadata, signature = signature, print_message = FALSE)
}

test_that("a bi-directional signature whose phenotype is '<treatment> vs <control>' is accepted", {
  expect_no_error(SigRepo::checkOmicSignature(phenotype_rule_sig()))
  expect_true(SigRepo:::checkPhenotypeRule(
    phenotype = "Old vs Young",
    type = "bi-directional",
    signature = phenotype_rule_sig()$signature
  ))
})

test_that("the type is matched the way checkSignatureType() matches it", {
  expect_error(
    SigRepo:::checkPhenotypeRule("Aging", " Bi-Directional ", phenotype_rule_sig()$signature),
    "Old vs Young", fixed = TRUE
  )
})

test_that("a wrong separator is rejected and the error shows the phenotype to paste", {
  for (phenotype in c("Old vs. Young", "Old versus Young", "Old_vs_Young", "Old  vs  Young", "Old VS Young", "Old vs Young ")) {
    expect_error(
      SigRepo::checkOmicSignature(phenotype_rule_sig(phenotype = phenotype)),
      "Expected: 'Old vs Young'", fixed = TRUE
    )
  }
})

test_that("descriptive text is rejected, and the error quotes what was found", {
  err <- expect_error(
    SigRepo::checkOmicSignature(phenotype_rule_sig(phenotype = "Aging")),
    "Expected: 'Old vs Young'", fixed = TRUE
  )
  expect_match(base::conditionMessage(err), "Found:    'Aging'", fixed = TRUE)

  expect_error(
    SigRepo::checkOmicSignature(phenotype_rule_sig(phenotype = "Old versus Young response in human blood")),
    "Expected: 'Old vs Young'", fixed = TRUE
  )
})

test_that("the group with positive scores goes first", {
  # Labels are right but in the wrong order for the score signs.
  expect_error(
    SigRepo::checkOmicSignature(phenotype_rule_sig(phenotype = "Young vs Old")),
    "Expected: 'Old vs Young'", fixed = TRUE
  )

  # Same phenotype, scores flipped: now Young carries the positive scores.
  expect_no_error(
    SigRepo::checkOmicSignature(phenotype_rule_sig(phenotype = "Young vs Old", score = c(-2, -1, 1, 2)))
  )
})

test_that("labels that do not follow the score sign are rejected", {
  err <- expect_error(
    SigRepo::checkOmicSignature(
      phenotype_rule_sig(labels = c("Old", "Young", "Young", "Old"), score = c(2, 1, -1, -2))
    ),
    "score sign"
  )
  expect_match(base::conditionMessage(err), "'Old', 'Young'", fixed = TRUE)
})

test_that("rows with a zero or NA score are ignored", {
  expect_no_error(
    SigRepo::checkOmicSignature(
      phenotype_rule_sig(labels = c("Old", "Young", "Young", "Old"), score = c(2, 0, -1, NA))
    )
  )
})

test_that("scores of one sign only still order the phenotype", {
  sig <- phenotype_rule_sig(labels = c("Old", "Old", "Young", "Young"), score = c(2, 1, 0, 0))
  expect_no_error(SigRepo::checkOmicSignature(sig))

  sig <- phenotype_rule_sig(phenotype = "Young vs Old", labels = c("Old", "Old", "Young", "Young"), score = c(2, 1, 0, 0))
  expect_error(SigRepo::checkOmicSignature(sig), "Expected: 'Old vs Young'", fixed = TRUE)
})

test_that("a bi-directional signature needs exactly two group labels", {
  expect_error(
    SigRepo::checkOmicSignature(
      phenotype_rule_sig(phenotype = "Old", labels = c("Old", "Old", "Old", "Old"), score = c(2, 1, 3, 4))
    ),
    "exactly two distinct 'group_label' values"
  )

  err <- expect_error(
    SigRepo:::checkPhenotypeRule(
      phenotype = "Old vs Young",
      type = "bi-directional",
      signature = base::data.frame(score = c(1, 2, -1), group_label = c("Old", "Middle", "Young"))
    ),
    "exactly two distinct 'group_label' values"
  )
  expect_match(base::conditionMessage(err), "found 3", fixed = TRUE)
})

test_that("without numeric scores either order of the two labels is accepted", {
  no_score <- phenotype_rule_sig(score = NULL)
  expect_no_error(SigRepo::checkOmicSignature(no_score))
  expect_no_error(SigRepo::checkOmicSignature(phenotype_rule_sig(phenotype = "Young vs Old", score = NULL)))

  # The labels and the separator are still enforced.
  err <- expect_error(
    SigRepo::checkOmicSignature(phenotype_rule_sig(phenotype = "Aging", score = NULL)),
    "'Old vs Young' or 'Young vs Old'", fixed = TRUE
  )

  # A score column that holds no numbers counts as no scores.
  expect_true(SigRepo:::checkPhenotypeRule(
    phenotype = "Young vs Old",
    type = "bi-directional",
    signature = base::data.frame(score = c("", "", ""), group_label = c("Old", "Young", "Old"))
  ))
})

test_that("uni-directional and categorical signatures are exempt", {
  uni <- phenotype_rule_sig(phenotype = "Hallmark hypoxia", type = "uni-directional", score = c(4, 3, 2, 1))
  expect_no_error(SigRepo::checkOmicSignature(uni))

  categorical <- phenotype_rule_sig(
    phenotype = "Tumour subtype",
    type = "categorical",
    labels = c("Basal", "LumA", "LumB", "Basal"),
    score = c(2, 1, -1, -2)
  )
  expect_no_error(SigRepo::checkOmicSignature(categorical))

  expect_true(SigRepo:::checkPhenotypeRule("anything", "uni-directional", base::data.frame(score = 1)))
  expect_true(SigRepo:::checkPhenotypeRule("anything", "categorical", base::data.frame(score = 1, group_label = "a")))
})

test_that("updateSignature() applies the rule to the replacement before it connects", {
  testthat::local_mocked_bindings(
    conn_init = function(...) base::stop("updateSignature() reached the database")
  )

  expect_error(
    SigRepo::updateSignature(
      conn_handler = NULL, signature_id = 1,
      omic_signature = phenotype_rule_sig(phenotype = "Aging"), verbose = FALSE
    ),
    "Expected: 'Old vs Young'", fixed = TRUE
  )

  # A valid phenotype gets past the rule, as far as the (mocked) connection.
  expect_error(
    SigRepo::updateSignature(
      conn_handler = NULL, signature_id = 1,
      omic_signature = phenotype_rule_sig(), verbose = FALSE
    ),
    "reached the database"
  )
})

test_that("the bundled example signatures follow the rule", {
  examples <- c(
    "LLFS_Aging_Gene_2023", "Myc_reduce_mice_liver_24m",
    "omic_signature_1", "omic_signature_2", "omic_signature_3", "omic_signature_4"
  )
  for (name in examples) {
    env <- base::new.env()
    utils::data(list = name, package = "SigRepo", envir = env)
    expect_no_error(SigRepo::checkOmicSignature(env[[name]]))
  }

  for (file in c("test_data_transcriptomics.rds", "test_data_transcriptomics_revised.rds")) {
    expect_no_error(SigRepo::checkOmicSignature(base::readRDS(testthat::test_path("test_data", file))))
  }
})
