#' @title updateSignatureMetadata
#' @description Correct the descriptive fields of a signature that is already
#' in the database, without replacing the signature. Only the fields you name
#' are changed. The signature's features, its difexp table, its name, organism,
#' direction type, assay type, owner and visibility are never touched, so this
#' is the function to use when a phenotype, a description or a keyword list
#' needs fixing. To change the features or the difexp table, use
#' updateSignature().
#'
#' Only the signature's owner (the user who uploaded it) or an admin can update
#' its metadata, the same rule as updateSignature().
#'
#' The change is made in one database transaction: if anything fails, nothing
#' is changed.
#'
#' @details
#' \code{phenotype}, \code{sample_type} and \code{platform} are looked up as they are when a
#' signature is uploaded. A phenotype that is not in the database yet is added.
#' A sample type or platform that is not in the database is an error; see
#' searchSampleType() and searchPlatform() for the values available. Lookups
#' ignore case, so a phenotype that differs from an existing one only by case
#' resolves to the existing one.
#'
#' For a \code{bi-directional} signature the phenotype is expected to read
#' \code{<A> vs <B>}, where A and B are the signature's two group labels. A new
#' phenotype that does not is still saved, with a warning.
#'
#' The signature's hash key is built from its name and its owner, neither of
#' which this function can change, so the hash key and the difexp table stored
#' under it stay as they are.
#'
#' @param conn_handler An R object obtained from SigRepo::newConnhandler() (required)
#' @param signature_id Database ID of the signature to be updated (required)
#' @param phenotype The new phenotype, e.g. \code{"Older vs Younger"}.
#' @param description The new description. \code{NA} clears it.
#' @param keywords The new keywords, as a character vector or one comma
#' separated string. They replace the stored keywords. \code{NA} clears them.
#' @param covariates The new covariates, as a character vector or one comma
#' separated string. They replace the stored covariates. \code{NA} clears them.
#' @param cutoff_description The new cutoff description. \code{NA} clears it.
#' @param PMID The new PubMed ID, a whole number. \code{NA} clears it.
#' @param year The new year, a whole number. \code{NA} clears it.
#' @param sample_type The new sample type. Must exist in the database.
#' @param platform The new platform. Must exist in the database.
#' @param verbose Logical; whether or not to print the diagnostic messages.
#' Defaults to 'TRUE'.
#'
#' @return Invisibly, a data frame with one row: \code{signature_id},
#' \code{signature_name}, and for every field that was named a \code{<field>_before} and
#' a \code{<field>_after} column holding the stored value before and after the
#' update.
#'
#' @examples
#'
#' \dontrun{
#'
#' # Create a connection handler
#' conn_handler <- SigRepo::newConnHandler(
#'   dbname = "sigrepo",
#'   host = "sigrepo.org",
#'   port = 3306,
#'   user = "your_username",
#'   password = "your_password"
#' )
#'
#' # Correct the phenotype and the keywords of a signature
#' changes <- SigRepo::updateSignatureMetadata(
#'   conn_handler = conn_handler,
#'   signature_id = 20,
#'   phenotype = "Older vs Younger",
#'   keywords = c("aging", "longevity")
#' )
#'
#' # What was stored before, and what is stored now
#' changes
#'
#' }
#'
#' @seealso \code{\link{updateSignature}} to replace a signature's features or difexp
#' table.
#'
#' @export
updateSignatureMetadata <- function(
    conn_handler = NULL,
    signature_id,
    phenotype = NULL,
    description = NULL,
    keywords = NULL,
    covariates = NULL,
    cutoff_description = NULL,
    PMID = NULL,
    year = NULL,
    sample_type = NULL,
    platform = NULL,
    verbose = TRUE
){

  # Whether to print the diagnostic messages
  SigRepo::print_messages(verbose = verbose)

  # Check the arguments before a connection is opened ####
  signature_id <- base::unique(signature_id)

  if(!base::length(signature_id) == 1 || base::all(signature_id %in% c(NA, ""))){
    base::stop("'signature_id' must have a length of 1 and cannot be empty.\n")
  }

  fields <- check_signature_metadata_fields(
    base::list(
      phenotype = phenotype,
      description = description,
      keywords = keywords,
      covariates = covariates,
      cutoff_description = cutoff_description,
      PMID = PMID,
      year = year,
      sample_type = sample_type,
      platform = platform
    )
  )

  # Establish user connection ###
  conn <- SigRepo::conn_init(conn_handler)
  on.exit(conn_close(conn), add = TRUE)

  # Check user connection and permission ####
  conn_info <- SigRepo::checkPermissions(
    conn = conn,
    action_type = "UPDATE",
    required_role = "editor"
  )

  # Get user_role ####
  user_role <- conn_info$user_role[1]

  # Get user_name ####
  user_name <- conn_info$user[1]

  # Check if signature exists ####
  signature_tbl <- SigRepo::lookup_table_sql(
    conn = conn,
    db_table_name = "signatures",
    return_var = "*",
    filter_coln_var = "signature_id",
    filter_coln_val = base::list("signature_id" = signature_id),
    check_db_table = TRUE
  )

  if(base::nrow(signature_tbl) == 0){
    base::stop(base::sprintf("There is no signature_id = '%s' in the 'signatures' table of the SigRepo database.\n", signature_id))
  }

  # Only the owner (the user who uploaded the signature) or an admin can update
  # it, the same rule as updateSignature() (#214) ####
  if(user_role != "admin" && !base::identical(signature_tbl$user_name[1], user_name)){
    base::stop(base::sprintf("User = '%s' does not have the permission to update signature_id = '%s' in the SigRepo database. Only its owner or an admin can update a signature.\n", user_name, signature_id))
  }

  # The values to write, keyed by column of the signatures table ####
  values <- fields[base::setdiff(base::names(fields), c("phenotype", "sample_type", "platform"))]

  # Look up platform id. An unknown platform is an error, as on upload ####
  if("platform" %in% base::names(fields)){
    platform_id_tbl <- SigRepo::lookup_table_sql(
      conn = conn,
      db_table_name = "platforms",
      return_var = "platform_id",
      filter_coln_var = "platform",
      filter_coln_val = base::list("platform" = fields$platform),
      check_db_table = TRUE
    )
    if(base::nrow(platform_id_tbl) == 0){
      SigRepo::showPlatformErrorMessage(
        db_table_name = "platforms",
        unknown_values = fields$platform
      )
    }
    values$platform_id <- platform_id_tbl$platform_id[1]
  }

  # Look up sample_type id. An unknown sample type is an error, as on upload ####
  if("sample_type" %in% base::names(fields)){
    sample_type_tbl <- SigRepo::lookup_table_sql(
      conn = conn,
      db_table_name = "sample_types",
      return_var = "sample_type_id",
      filter_coln_var = "sample_type",
      filter_coln_val = base::list("sample_type" = fields$sample_type),
      check_db_table = TRUE
    )
    if(base::nrow(sample_type_tbl) == 0){
      SigRepo::showSampleTypeErrorMessage(
        db_table_name = "sample_types",
        unknown_values = fields$sample_type
      )
    }
    values$sample_type_id <- sample_type_tbl$sample_type_id[1]
  }

  # A two group signature's phenotype should read '<A> vs <B>' for its two
  # group labels. Warn and carry on: the hard check belongs to upload ####
  if("phenotype" %in% base::names(fields) && base::grepl("bi-directional", signature_tbl$type[1], fixed = TRUE)){
    group_labels <- DBI::dbGetQuery(
      conn = conn,
      statement = base::paste0(
        "SELECT DISTINCT group_label FROM signature_feature_set WHERE signature_id = ",
        DBI::dbQuoteString(conn, base::as.character(signature_id))
      )
    )$group_label
    if(!phenotype_matches_group_labels(fields$phenotype, group_labels)){
      base::warning(
        base::sprintf(
          "phenotype = '%s' does not read '<A> vs <B>' for the group labels of signature_id = '%s' (%s). The phenotype is updated anyway.\n",
          fields$phenotype, signature_id, base::paste0("'", group_labels, "'", collapse = ", ")
        ),
        call. = FALSE
      )
    }
  }

  # Everything below is one transaction: a phenotype or keyword that has to be
  # added, and the update itself, are committed together or not at all ####
  query <- function(statement) base::suppressWarnings(DBI::dbGetQuery(conn = conn, statement = statement))
  quote_string <- function(x) base::as.character(DBI::dbQuoteString(conn, base::as.character(x)))

  # The row as stored, with its lookups resolved to text
  read_signature <- function(lock = FALSE){
    query(base::paste0(
      "SELECT s.*, p.phenotype, pl.platform, st.sample_type ",
      "FROM signatures s ",
      "LEFT JOIN phenotypes p ON p.phenotype_id = s.phenotype_id ",
      "LEFT JOIN platforms pl ON pl.platform_id = s.platform_id ",
      "LEFT JOIN sample_types st ON st.sample_type_id = s.sample_type_id ",
      "WHERE s.signature_id = ", quote_string(signature_id),
      if(lock) " FOR UPDATE" else ""
    ))
  }

  DBI::dbBegin(conn)

  changes <- base::tryCatch({

    before <- read_signature(lock = TRUE)

    if(base::nrow(before) != 1){
      base::stop(base::sprintf("signature_id = '%s' is no longer in the 'signatures' table of the SigRepo database.\n", signature_id))
    }

    # Look up phenotype id. A new phenotype is added, as on upload ####
    if("phenotype" %in% base::names(fields)){
      phenotype_statement <- base::paste0("SELECT phenotype_id FROM phenotypes WHERE phenotype = ", quote_string(fields$phenotype))
      phenotype_id_tbl <- query(phenotype_statement)
      if(base::nrow(phenotype_id_tbl) == 0){
        query(base::paste0("INSERT INTO phenotypes (phenotype) VALUES (", quote_string(fields$phenotype), ")"))
        phenotype_id_tbl <- query(phenotype_statement)
      }
      values$phenotype_id <- phenotype_id_tbl$phenotype_id[1]
    }

    # Add keywords that are not in the keywords table yet, as on upload ####
    if("keywords" %in% base::names(fields) && !base::is.na(fields$keywords)){
      keyword_list <- base::unique(base::trimws(base::strsplit(fields$keywords, split = ",", fixed = TRUE)[[1]]))
      known_keywords <- query(base::paste0(
        "SELECT keyword FROM keywords WHERE keyword IN (", base::paste0(quote_string(keyword_list), collapse = ", "), ")"
      ))$keyword
      new_keywords <- keyword_list[!base::tolower(keyword_list) %in% base::tolower(known_keywords)]
      new_keywords <- new_keywords[!base::duplicated(base::tolower(new_keywords))]
      if(base::length(new_keywords) > 0){
        query(base::paste0(
          "INSERT INTO keywords (keyword) VALUES ", base::paste0("(", quote_string(new_keywords), ")", collapse = ", ")
        ))
      }
    }

    # Update the named columns of this one signature ####
    query(build_signature_metadata_update_sql(conn = conn, signature_id = signature_id, values = values))

    after <- read_signature()

    DBI::dbCommit(conn)

    # One row: each named field before and after ####
    changes <- base::data.frame(
      signature_id = before$signature_id[1],
      signature_name = before$signature_name[1],
      stringsAsFactors = FALSE
    )
    for(field in base::names(fields)){
      changes[[base::paste0(field, "_before")]] <- before[[field]][1]
      changes[[base::paste0(field, "_after")]] <- after[[field]][1]
    }
    changes

  }, error = function(e){
    # Undo everything done since dbBegin()
    base::tryCatch(DBI::dbRollback(conn), error = function(e2) NULL)
    base::stop(
      base::sprintf("signature_id = '%s' was not updated; nothing has been changed.\n", signature_id),
      base::conditionMessage(e), "\n",
      call. = FALSE
    )
  })

  # Return message
  SigRepo::verbose(base::sprintf("The metadata of signature_id = '%s' has been updated: %s.\n", signature_id, base::paste0(base::names(fields), collapse = ", ")))

  base::invisible(changes)

}

# The fields updateSignatureMetadata() can change. Everything else in the
# signatures table is either derived from the features and the difexp table,
# or part of the signature's identity (name, owner, hash key).
signature_metadata_fields <- c(
  "phenotype", "description", "keywords", "covariates", "cutoff_description",
  "PMID", "year", "sample_type", "platform"
)

# The columns of the signatures table those fields are stored in.
signature_metadata_columns <- c(
  "phenotype_id", "description", "keywords", "covariates", "cutoff_description",
  "PMID", "year", "sample_type_id", "platform_id"
)

#' Check the fields given to updateSignatureMetadata()
#'
#' @param fields A named list of the field arguments; NULL means "not given".
#' @return A named list holding only the fields that were given, each as one
#'   trimmed string. `NA_character_` means "clear this field" and is only
#'   accepted for the fields the database allows to be empty.
#' @noRd
check_signature_metadata_fields <- function(fields){

  unknown <- base::setdiff(base::names(fields), signature_metadata_fields)
  if(base::length(unknown) > 0){
    base::stop(base::sprintf(
      "updateSignatureMetadata() cannot change: %s. The fields it can change are: %s.\n",
      base::paste0("'", unknown, "'", collapse = ", "), base::paste0(signature_metadata_fields, collapse = ", ")
    ))
  }

  fields <- fields[!base::vapply(fields, base::is.null, base::logical(1))]

  if(base::length(fields) == 0){
    base::stop(base::sprintf("At least one of the following must be provided: %s.\n", base::paste0(signature_metadata_fields, collapse = ", ")))
  }

  is_clear <- function(x) base::is.atomic(x) && base::length(x) == 1 && base::is.na(x)

  check_field <- function(field, value){

    # Required by the database: one non-empty string ####
    if(field %in% c("phenotype", "sample_type", "platform")){
      if(!base::is.character(value) || base::length(value) != 1 || base::is.na(value) || base::trimws(value) == ""){
        base::stop(base::sprintf("'%s' must be one non-empty character string.\n", field))
      }
      return(base::trimws(value))
    }

    if(is_clear(value)) return(NA_character_)

    # One string ####
    if(field %in% c("description", "cutoff_description")){
      if(!base::is.character(value) || base::length(value) != 1){
        base::stop(base::sprintf("'%s' must be one character string, or NA to clear it.\n", field))
      }
      return(base::trimws(value))
    }

    # A vector is joined with ", ", which is how OmicSignature hands keywords
    # and covariates to an upload; one string is stored as given ####
    if(field %in% c("keywords", "covariates")){
      if(!base::is.character(value) || base::anyNA(value) || base::any(base::trimws(value) == "")){
        base::stop(base::sprintf("'%s' must be a character vector without empty values, or NA to clear it.\n", field))
      }
      return(base::paste0(base::trimws(value), collapse = ", "))
    }

    # Integer columns ####
    if(field %in% c("PMID", "year")){
      if(!base::is.atomic(value) || base::length(value) != 1 || !base::grepl("^[0-9]+$", base::trimws(base::format(value, scientific = FALSE)))){
        base::stop(base::sprintf("'%s' must be one whole number, or NA to clear it.\n", field))
      }
      return(base::trimws(base::format(value, scientific = FALSE)))
    }

  }

  base::mapply(check_field, base::names(fields), fields, SIMPLIFY = FALSE)

}

#' Build the UPDATE statement updateSignatureMetadata() sends
#'
#' Column names come from a fixed list, so a column that must never change
#' (name, owner, visibility, hash key, the difexp counters) cannot reach the
#' statement. Every value, the signature id included, goes through
#' DBI::dbQuoteString(); NA becomes SQL NULL.
#'
#' @param conn A DBI connection (or DBI::ANSI()) used to quote values.
#' @param signature_id The one signature to update.
#' @param values A named list of column = value for the signatures table.
#' @return The statement as one string.
#' @noRd
build_signature_metadata_update_sql <- function(conn, signature_id, values){

  if(base::length(signature_id) != 1 || base::is.na(signature_id)){
    base::stop("'signature_id' must have a length of 1 and cannot be empty.\n")
  }

  if(base::length(values) == 0){
    base::stop("No columns to update.\n")
  }

  refused <- base::setdiff(base::names(values), signature_metadata_columns)
  if(base::length(refused) > 0 || base::is.null(base::names(values))){
    base::stop(base::sprintf("The following columns of the 'signatures' table cannot be updated: %s.\n", base::paste0("'", refused, "'", collapse = ", ")))
  }

  # Keep the order of the signatures table, whatever order the values came in
  values <- values[base::intersect(signature_metadata_columns, base::names(values))]

  quoted <- base::vapply(
    values,
    function(value) base::as.character(DBI::dbQuoteString(conn, base::as.character(value[1]))),
    base::character(1)
  )

  base::sprintf(
    "UPDATE signatures SET %s WHERE signature_id = %s",
    base::paste0(base::names(values), " = ", quoted, collapse = ", "),
    base::as.character(DBI::dbQuoteString(conn, base::as.character(signature_id)))
  )

}

#' Does a phenotype read '<A> vs <B>' for a signature's two group labels?
#'
#' Either order is accepted here, because the stored labels do not say which
#' group is the treatment. Case matters; surrounding whitespace does not.
#'
#' @param phenotype One phenotype string.
#' @param group_labels The signature's distinct group labels.
#' @return TRUE or FALSE.
#' @noRd
phenotype_matches_group_labels <- function(phenotype, group_labels){

  group_labels <- base::unique(base::trimws(base::as.character(group_labels)))
  group_labels <- group_labels[!group_labels %in% c(NA, "")]

  if(base::length(group_labels) != 2) return(FALSE)

  base::trimws(phenotype) %in% c(
    base::paste(group_labels[1], "vs", group_labels[2]),
    base::paste(group_labels[2], "vs", group_labels[1])
  )

}
