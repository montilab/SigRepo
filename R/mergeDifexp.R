#' Merge the difexp tables of several signatures into matrices
#'
#' @description
#' Fetches signatures from the SigRepo database and/or takes OmicSignature
#' objects supplied directly, and lines their difexp tables up into numeric
#' matrices with one row per feature and one column per signature: one matrix
#' for each column named in \code{value_col}, for example the score and the
#' p-value. The value in each cell is that signature's value in that column
#' for that feature, and \code{NA} where the signature's difexp table has no
#' such feature. Every matrix has the same rows and columns, in the same
#' order.
#'
#' The matrices come with one metadata table describing their columns: one
#' row per signature, in column order, built from each signature's metadata.
#' Together they play the role of the assays and \code{colData} of a
#' SummarizedExperiment, but they are plain base R objects (matrices and a
#' data frame), so they can be written out and used outside R without any
#' Bioconductor dependency.
#'
#' This is the "signature compendium" shape that signature-by-signature
#' correlation, clustering, PCA and reference databases for tools such as
#' signatureSearch expect. The thresholded signature tables are not used;
#' only the full difexp tables are, since those cover every tested feature.
#'
#' Signatures are assembled the same way as in \code{compareSignatures()}:
#' ids and names are resolved with \code{searchSignature()} and fetched with
#' \code{getSignature()}, supplied objects come after them, and requests that
#' cannot be honoured are reported in a warning and left out. Columns are
#' named by the list names of supplied objects (their metadata
#' \code{signature_name} when unnamed) and by the database
#' \code{signature_name} of fetched ones.
#'
#' A difexp table often lists one feature several times, once per probe.
#' Such rows are reduced to one per feature before merging, as \code{collapse}
#' says. The row is chosen once per feature, by the first column of
#' \code{value_col} the table has, and every matrix takes its value from that
#' same row, so a feature's score and p-value always belong to the same
#' probe.
#'
#' A signature whose difexp table lacks some of the \code{value_col} columns
#' stays in the result: its column is all \code{NA} in each matrix it cannot
#' fill, and a warning names the signature and the column. Signatures without
#' a difexp table, or whose difexp table has no \code{feature_col} column or
#' none of the \code{value_col} columns, are left out with a warning naming
#' them; it is an error when that leaves nothing to merge.
#'
#' @param conn_handler An R object obtained from \code{SigRepo::newConnHandler()}.
#'   Required whenever signatures are requested by id or name.
#' @param signature_ids Database signature ids to fetch.
#' @param signature_names Database signature names to fetch.
#' @param omic_signatures An OmicSignature object, a list of OmicSignature
#'   objects, or an OmicSignatureCollection to include directly.
#' @param value_col The difexp columns to make matrices of, one matrix each,
#'   in this order. Defaults to \code{"score"}; for example
#'   \code{c("score", "p_value")} gives a score matrix and a p-value matrix
#'   over the same features and signatures. The first column also decides
#'   which row is kept for a duplicated feature (see \code{collapse}).
#' @param feature_col The difexp column holding feature identifiers, used as
#'   row names.
#' @param features \code{"union"} (the default) keeps every feature found in
#'   any table, with \code{NA} where a table lacks it; \code{"intersect"} keeps
#'   only features present in every table.
#' @param collapse How to reduce several rows of the same feature within one
#'   table to one: \code{"max_abs"} (the default) keeps the row whose first
#'   \code{value_col} value has the largest absolute size, \code{"min"} the
#'   row with the smallest value, and \code{"first"} the first row as stored;
#'   every matrix then takes its value from that row. \code{"mean"} instead
#'   averages each column over the feature's rows. Use \code{"min"} when the
#'   first column is a p-value such as \code{"p_value"} or \code{"adj_p"},
#'   where the smallest value is the most significant; \code{"max_abs"} would
#'   keep the least significant probe there.
#' @param verbose Logical; whether to print diagnostic messages while
#'   resolving and fetching signatures. Defaults to \code{FALSE}.
#'
#' @return A list with two elements:
#'   \describe{
#'     \item{\code{matrices}}{A named list with one numeric matrix per
#'       \code{value_col}, named by it (\code{res$matrices$score}). Each has
#'       features as row names and signatures as column names, in the order
#'       the signatures were assembled, and all have the same rows and
#'       columns. The list has this shape for a single \code{value_col} too.}
#'     \item{\code{metadata}}{A data frame with one row per signature, in
#'       column order, whose row names are the matrices' column names. It
#'       starts with \code{signature_name} and \code{signature_id} (the
#'       database id, \code{NA} for objects supplied directly), followed by
#'       one column for every scalar field found in any signature's metadata
#'       (\code{organism}, \code{phenotype}, \code{platform}, \code{PMID},
#'       cutoffs, ...), \code{NA} where a signature lacks the field. Metadata
#'       fields holding several values, such as \code{keywords}, are
#'       collapsed into one string separated by \code{"; "}; nested list
#'       fields such as \code{others} are left out. It ends with one count per
#'       matrix, \code{n_<value_col>} (\code{n_score}, \code{n_p_value}), the
#'       number of non-\code{NA} cells in that signature's column of that
#'       matrix; 0 shows a column the signature's difexp table does not
#'       have.}
#'   }
#'
#' @seealso \code{compareSignatures()}, \code{getSignature()}.
#'
#' @examples
#' # The bundled example signatures need no database
#' utils::data("omic_signature_1", "omic_signature_2", "omic_signature_3", package = "SigRepo")
#'
#' merged <- SigRepo::mergeDifexp(
#'   omic_signatures = list(v1 = omic_signature_1, v2 = omic_signature_2, v3 = omic_signature_3),
#'   value_col = c("score", "p_value")
#' )
#' names(merged$matrices)
#' dim(merged$matrices$score)
#' merged$metadata[, c("signature_name", "organism", "phenotype", "n_score", "n_p_value")]
#' stats::cor(merged$matrices$score, use = "pairwise.complete.obs")
#'
#' \dontrun{
#' conn_handler <- SigRepo::newConnHandler(
#'   dbname = "sigrepo", host = "localhost", port = 3306,
#'   user = "your_username", password = "your_password"
#' )
#'
#' merged <- SigRepo::mergeDifexp(
#'   conn_handler = conn_handler,
#'   signature_ids = c(12, 34),
#'   signature_names = "my_signature",
#'   value_col = c("logfc", "adj_p"),
#'   features = "intersect"
#' )
#' merged$metadata$signature_id
#'
#' # Rank probes by adjusted p-value: keep each feature's most significant
#' # probe, and take its logFC from the same row
#' p <- SigRepo::mergeDifexp(
#'   conn_handler = conn_handler,
#'   signature_ids = c(12, 34),
#'   value_col = c("adj_p", "logfc"),
#'   collapse = "min"
#' )
#' }
#'
#' @export
mergeDifexp <- function(
    conn_handler = NULL,
    signature_ids = NULL,
    signature_names = NULL,
    omic_signatures = NULL,
    value_col = "score",
    feature_col = "feature_name",
    features = c("union", "intersect"),
    collapse = c("max_abs", "min", "mean", "first"),
    verbose = FALSE) {

  features <- base::match.arg(features)
  collapse <- base::match.arg(collapse)

  value_col <- base::unique(base::as.character(value_col))
  value_col <- value_col[!value_col %in% c(NA, "")]
  if (base::length(value_col) == 0) {
    base::stop("\n'value_col' must name at least one difexp column.\n")
  }

  # Whether to print the diagnostic messages
  SigRepo::print_messages(verbose = verbose)

  signature_ids <- cleanCompareRequest(signature_ids)
  signature_names <- cleanCompareRequest(signature_names)

  needs_database <- base::length(c(signature_ids, signature_names)) > 0
  if (needs_database && base::is.null(conn_handler)) {
    base::stop("\n'conn_handler' is required to fetch signatures by 'signature_ids' or 'signature_names'.\n")
  }

  resolved <- resolveCompareSignatureList(
    conn_handler = conn_handler,
    signature_ids = signature_ids,
    signature_names = signature_names,
    omic_signatures = omic_signatures,
    arg_suffix = "",
    verbose = verbose,
    with_ids = TRUE
  )
  sig_list <- resolved$signatures
  if (base::length(sig_list) == 0) {
    base::stop("\nProvide signatures through 'signature_ids', 'signature_names' and/or 'omic_signatures'.\n")
  }

  # One features x value_col matrix per usable signature. `kept` remembers
  # which signatures made it, so their metadata can be lined up.
  tables <- base::list()
  kept <- base::integer()
  dropped <- base::character()
  partial <- base::character()
  for (i in base::seq_along(sig_list)) {
    sig_name <- base::names(sig_list)[i]
    difexp <- sig_list[[i]]$difexp
    if (base::is.null(difexp)) {
      dropped <- c(dropped, base::sprintf("'%s' has no difexp table", sig_name))
      next
    }
    if (!feature_col %in% base::colnames(difexp)) {
      dropped <- c(dropped, base::sprintf("'%s' has no '%s' column in its difexp table", sig_name, feature_col))
      next
    }
    available <- base::intersect(value_col, base::colnames(difexp))
    if (base::length(available) == 0) {
      dropped <- c(dropped, base::sprintf(
        "'%s' has none of %s in its difexp table", sig_name,
        base::paste(base::sprintf("'%s'", value_col), collapse = ", ")
      ))
      next
    }
    missing_cols <- base::setdiff(value_col, available)
    if (base::length(missing_cols) > 0) {
      partial <- c(partial, base::sprintf(
        "'%s' has no %s column; its column is NA there", sig_name,
        base::paste(base::sprintf("'%s'", missing_cols), collapse = " or ")
      ))
    }
    values <- base::vapply(
      value_col,
      function(col) if (col %in% available) base::as.numeric(difexp[[col]]) else base::rep(NA_real_, base::nrow(difexp)),
      base::numeric(base::nrow(difexp))
    )
    values <- base::matrix(values, nrow = base::nrow(difexp), dimnames = base::list(NULL, value_col))
    tables[[base::length(tables) + 1L]] <- collapseDifexpRows(
      feature = base::as.character(difexp[[feature_col]]),
      values = values,
      lead = available[1],
      collapse = collapse
    )
    base::names(tables)[base::length(tables)] <- sig_name
    kept <- c(kept, i)
  }

  if (base::length(dropped) > 0) {
    if (base::length(tables) == 0) {
      base::stop(
        "\nNone of the signatures has a difexp table with a '", feature_col, "' column and any of ",
        base::paste(base::sprintf("'%s'", value_col), collapse = ", "), ":\n",
        base::paste(dropped, collapse = "\n"), "\n"
      )
    }
    base::warning(
      "Some signatures were left out of the merged matrices:\n",
      base::paste(dropped, collapse = "\n"),
      call. = FALSE
    )
  }
  if (base::length(partial) > 0) {
    base::warning(
      "Some signatures lack a requested column:\n",
      base::paste(partial, collapse = "\n"),
      call. = FALSE
    )
  }

  feature_sets <- base::lapply(tables, base::rownames)
  all_features <- if (features == "union") {
    base::Reduce(base::union, feature_sets)
  } else {
    base::Reduce(base::intersect, feature_sets)
  }

  SigRepo::verbose(base::sprintf(
    "Merging %d signature(s) over %d feature(s) (%s) by %s.\n",
    base::length(tables), base::length(all_features), features,
    base::paste(base::sprintf("'%s'", value_col), collapse = ", ")
  ))

  n_features <- base::length(all_features)
  matrices <- base::lapply(value_col, function(col) {
    cells <- base::vapply(
      tables,
      function(tbl) base::unname(tbl[base::match(all_features, base::rownames(tbl)), col]),
      base::numeric(n_features)
    )
    base::matrix(cells, nrow = n_features, dimnames = base::list(all_features, base::names(tables)))
  })
  base::names(matrices) <- value_col

  counts <- base::lapply(matrices, function(m) base::colSums(!base::is.na(m)))
  base::names(counts) <- base::paste0("n_", value_col)

  metadata <- difexpSignatureMetadata(
    signatures = sig_list[kept],
    signature_ids = resolved$ids[kept],
    counts = counts
  )
  base::rownames(metadata) <- base::make.unique(base::names(tables))

  base::list(matrices = matrices, metadata = metadata)
}


#' Build the signature-level metadata table of merged matrices
#'
#' Flattens each signature's metadata list into one row: atomic fields of
#' length one are kept as they are, longer atomic vectors are pasted with
#' "; ", empty fields become NA and anything else (nested lists such as
#' `others`) is left out. A column's type is numeric or logical when every
#' present value is, and character otherwise.
#'
#' @param signatures List of OmicSignature objects, one per matrix column.
#' @param signature_ids Character vector of database ids, NA where unknown.
#' @param counts Named list of per-signature counts, one integer vector per
#'   matrix (`n_score`, `n_p_value`, ...), appended as the last columns.
#' @return A data frame with one row per signature, columns
#'   `signature_name`, `signature_id`, the flattened metadata fields in order
#'   of first appearance, and the counts.
#' @noRd
difexpSignatureMetadata <- function(signatures, signature_ids, counts) {
  flat <- base::lapply(signatures, function(sig) {
    md <- sig$metadata
    if (!base::is.list(md)) {
      return(base::list())
    }
    md <- md[base::vapply(md, function(v) base::is.atomic(v) && !base::is.null(v), base::logical(1))]
    base::lapply(md, function(v) {
      if (base::length(v) == 0) NA else if (base::length(v) == 1) v else base::paste(v, collapse = "; ")
    })
  })

  fields <- base::unique(base::unlist(base::lapply(flat, base::names), use.names = FALSE))
  fields <- c("signature_name", base::setdiff(fields, c("signature_name", "signature_id", base::names(counts))))

  columns <- base::lapply(fields, function(field) {
    values <- base::lapply(flat, function(row) if (field %in% base::names(row)) row[[field]] else NA)
    present <- values[!base::vapply(values, function(v) base::is.na(v), base::logical(1))]
    if (base::all(base::vapply(present, base::is.numeric, base::logical(1)))) {
      base::vapply(values, function(v) if (base::is.na(v)) NA_real_ else base::as.numeric(v), base::numeric(1))
    } else if (base::all(base::vapply(present, base::is.logical, base::logical(1)))) {
      base::vapply(values, function(v) if (base::is.na(v)) NA else base::as.logical(v), base::logical(1))
    } else {
      base::vapply(values, function(v) if (base::is.na(v)) NA_character_ else base::as.character(v), base::character(1))
    }
  })
  base::names(columns) <- fields

  metadata <- base::data.frame(columns, stringsAsFactors = FALSE, check.names = FALSE)
  count_columns <- base::data.frame(
    base::lapply(counts, function(n) base::as.integer(base::unname(n))),
    check.names = FALSE
  )
  base::cbind(
    metadata[, "signature_name", drop = FALSE],
    signature_id = base::suppressWarnings(base::as.integer(signature_ids)),
    metadata[, base::setdiff(fields, "signature_name"), drop = FALSE],
    count_columns,
    stringsAsFactors = FALSE
  )
}


#' Reduce a difexp table to one row per feature
#'
#' @param feature Character vector of feature identifiers, one per row.
#' @param values Numeric matrix of the requested columns, one row per table
#'   row; a column the table lacks is all NA.
#' @param lead The column that chooses the row for "max_abs", "min" and
#'   "first": the first requested column the table has.
#' @param collapse "max_abs", "min", "mean" or "first".
#' @return A numeric matrix with one row per distinct feature, in order of
#'   first appearance (row names), and the columns of `values`. For
#'   "max_abs", "min" and "first" every column comes from the one row chosen
#'   by `lead`; when `lead` is NA on all of a feature's rows, its first row
#'   is used. "mean" averages each column over the feature's rows. Rows with
#'   an empty or missing feature are ignored.
#' @noRd
collapseDifexpRows <- function(feature, values, lead, collapse) {
  keep <- !base::is.na(feature) & feature != ""
  feature <- feature[keep]
  values <- values[keep, , drop = FALSE]
  groups <- base::split(base::seq_along(feature), base::factor(feature, levels = base::unique(feature)))

  if (collapse == "mean") {
    out <- base::t(base::vapply(groups, function(rows) {
      block <- values[rows, , drop = FALSE]
      base::vapply(base::seq_len(base::ncol(block)), function(j) {
        v <- block[, j]
        if (base::all(base::is.na(v))) NA_real_ else base::mean(v, na.rm = TRUE)
      }, base::numeric(1))
    }, base::numeric(base::ncol(values))))
  } else {
    lead_values <- values[, lead]
    pick <- switch(collapse,
      max_abs = function(rows) {
        v <- lead_values[rows]
        if (base::all(base::is.na(v))) rows[1] else rows[base::which.max(base::abs(v))]
      },
      min = function(rows) {
        v <- lead_values[rows]
        if (base::all(base::is.na(v))) rows[1] else rows[base::which.min(v)]
      },
      first = function(rows) rows[1]
    )
    chosen <- base::vapply(groups, pick, base::integer(1))
    out <- values[chosen, , drop = FALSE]
  }
  out <- base::matrix(out, nrow = base::length(groups), dimnames = base::list(base::names(groups), base::colnames(values)))
  out
}
