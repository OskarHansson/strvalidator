#' @title Adds New Data Columns to a Data Frame
#'
#' @description
#' Adds values from columns in 'new_data' to 'data' by keys.
#'
#' @details
#' Information in columns in data frame 'new_data' is added to data frame
#' 'data' based on primary key value in column 'by_col', and optionally on
#' secondary key values in column 'then_by_col'.
#' Each matching lookup must yield one set of values. Conflicting matches
#' are rejected, and repeated identical values can be added to multiple rows.
#'
#' @param data Data frame containing your main data.
#' @param new_data Data frame containing information you want to add to 'data'.
#' @param by_col character, primary key column.
#' @param then_by_col character, secondary key column.
#' @param exact logical, TRUE matches entire keys. FALSE matches each lookup
#'   key as a literal substring of the corresponding destination key.
#' @param ignore_case logical, TRUE ignores case for substring matching.
#' @param what character vector defining columns to add. Default is all new columns.
#' @param debug logical indicating printing debug information.
#'
#' @return data.frame the original data frame containing additional columns.
#'
#' @export
#'
#' @examples
#' # Get marker names and alleles for Promega PowerPlex ESX 17.
#' x <- get_kit("ESX17", what = "Allele")
#' # Get marker names and colors for Promega PowerPlex ESX 17.
#' y <- get_kit("ESX17", what = "Color")
#' # Add color information to allele information.
#' z <- add_data(data = x, new_data = y, by_col = "Marker")
#' print(x)
#' print(y)
#' print(z)
add_data <- function(data, new_data, by_col, then_by_col = NULL, exact = TRUE,
                    ignore_case = TRUE, what = NULL, debug = FALSE) {
  if (debug) {
    print(paste("IN:", match.call()[[1]]))
  }

  if ("data.table" %in% class(data)) {
    data <- data.frame(data)
    message("Converted data.table to data.frame (data).")
  }

  if ("data.table" %in% class(new_data)) {
    new_data <- data.frame(new_data)
    message("Converted data.table to data.frame (new_data).")
  }

  if (nrow(data) == 0) {
    message("Dataset is empty. Nothing was added.")
    return(data)
  }

  keys <- c(by_col, then_by_col)
  if (!length(keys) || anyDuplicated(keys) ||
    !all(keys %in% names(data)) || !all(keys %in% names(new_data))) {
    stop("Select distinct join columns present in both datasets.", call. = FALSE)
  }
  if (!is.null(what) && !all(what %in% names(new_data))) {
    stop("Some columns to add are missing from 'new_data'.", call. = FALSE)
  }
  columns <- setdiff(if (is.null(what)) names(new_data) else what, c(names(data), keys))
  if (!length(columns)) return(data)

  source <- unique(new_data[c(keys, columns)])
  candidates <- lapply(keys, function(key) as.character(source[[key]]))
  targets <- lapply(keys, function(key) as.character(data[[key]]))
  if (!exact && ignore_case) {
    candidates <- lapply(candidates, tolower)
    targets <- lapply(targets, tolower)
  }
  matched <- rep(NA_integer_, nrow(data))
  eligible <- which(Reduce("&", lapply(candidates, function(key) !is.na(key) & nzchar(key))))
  for (i in eligible) {
    same_key <- Map(function(target, candidate) {
      if (exact) target == candidate[i] else grepl(candidate[i], target, fixed = TRUE)
    }, targets, candidates)
    rows <- which(Reduce("&", same_key))
    previous <- unique(matched[rows])
    previous <- previous[!is.na(previous)]
    conflicted <- previous[vapply(previous, function(index) {
      !all(vapply(source[columns], function(values) identical(values[index], values[i]), logical(1)))
    }, logical(1))]
    if (length(conflicted)) {
      row <- rows[match(conflicted[1L], matched[rows])]
      key <- vapply(targets, function(target) target[row], character(1))
      stop("Ambiguous data for join key: ", paste(key, collapse = " / "), call. = FALSE)
    }
    matched[rows] <- i
  }
  for (column in columns) data[[column]] <- source[[column]][matched]

  # Update audit trail.
  data <- audit_trail(obj = data, f_call = match.call(), package = "strvalidator")

  if (debug) {
    print(paste("EXIT:", match.call()[[1]]))
  }

  return(data)
}
