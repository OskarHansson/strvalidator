################################################################################
# TODO LIST
# TODO: option to drop/keep unspecified columns.
# TODO: option to drop/keep 'OL'.

#' @title Slim Data Frames
#'
#' @description
#' Slim data frames with repeated columns.
#'
#' @details
#' Stack repeated columns into single columns.
#' All stacked fields stay aligned by their numbered peak slot. A slot with
#' any observed field is retained, including slots with some missing fields.
#' For example, the following data frame:
#'  Sample.Name|Marker|Allele.1|Allele.2|Size.1|Size.2|Data.Point..
#' using this command:
#'  slim(data, fix=c("Sample.Name","Marker"), stack=c("Allele","Size"))
#' would result in this data frame (NB! 'Data.Point' is dropped):
#'  Sample.Name|Marker|Allele|Size
#'
#' @param data data.frame.
#' @param fix vector of strings with column names to keep fixed.
#' @param stack vector of strings with column names to slim.
#' @param keep_na logical, preserve one empty output row for each input row
#'   with no observed fields in any peak slot.
#' @param debug logical indicating printing debug information.
#' @param ... Accepts the previous dotted name \code{keep.na}.
#'
#' @return data.frame
#'
#' @export
#'
#' @importFrom utils str head
#'


slim <- function(data, fix = NULL, stack = NULL,
                 keep_na = TRUE, debug = FALSE, ...) {
  if (...length()) {
    apply_legacy_arguments(list(...), match.call(expand.dots = FALSE), "keep_na", environment())
  }
  if (debug) {
    print(paste("IN:", match.call()[[1]]))
    print("data")
    print(str(data))
    print("fix")
    print(fix)
    print("stack")
    print(stack)
    print("keep_na")
    print(keep_na)
  }
  
  # Check data ----------------------------------------------------------------
  
  # Check parameters.
  if (!is.logical(keep_na)) {
    stop("'keep_na' must be logical",
         call. = TRUE
    )
  }
  
  if (!is.data.frame(data)) {
    stop("'data' must be a data.frame",
         call. = TRUE
    )
  }
  
  if (!length(fix) || all(fix == "") || !length(stack) || all(stack == "")) {
    return(data)
  }
  missing_fixed <- setdiff(fix, names(data))
  if (length(missing_fixed)) {
    stop("Missing fixed columns: ", paste(missing_fixed, collapse = ", "), call. = FALSE)
  }

  # Match and order the same numbered peak slots for every stacked field.
  columns_by_slot <- lapply(stack, function(field) {
    columns <- names(data)
    suffix <- substring(columns, nchar(field) + 2L)
    selected <- columns == field |
      (startsWith(columns, paste0(field, ".")) & grepl("^[0-9]+$", suffix))
    slots <- suppressWarnings(as.integer(suffix[selected]))
    slots[columns[selected] == field] <- 1L
    if (!length(slots) || anyNA(slots) || anyDuplicated(slots)) {
      stop("Expected distinct peak slots for column '", field, "'.", call. = FALSE)
    }
    ord <- order(slots)
    stats::setNames(columns[selected][ord], slots[ord])
  })
  slots <- names(columns_by_slot[[1L]])
  if (!all(vapply(columns_by_slot, function(columns) identical(names(columns), slots), logical(1)))) {
    stop("Columns to stack must have the same peak slots.", call. = FALSE)
  }

  frame <- as.data.frame(data)
  source_rows <- rep(seq_len(nrow(frame)), each = length(slots))
  values <- lapply(columns_by_slot, function(columns) {
    as.character(t(frame[unname(columns)]))
  })
  keep <- Reduce("|", lapply(values, function(column) !is.na(column)))
  if (keep_na) {
    first_empty <- setdiff(seq_len(nrow(frame)), source_rows[keep])
    keep[(first_empty - 1L) * length(slots) + 1L] <- TRUE
  }

  res <- as.data.frame(c(
    lapply(frame[fix], function(column) as.character(column[source_rows[keep]])),
    stats::setNames(lapply(values, function(column) column[keep]), stack)
  ), check.names = FALSE, stringsAsFactors = FALSE)
  attr(res, "audit trail") <- attr(data, "audit trail", exact = TRUE)
  audit_trail(obj = res, f_call = match.call(), package = "strvalidator")
}
