

#' @title Trim Data
#'
#' @description
#' Extract data from a dataset.
#'
#' @details
#' Simplifies extraction of specific data from a larger dataset.
#' Look for samples in column named 'Sample.Name', 'Sample.File.Name', or
#' the first column containing the string 'Sample' in mentioned order
#' (not case sensitive). Remove unwanted columns.
#'
#' @param data data.frame with genotype data.
#' @param samples string giving sample names separated by pipe (|).
#' @param columns string giving column names separated by pipe (|).
#' @param word logical indicating if a word boundary should be added to
#'  \code{samples} and \code{columns}.
#' @param ignore_case logical, TRUE ignore case in sample names.
#' @param invert_s logical, TRUE to remove matching samples from 'data',
#' FALSE to remove samples NOT matching (i.e. keep matching samples).
#' @param invert_c logical, TRUE to remove matching columns from 'data',
#' FALSE to remove columns NOT matching (i.e. keep matching columns).
#' while TRUE will remove columns NOT given.
#' @param rm_na_col logical, TRUE columns with only NA are removed from 'data'
#' while FALSE will preserve the columns.
#' @param rm_empty_col logical, TRUE columns with no values are removed from 'data'
#' while FALSE will preserve the columns.
#' @param missing value to replace missing values with.
#' @param debug logical indicating printing debug information.
#' @param ... Compatibility arguments with the previous dotted names.
#'
#' @return data.frame with extracted result.
#'
#' @export
#'
#' @importFrom utils head
#'


trim <- function(data, samples = NULL, columns = NULL,
                 word = FALSE, ignore_case = TRUE, invert_s = FALSE, invert_c = FALSE,
                 rm_na_col = TRUE, rm_empty_col = TRUE, missing = NA, debug = FALSE, ...) {
  if (...length()) {
    apply_legacy_arguments(list(...), match.call(expand.dots = FALSE),
      c("ignore_case", "invert_s", "invert_c", "rm_na_col", "rm_empty_col"), environment()
    )
  }
  if (debug) {
    print(paste("IN:", match.call()[[1]]))
    print("data:")
    print(head(data))
    print("samples:")
    print(samples)
    print("columns:")
    print(columns)
    print("word:")
    print(word)
    print("ignore.case:")
    print(ignore_case)
    print("invert_s:")
    print(invert_s)
    print("invert_c:")
    print(invert_c)
    print("rm_na_col:")
    print(rm_na_col)
    print("rm_empty_col:")
    print(rm_empty_col)
    print("missing:")
    print(missing)
  }

  # Ignore case. NB! Must be before add word boundary.
  if (ignore_case) {
    # Convert to upper case.
    samples <- toupper(samples)
    columns <- toupper(columns)

    if (length(samples) == 0) {
      samples <- NULL
    }

    if (length(columns) == 0) {
      columns <- NULL
    }

    if (debug) {
      print("After ignore.case.")
      print("samples:")
      print(samples)
      print("columns:")
      print(columns)
    }
  }

  # Add word boundary. NB! Must be after ignore case.
  if (word) {
    if (!is.null(samples)) {
      samples <- gsub("|", "\\b|\\b", samples, fixed = TRUE)
      samples <- paste("\\b", samples, "\\b", sep = "")
    }
    if (!is.null(columns)) {
      columns <- gsub("|", "\\b|\\b", columns, fixed = TRUE)
      columns <- paste("\\b", columns, "\\b", sep = "")
    }

    if (debug) {
      print("After adding word boundary.")
      print("samples:")
      print(samples)
      print("columns:")
      print(columns)
    }
  }

  # Check for and escape '+' and '-' in sample names.
  if (any(grepl("+", samples, fixed = TRUE))) {
    samples <- gsub("+", "\\+", samples, fixed = TRUE)
    message("'+' in sample names escaped")
  }
  if (any(grepl("-", samples, fixed = TRUE))) {
    samples <- gsub("-", "\\-", samples, fixed = TRUE)
    message("'-' in sample names escaped")
  }

  # Grab samples --------------------------------------------------------------

  # Check if column 'Sample.Name' exist.
  if ("Sample.Name" %in% names(data)) {
    # Grab rows.
    if (ignore_case) {
      sampleNames <- toupper(as.character(data$Sample.Name))
    } else {
      sampleNames <- as.character(data$Sample.Name)
    }

    if (debug) {
      print("Pattern for samples")
      print(head(samples))
      print("String")
      print(head(sampleNames))
    }

    if (is.null(samples)) {
      # Default is to keep all samples.
      rows <- rep(TRUE, length(sampleNames))
    } else {
      # Get matching rows.
      rows <- grepl(samples, sampleNames, fixed = FALSE)

      # Invert selection of samples.
      if (invert_s) {
        rows <- !rows
      }
    }

    # Check if column 'Sample.File.Name' exist.
  } else if ("Sample.File.Name" %in% names(data)) {
    # Grab rows.
    if (ignore_case) {
      sampleNames <- toupper(as.character(data$Sample.File.Name))
    } else {
      sampleNames <- as.character(data$Sample.File.Name)
    }

    if (debug) {
      print("Pattern for samples")
      print(head(samples))
      print("String")
      print(head(sampleNames))
    }

    if (is.null(samples)) {
      # Default is to keep all samples.
      rows <- rep(TRUE, length(sampleNames))
    } else {
      # Get matching rows.
      rows <- grepl(samples, sampleNames, fixed = FALSE)

      # Invert selection of samples.
      if (invert_s) {
        rows <- !rows
      }
    }

    # Check if any column containing 'Sample' exist.
  } else if (any(grepl("SAMPLE", names(data), ignore.case = TRUE))) {
    # Get (first) column name containing "Sample".
    sampleCol <- names(data)[grep("SAMPLE", names(data), ignore.case = TRUE)[1]]

    # Grab rows.
    if (ignore_case) {
      sampleNames <- toupper(as.character(data[, sampleCol]))
    } else {
      sampleNames <- as.character(data[, sampleCol])
    }

    if (debug) {
      print("Pattern for samples")
      print(head(samples))
      print("String")
      print(head(sampleNames))
    }

    if (is.null(samples)) {
      # Default is to keep all samples.
      rows <- rep(TRUE, length(sampleNames))
    } else {
      # Get matching rows.
      rows <- grepl(samples, sampleNames, fixed = FALSE)

      # Invert selection of samples.
      if (invert_s) {
        rows <- !rows
      }
    }
  } else {
    # Keep all rows.
    rows <- rep(TRUE, nrow(data))
  }

  if (debug) {
    print(paste("Grab samples:", paste(sampleNames[rows], collapse = ",")))
  }

  # Grab columns --------------------------------------------------------------

  if (ignore_case) {
    columnNames <- toupper(names(data))
  } else {
    columnNames <- names(data)
  }

  if (debug) {
    print("Pattern for columns")
    print(head(columns))
    print("String")
    print(head(columnNames))
  }


  if (is.null(columns)) {
    # Default is to keep all columns.
    columns <- rep(TRUE, length(columnNames))
  } else {
    # Get matching columns.
    columns <- grepl(columns, columnNames, fixed = FALSE)

    # Invert selection of columns.
    if (invert_c) {
      columns <- !columns
    }
  }

  if (debug) {
    print(columns)
    print(paste("Grab columns:", paste(names(data)[columns], collapse = ",")))
  }

  # Trim data.
  data <- data[rows, columns, drop = FALSE]

  if (!is.null(missing)) {
    data[data == ""] <- missing
  }

  if (rm_empty_col && nrow(data)) {
    data <- data[, colSums(data == "") != nrow(data) | colSums(is.na(data)) > 0, drop = FALSE]
  }

  if (rm_na_col && nrow(data)) {
    data <- data[, colSums(is.na(data)) < nrow(data), drop = FALSE]
  }

  if (debug) {
    print(paste("EXIT:", match.call()[[1]]))
  }

  # Update audit trail.
  data <- audit_trail(obj = data, f_call = match.call(), package = "strvalidator")

  return(data)
}
