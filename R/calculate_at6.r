

#' @title Calculate Analytical Threshold
#'
#' @description
#' Calculate analytical thresholds estimate using linear regression.
#'
#' @details
#' Calculate the analytical threshold (AT) according to method 6 as
#' outlined in the reference. In short serial dilutions are analyzed
#' and the average peak height is calculated. Linear regression or
#' Weighted linear regression with amount of DNA as the predictor for
#' the peak height is performed.
#' Both fits require at least three distinct finite amounts. The weighted fit
#' also requires positive finite peak-height variance at each amount.
#' Method 6: A simplified version of the upper limit approach.
#' AT6 = y-intercept + t-statistic * standard error of the regression.
#' Assumes the y-intercept is not different from the mean blank signal.
#' The mean blank signal should be included in the confidence range
#' ('Lower' to 'AT6' in the resulting data frame).
#' NB! This is an indirect method to estimate AT and should be verified
#' by other methods. From the reference: A way to determine the validity
#' of this approach is based on whether the y-intercept +- (1-a)100%
#' contains the mean blank signal. If the mean blank signal is included
#' in the y-intercept band, the following relationship [i.e. AT6] can be used
#' to determine the AT. However, it should be noted that the ATs derived in
#' this manner need to be calculated for each color and for all preparations
#' (i.e., different injections, sample preparation volumes, post-PCR cleanup,
#' etc.).
#' NB! Quality sensors must be removed prior to analysis.
#'
#' @param data data.frame containing at least columns 'Sample.Name', 'Marker',
#'  'Allele', and 'Height'.
#' @param ref data.frame containing at least columns 'Sample.Name', 'Marker',
#' and 'Allele'.
#' @param amount data.frame containing at least columns 'Sample.Name' and 'Amount'.
#' If NULL 'data' must contain a column 'Amount'.
#' @param weighted logical to calculate weighted linear regression (weight=1/sd^2).
#' @param alpha numeric [0,1] significance level for the t-statistic.
#' @param ignore_case logical to indicate if sample matching should ignore case.
#' @param debug logical to indicate if debug information should be printed.
#'
#' @return data.frame with columns 'Amount', 'Height', 'Sd', 'Weight', 'N',
#'  'Alpha', 'Lower', 'Intercept', and 'AT6'.
#'
#' @export
#'
#' @importFrom stats sd qt lm
#' @importFrom utils str head tail
#'
#' @seealso \code{\link{calculateAT6_gui}}, \code{\link{calculateAT}},
#'  \code{\link{calculateAT_gui}}, \code{\link{lm}}
#'
#' @references
#'  J. Bregu et.al.,
#'   Analytical thresholds and sensitivity: establishing RFU thresholds for
#'   forensic DNA analysis, J. Forensic Sci. 58 (1) (2013) 120-129,
#'   ISSN 1556-4029, DOI: 10.1111/1556-4029.12008.
#' \doi{10.1111/1556-4029.12008}
#'
#'

calculate_at6 <- function(data, ref, amount = NULL, weighted = TRUE, alpha = 0.05,
                         ignore_case = TRUE, debug = FALSE) {
  if (debug) {
    print(paste("IN:", match.call()[[1]]))
    print("Parameters:")
    print("data")
    print(str(data))
    print("ref")
    print(str(ref))
    print("amount")
    print(str(amount))
    print("weighted")
    print(weighted)
    print("alpha")
    print(alpha)
    print("ignore_case")
    print(ignore_case)
  }

  # Check data ----------------------------------------------------------------

  if (!"Sample.Name" %in% names(data)) {
    stop("'data' must contain a column 'Sample.Name'")
  }

  if (!"Marker" %in% names(data)) {
    stop("'data' must contain a column 'Marker'")
  }

  if (!"Allele" %in% names(data)) {
    stop("'data' must contain a column 'Allele'")
  }

  if (!"Height" %in% names(data)) {
    stop("'data' must contain a column 'Height'")
  }

  if (is.null(amount)) {
    if (!"Amount" %in% names(data)) {
      stop("'data' must contain a column 'Amount'")
    }
  } else {
    if (!"Sample.Name" %in% names(amount)) {
      stop("'amount' must contain a column 'Sample.Name'")
    }
    if (!"Amount" %in% names(amount)) {
      stop("'amount' must contain a column 'Amount'")
    }
  }

  # Check if slim format.
  if (sum(grepl("Allele", names(data))) > 1) {
    stop("'data' must be in 'slim' format",
      call. = TRUE
    )
  }

  if (sum(grepl("Height", names(data))) > 1) {
    stop("'data' must be in 'slim' format",
      call. = TRUE
    )
  }

  if (!"Sample.Name" %in% names(ref)) {
    stop("'ref' must contain a column 'Sample.Name'")
  }

  if (!"Marker" %in% names(ref)) {
    stop("'ref' must contain a column 'Marker'")
  }

  if (!"Allele" %in% names(ref)) {
    stop("'ref' must contain a column 'Allele'")
  }

  # Check if slim format.
  if (sum(grepl("Allele", names(ref))) > 1) {
    stop("'ref' must be in 'slim' format",
      call. = TRUE
    )
  }

  # Check parameters.
  if (!is.logical(weighted)) {
    stop("'weighted' must be logical",
      call. = TRUE
    )
  }

  if (!is.numeric(alpha) | alpha < 0 | alpha > 1) {
    stop("'alpha' must be numeric [0,1]",
      call. = TRUE
    )
  }

  if (!is.logical(ignore_case)) {
    stop("'ignore_case' must be logical",
      call. = TRUE
    )
  }

  # Prepare -------------------------------------------------------------------

  # Calculate the average peak height.
  dfHeight <- calculate_height(
    data = data, ref = ref, na_replace = 0,
    add = FALSE, exclude = NULL, sex_rm = FALSE,
    qs_rm = FALSE, kit = NULL,
    ignore_case = ignore_case,
    exact = FALSE, debug = debug
  )


  # Add amount to data.
  if (is.null(amount)) {
    dfHeight <- add_data(
      data = dfHeight, new_data = data, by_col = "Sample.Name",
      then_by_col = NULL, exact = TRUE, ignore_case = ignore_case,
      what = "Amount", debug = debug
    )
    message("Amount added to 'data'.")
  } else {
    dfHeight <- add_data(
      data = dfHeight, new_data = amount, by_col = "Sample.Name",
      then_by_col = NULL, exact = TRUE, ignore_case = ignore_case,
      what = "Amount", debug = debug
    )
    message("Amount added to 'data'.")
  }

  message("Processed data to be used in regression:")
  print(dfHeight)

  # Convert -------------------------------------------------------------------

  # Convert to numeric.
  if (!is.numeric(dfHeight$H)) {
    dfHeight$H <- as.numeric(dfHeight$H)
    message("'H' must be numeric. 'data' converted!")
  }

  # Convert to numeric.
  if (!is.numeric(dfHeight$Amount)) {
    dfHeight$Amount <- as.numeric(dfHeight$Amount)
    message("'Amount' must be numeric. 'data' converted!")
  }

  # Remove NA rows.
  if (any(is.na(dfHeight$Amount))) {
    dfHeight <- dfHeight[!is.na(dfHeight$Amount), ]
    message("Removed rows where Amount=NA.")
  }

  # Analyse -------------------------------------------------------------------

  # Convert to data.table.
  dt <- data.table::data.table(dfHeight)

  # Calculate the standard deviation per amount.
  dfSd <- dt[, list(H = mean(H), Sd = sd(H)), by = Amount]

  # Get number of data points.
  n <- nrow(dfSd)
  if (n < 3L || any(!is.finite(dfSd$Amount))) {
    stop("AT6 requires at least three distinct, finite DNA amounts.", call. = FALSE)
  }

  if (weighted) {
    # Calculate weights.
    weight <- 1 / dfSd$Sd^2
    if (any(!is.finite(weight) | weight <= 0)) {
      stop("Weighted AT6 requires a positive, finite height variance at every amount.",
        call. = FALSE
      )
    }

    # Perform weighted linear regression.
    fit <- lm(dfSd$H ~ dfSd$Amount, weights = weight)

    # Extract estimates and standard error of the regression.
    coeff <- c(summary(fit)$coef[1:2], summary(fit)$sigma)

    if (debug) {
      print("coeff:")
      print(coeff)
      print("Intercept:")
      print(coeff[1])
      print("Slope:")
      print(coeff[2])
      print("Std.Error:")
      print(coeff[3])
    }

    # Create result data frame.
    res <- data.frame(
      Amount = dfSd$Amount, Height = dfSd$H, Sd = dfSd$Sd, Weight = weight, N = n, Alpha = alpha,
      Lower = as.numeric(coeff[1] - qt(alpha, n - 1, lower.tail = FALSE) * coeff[3]),
      Intercept = as.numeric(coeff[1]),
      AT6 = as.numeric(coeff[1] + qt(alpha, n - 1, lower.tail = FALSE) * coeff[3]),
      Std.Error = coeff[3], Slope = coeff[2]
    )
  } else {
    # Perform linear regression.
    fit <- lm(dfSd$H ~ dfSd$Amount)

    # Extract estimates and standard error of the regression.
    coeff <- c(summary(fit)$coef[1:2], summary(fit)$sigma)

    if (debug) {
      print("coeff:")
      print(coeff)
      print("Intercept:")
      print(coeff[1])
      print("Slope:")
      print(coeff[2])
      print("Std.Error:")
      print(coeff[3])
    }

    # Create result data frame.
    res <- data.frame(
      Amount = dfSd$Amount, Height = dfSd$H, Sd = dfSd$Sd, Weight = NA, N = n, Alpha = alpha,
      Lower = as.numeric(coeff[1] - qt(alpha, n - 1, lower.tail = FALSE) * coeff[3]),
      Intercept = as.numeric(coeff[1]),
      AT6 = as.numeric(coeff[1] + qt(alpha, n - 1, lower.tail = FALSE) * coeff[3]),
      Std.Error = coeff[3], Slope = coeff[2]
    )
  }

  if (debug) {
    print("str(res)")
    print(str(res))
    print("head(res)")
    print(head(res))
    print("tail(res)")
    print(tail(res))
  }

  # Update audit trail.
  res <- audit_trail(obj = res, f_call = match.call(), package = "strvalidator")

  if (debug) {
    print(paste("EXIT:", match.call()[[1]]))
  }

  # Return result.
  return(res)
}
