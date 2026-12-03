

#' @title Calculate Analytical Threshold
#'
#' @description
#' Calculate analytical thresholds estimates.
#'
#' @details
#' Calculate the analytical threshold (AT) according to method 1, 2, and 4 as
#' recommended in the reference by analyzing the background signal (noise).
#' In addition method 7, a log-normal version of method 1 has been implemented.
#' Method 1: The average signal + 'k' * the standard deviation.
#' Method 2: The lowest height whose empirical cumulative fraction exceeds
#' 'rank_t'. Tied heights share their cumulative fraction. At rank 1 the
#' maximum observed height is returned.
#' Method 4: Utilize the mean and standard deviation and the critical value obtained
#' from the t-distribution for confidence interval 'alpha' (one-sided) and observed
#' peaks analyzed (i.e. not masked) minus one as degrees of freedom, and the number
#' of samples.
#' Method 7: The average natural logarithm of the signal + k * the standard deviation.
#'
#' If samples containing DNA are used, a range around the allelic peaks can be masked
#' from the analysis to discard peaks higher than the noise. Masking can be within
#' each dye or across all dye channels.
#' Similarly a range around the peaks of the internal lane standard (ILS) can be
#' masked across all dye channels. Which can bleed-through in week samples
#' (i.e. negative controls)
#' The mean, standard deviation, and number of peaks are calculated per dye per sample,
#' per sample, globally across all samples, and globally across all samples per dye,
#' for each method to estimate AT. Also the complete percentile rank list is calculated.
#'
#' @param data a data frame containing at least 'Dye.Sample.Peak',
#'  'Sample.File.Name', 'Marker', 'Allele', 'Height', and 'Data.Point'.
#' @param ref a data frame containing at least
#'  'Sample.Name', 'Marker', 'Allele'.
#' @param mask_height logical to indicate if high peaks should be masked.
#' @param height integer for global lower peak height threshold for peaks
#' to be excluded from the analysis. Active if 'mask_height=TRUE.
#' @param mask_sample logical to indicate if sample allelic peaks should be masked.
#' @param per_dye logical TRUE if sample peaks should be masked per dye channel.
#' FALSE if sample peaks should be masked globally across dye channels.
#' @param range_sample integer to specify the masking range in (+/-) data points.
#' Active if mask_sample=TRUE.
#' @param mask_ils logical to indicate if internal lane standard peaks should be masked.
#' @param range_ils integer to specify the masking range in (+/-) data points.
#' Active if mask_ils=TRUE.
#' @param k numeric factor for the desired confidence level (method AT1).
#' @param alpha numeric one-sided confidence interval to obtain the
#' critical value from the t-distribution (method AT4).
#' @param rank_t numeric percentile rank threshold (method AT2).
#' @param ignore_case logical to indicate if sample matching should ignore case.
#' @param word logical to indicate if word boundaries should be added before sample matching.
#' @param debug logical to indicate if debug information should be printed.
#'
#' @return list of three data frames. The first with result per dye per sample,
#'  per sample, globally across all samples, and globally across all samples
#'  per dye, for each method. The second is the complete percentile rank list.
#'  The third is the masked raw data used for calculation to enable manual
#'  check of the result.
#'
#' @export
#'
#' @importFrom stats sd qt
#' @importFrom utils str head tail
#' @importFrom data.table data.table setnames
#'
#' @seealso \code{\link{maskAT}}
#'
#' @references
#'  J. Bregu et.al.,
#'   Analytical thresholds and sensitivity: establishing RFU thresholds for
#'   forensic DNA analysis, J. Forensic Sci. 58 (1) (2013) 120-129,
#'   ISSN 1556-4029, DOI: 10.1111/1556-4029.12008.
#' \doi{10.1111/1556-4029.12008}
#'
#'

calculate_at <- function(data, ref = NULL, mask_height = TRUE, height = 500,
                        mask_sample = TRUE, per_dye = TRUE, range_sample = 20,
                        mask_ils = TRUE, range_ils = 10,
                        k = 3, rank_t = 0.99, alpha = 0.01,
                        ignore_case = TRUE, word = FALSE, debug = FALSE) {
  if (debug) {
    print(paste("IN:", match.call()[[1]]))
    print("Parameters:")
    print("data")
    print(str(data))
    print("ref")
    print(str(ref))
    print("mask_height")
    print(mask_height)
    print("height")
    print(height)
    print("mask_sample")
    print(mask_sample)
    print("per_dye")
    print(per_dye)
    print("range_sample")
    print(range_sample)
    print("mask_ils")
    print(mask_ils)
    print("range_ils")
    print(range_ils)
    print("k")
    print(k)
    print("rank_t")
    print(rank_t)
    print("alpha")
    print(alpha)
    print("ignore_case")
    print(ignore_case)
    print("word")
    print(word)
  }

  # Check data ----------------------------------------------------------------

  if (is.null(data$Dye.Sample.Peak)) {
    stop("'data' must contain a column 'Dye.Sample.Peak'")
  }

  if (is.null(data$Sample.File.Name)) {
    stop("'data' must contain a column 'Sample.File.Name'")
  }

  if (is.null(data$Marker)) {
    stop("'data' must contain a column 'Marker'")
  }

  if (is.null(data$Allele)) {
    stop("'data' must contain a column 'Allele'")
  }

  if (is.null(data$Height)) {
    stop("'data' must contain a column 'Height'")
  }

  if (is.null(data$Data.Point)) {
    stop("'data' must contain a column 'Data.Point'")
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

  if (sum(grepl("Data.Point", names(data))) > 1) {
    stop("'data' must be in 'slim' format",
      call. = TRUE
    )
  }

  if (!is.null(ref)) {
    if (is.null(ref$Sample.Name)) {
      stop("'ref' must contain a column 'Sample.Name'")
    }

    if (is.null(ref$Marker)) {
      stop("'ref' must contain a column 'Marker'")
    }

    if (is.null(ref$Allele)) {
      stop("'ref' must contain a column 'Allele'")
    }

    # Check if slim format.
    if (sum(grepl("Allele", names(ref))) > 1) {
      stop("'ref' must be in 'slim' format",
        call. = TRUE
      )
    }
  }

  # Check parameters.
  if (!is.logical(mask_height)) {
    stop("'mask_height' must be logical",
      call. = TRUE
    )
  }

  if (!is.numeric(height)) {
    stop("'height' must be numeric",
      call. = TRUE
    )
  }

  if (!is.logical(mask_sample)) {
    stop("'mask_sample' must be logical",
      call. = TRUE
    )
  }

  if (!is.logical(per_dye)) {
    stop("'per_dye' must be logical",
      call. = TRUE
    )
  }

  if (!is.numeric(range_sample)) {
    stop("'range_sample' must be numeric",
      call. = TRUE
    )
  }

  if (!is.logical(mask_ils)) {
    stop("'mask_ils' must be logical",
      call. = TRUE
    )
  }

  if (!is.numeric(range_ils)) {
    stop("'range_ils' must be numeric",
      call. = TRUE
    )
  }

  if (!is.numeric(k)) {
    stop("'k' must be numeric",
      call. = TRUE
    )
  }

  if (!is.numeric(rank_t) || length(rank_t) != 1L || !is.finite(rank_t) ||
    rank_t < 0 || rank_t > 1) {
    stop("'rank_t' must be a probability between 0 and 1",
      call. = TRUE
    )
  }

  if (!is.numeric(alpha)) {
    stop("'alpha' must be numeric",
      call. = TRUE
    )
  }

  if (!is.logical(ignore_case)) {
    stop("'ignore_case' must be logical",
      call. = TRUE
    )
  }

  if (!is.logical(word)) {
    stop("'word' must be logical",
      call. = TRUE
    )
  }

  if (!is.logical(debug)) {
    stop("'debug' must be logical",
      call. = TRUE
    )
  }

  # Prepare -------------------------------------------------------------------

  if (!all(c("Masked", "Dye") %in% names(data))) {
    # Mask data for AT calculation
    # (need to be separate function to enable control plots in GUI).
    data <- mask_at(
      data = data, ref = ref, mask_height = mask_height, height = height,
      mask_sample = mask_sample, per_dye = per_dye, range_sample = range_sample,
      mask_ils = mask_ils, range_ils = range_ils,
      ignore_case = ignore_case, word = word, debug = debug
    )
  }

  # Get all dyes.
  dyes <- as.character(unique(data$Dye))
  dyeILS <- unique(data$Dye[data$ILS])
  dyesKit <- setdiff(dyes, dyeILS)

  # Get number of samples.
  nSamples <- length(unique(data$Sample.File.Name))

  # Internal functions --------------------------------------------------------

  # Function to calculate the percentile rank .
  percentileRank <- function(x) rank(x, ties.method = "max") / length(x)

  # Function to get height above a percentile.
  rankThreshold <- function(x, t) {
    x <- sort(x[is.finite(x)])
    if (!length(x)) return(NA_real_)
    index <- which(seq_along(x) / length(x) > t)[1L]
    x[if (is.na(index)) length(x) else index]
  }

  # Convert -------------------------------------------------------------------

  # Check ILS dye.
  if (length(dyeILS) == 0) {
    message("No ILS dye found!")
    message("Identified dyes: ", paste(dyes, collapse = ", "))
  }

  # Keep unmasked observations from the kit dyes.
  kept <- which(data$Masked == FALSE & !data$Dye %in% dyeILS)
  if (!length(kept)) {
    stop("No unmasked peaks remain for analytical threshold calculation.", call. = FALSE)
  }
  dt <- data[kept, ]

  # Convert to data.table for performance.
  dt <- data.table::data.table(dt)

  # Analyse1 ------------------------------------------------------------------

  # Calculate for sample per dye.
  at.sample.dye <- dt[, list(
    Dye.Mean = mean(Height, na.rm = TRUE),
    Dye.Sd = sd(Height, na.rm = TRUE),
    Dye.Mean.ln = mean(log(Height), na.rm = TRUE),
    Dye.Sd.ln = sd(log(Height), na.rm = TRUE),
    Dye.Peaks = sum(Masked == FALSE),
    Dye.AT2 = rankThreshold(Height, rank_t)
  ),
  by = list(Sample.File.Name, Dye)
  ]

  # Extract AT2 and remove from dataset to get final row order correct.
  at.sample.dye.AT2 <- at.sample.dye$Dye.AT2
  at.sample.dye$Dye.AT2 <- NULL

  # Calculate globally for each dye.
  at.dye <- dt[, list(
    Mean = mean(Height, na.rm = TRUE),
    Sd = sd(Height, na.rm = TRUE),
    Mean.ln = mean(log(Height), na.rm = TRUE),
    Sd.ln = sd(log(Height), na.rm = TRUE),
    Peaks = sum(Masked == FALSE),
    AT2 = rankThreshold(Height, rank_t)
  ),
  by = list(Dye)
  ]

  # Align global statistics with kit dyes, including dyes with no unmasked peaks.
  at.dye <- at.dye[match(dyesKit, as.character(at.dye$Dye)), ]

  # Join each observed sample/dye pair to its sample-level statistics.
  at.sample <- dt[, list(
    Sample.Mean = mean(Height, na.rm = TRUE),
    Sample.Sd = sd(Height, na.rm = TRUE),
    Sample.Mean.ln = mean(log(Height), na.rm = TRUE),
    Sample.Sd.ln = sd(log(Height), na.rm = TRUE),
    Sample.Peaks = sum(Masked == FALSE),
    Sample.AT2 = rankThreshold(Height, rank_t)
  ),
  by = list(Sample.File.Name)
  ]
  at.sample.dye <- dplyr::left_join(at.sample.dye, at.sample, by = "Sample.File.Name")

  # Restore AT2 after AT1 to preserve the result's column order.
  at.sample.AT2 <- at.sample.dye$Sample.AT2
  at.sample.dye$Sample.AT2 <- NULL

  # Calculate globally for all data.
  at.global <- dt[, list(
    Mean = mean(Height, na.rm = TRUE),
    Sd = sd(Height, na.rm = TRUE),
    Peaks = sum(Masked == FALSE),
    Mean.ln = mean(log(Height), na.rm = TRUE),
    Sd.ln = sd(log(Height), na.rm = TRUE),
    AT2 = rankThreshold(Height, rank_t)
  )]

  # Join the result.
  at.sample.dye$Global.Mean <- rep(at.global$Mean, nrow(at.sample.dye))
  at.sample.dye$Global.Sd <- rep(at.global$Sd, nrow(at.sample.dye))
  at.sample.dye$Global.Mean.ln <- rep(at.global$Mean.ln, nrow(at.sample.dye))
  at.sample.dye$Global.Sd.ln <- rep(at.global$Sd.ln, nrow(at.sample.dye))
  at.sample.dye$Global.Peaks <- rep(at.global$Peaks, nrow(at.sample.dye))

  # Calculate AT1.
  at.sample.dye$Dye.AT1 <- at.sample.dye$Dye.Mean + k * at.sample.dye$Dye.Sd
  at.sample.dye$Sample.AT1 <- at.sample.dye$Sample.Mean + k * at.sample.dye$Sample.Sd
  at.sample.dye$Global.AT1 <- at.sample.dye$Global.Mean + k * at.sample.dye$Global.Sd

  # Calculate AT1 per dye.
  at.dye$AT1 <- at.dye$Mean + k * at.dye$Sd
  for (d in seq(along = dyesKit)) {
    colName <- paste("Global", dyesKit[d], "AT1", sep = ".")
    colVal <- rep(at.dye$AT1[d], nrow(at.sample.dye))
    colCnt <- length(colVal)
    dtNew <- data.table::data.table(col = colVal)
    data.table::setnames(dtNew, colName)
    at.sample.dye <- data.table::data.table(at.sample.dye, dtNew)
  }

  # Add AT2 results.
  at.sample.dye$Dye.AT2 <- at.sample.dye.AT2
  at.sample.dye$Sample.AT2 <- at.sample.AT2
  at.sample.dye$Global.AT2 <- rep(at.global$AT2, nrow(at.sample.dye))

  # Add AT2 per dye.
  for (d in seq(along = dyesKit)) {
    colName <- paste("Global", dyesKit[d], "AT2", sep = ".")
    colVal <- rep(at.dye$AT2[d], nrow(at.sample.dye))
    colCnt <- length(colVal)
    dtNew <- data.table::data.table(col = colVal)
    data.table::setnames(dtNew, colName)
    at.sample.dye <- data.table::data.table(at.sample.dye, dtNew)
  }

  # Calculate AT4.
  # Note: Actually no point using t-distribution since degrees of freedom
  # (number of observations - 1) are large (>100).
  at.sample.dye$Dye.AT4 <- at.sample.dye$Dye.Mean + abs(qt(alpha, at.sample.dye$Dye.Peaks - 1)) * (1 + 1 / 1)^0.5 * at.sample.dye$Dye.Sd
  at.sample.dye$Sample.AT4 <- at.sample.dye$Sample.Mean + abs(qt(alpha, at.sample.dye$Sample.Peaks - 1)) * (1 + 1 / 1)^0.5 * at.sample.dye$Sample.Sd
  at.sample.dye$Global.AT4 <- at.sample.dye$Global.Mean + abs(qt(alpha, at.sample.dye$Global.Peaks - 1)) * (1 + 1 / nSamples)^0.5 * at.sample.dye$Global.Sd

  # Calculate AT4 per dye.
  at.dye$AT4 <- at.dye$Mean + abs(qt(alpha, at.dye$Peaks - 1)) * (1 + 1 / 1)^0.5 * at.dye$Sd
  for (d in seq(along = dyesKit)) {
    colName <- paste("Global", dyesKit[d], "AT4", sep = ".")
    colVal <- rep(at.dye$AT4[d], nrow(at.sample.dye))
    colCnt <- length(colVal)
    dtNew <- data.table::data.table(col = colVal)
    data.table::setnames(dtNew, colName)
    at.sample.dye <- data.table::data.table(at.sample.dye, dtNew)
  }

  # Calculate AT7.
  at.sample.dye$Dye.AT7 <- exp(at.sample.dye$Dye.Mean.ln + k * at.sample.dye$Dye.Sd.ln)
  at.sample.dye$Sample.AT7 <- exp(at.sample.dye$Sample.Mean.ln + k * at.sample.dye$Sample.Sd.ln)
  at.sample.dye$Global.AT7 <- exp(at.sample.dye$Global.Mean.ln + k * at.sample.dye$Global.Sd.ln)

  # Calculate AT7 per dye.
  at.dye$AT7 <- exp(at.dye$Mean.ln + k * at.dye$Sd.ln)
  for (d in seq(along = dyesKit)) {
    colName <- paste("Global", dyesKit[d], "AT7", sep = ".")
    colVal <- rep(at.dye$AT7[d], nrow(at.sample.dye))
    colCnt <- length(colVal)
    dtNew <- data.table::data.table(col = colVal)
    data.table::setnames(dtNew, colName)
    at.sample.dye <- data.table::data.table(at.sample.dye, dtNew)
  }

  # Finally -------------------------------------------------------------------

  # Add number of samples.
  at.sample.dye$Total.Samples <- nSamples

  # Convert back to data.frame.
  res1 <- data.frame(at.sample.dye)


  # Analyse2 ------------------------------------------------------------------

  # Calculate complete percentile rank list.
  ranked_heights <- sort(dt$Height[is.finite(dt$Height)])
  res2 <- data.frame(
    Height = unique(ranked_heights),
    Rank = unique(percentileRank(ranked_heights)),
    Observations = rle(ranked_heights)$lengths
  )

  # Masked data ---------------------------------------------------------------

  # Convert back to data.frame.
  res3 <- data.frame(data)


  if (debug) {
    print("str(res1)")
    print(str(res1))
    print("head(res1)")
    print(head(res1))
    print("tail(res1)")
    print(tail(res1))
    print("str(res2)")
    print(str(res2))
    print("head(res2)")
    print(head(res2))
    print("tail(res2)")
    print(tail(res2))
    print("str(res3)")
    print(str(res3))
    print("head(res3)")
    print(head(res3))
    print("tail(res3)")
    print(tail(res3))
  }

  if (debug) {
    print(paste("EXIT:", match.call()[[1]]))
  }

  # Record provenance on the final data frames after conversion.
  res <- list(res1, res2, res3)
  previous <- attr(data, "audit trail", exact = TRUE)
  f_call <- match.call()
  for (i in seq_along(res)) {
    attr(res[[i]], "audit trail") <- previous
    res[[i]] <- audit_trail(res[[i]], f_call, package = "strvalidator")
  }

  # Return result.
  return(res)
}
