#' @title Calculate Capillary Balance
#'
#' @description
#' Calculates the ILS inter capillary balance.
#'
#' @details
#' Calculates the inter capillary balance for the internal lane standard (ILS).
#' Require information from both the 'samples_table' and the 'plot_table'.
#' The injection mapping supports GeneMapper ABI3500 and ABI3130 exports
#' with 96-well plate positions A01 through H12. Both tables must be from
#' the same run and use a single size standard and instrument type.
#' The bundled ILS definition is for CC5_ILS_500_IDX.
#'
#' @param samples_table data frame containing at least the columns
#'  'Sample.File', 'Sample.Name', 'Size.Standard', 'Instrument.Type',
#'  'Instrument.ID', 'Cap', 'Well', and 'SQ'.
#' @param plot_table data frame containing at least the columns
#'  'Sample.File.Name', 'Size', and 'Height'.
#' @param sq numeric threshold for 'Sizing Quality' (SQ).
#' @param run character string for run name.
#' @param debug logical indicating printing debug information.
#'
#' @return data.frame with with columns 'Instrument', 'Instrument.ID', 'Run',
#' 'Mean.Height', 'SQ', 'Injection', 'Capillary', 'Well', 'Comment'.
#'
#' @export
#'
#' @importFrom utils read.delim help head tail str
#' @importFrom graphics title
#'

calculate_capillary <- function(samples_table, plot_table, sq = 0, run = "", debug = FALSE) {
  if (debug) {
    print(paste("IN:", match.call()[[1]]))
  }

  # Check samples_table ---------------------------------------------------------

  if (is.null(samples_table$Sample.File)) {
    stop("'Sample.File' does not exist!")
  }

  if (is.null(samples_table$Sample.Name)) {
    stop("'Sample.Name' does not exist!")
  }

  if (is.null(samples_table$Size.Standard)) {
    stop("'Size.Standard' does not exist!")
  }

  if (is.null(samples_table$Instrument.Type)) {
    stop("'Instrument.Type' does not exist!")
  }

  if (is.null(samples_table$Instrument.ID)) {
    stop("'Instrument.ID' does not exist!")
  }

  if (is.null(samples_table$Cap)) {
    stop("'Cap' does not exist!")
  }

  if (is.null(samples_table$Well)) {
    stop("'Well' does not exist!")
  }

  if (is.null(samples_table$SQ)) {
    stop("'SQ' does not exist!")
  }

  # Check plot_table ------------------------------------------------------------

  if (is.null(plot_table$Sample.File.Name)) {
    stop("'Sample.File.Name' does not exist!")
  }

  if (is.null(plot_table$Size)) {
    stop("'Size' does not exist!")
  }

  if (is.null(plot_table$Height)) {
    stop("'Height' does not exist!")
  }

  #  if(is.null(plot_table$Data.Point)){
  #    stop("'Data.Point' does not exist!")
  #  }

  # Read size standard --------------------------------------------------------

  ilsName <- unique(samples_table$Size.Standard)

  if (length(ilsName) == 1L && !is.na(ilsName)) {
    filePath <- system.file("extdata", "ils.txt", package = "strvalidator", mustWork = TRUE)
    ils <- read.delim(filePath, stringsAsFactors = FALSE)
    sizes <- ils$sizeStdDefinition[ils$sizeStandardName == ilsName]
    if (!length(sizes)) stop("Unknown size standard: ", ilsName, call. = FALSE)

    if (debug) {
      print(paste("ILS definition loaded from", filePath))
      print(str(ils))
      print(head(ils))
      print(tail(ils))
    }
  } else {
    stop("Size standard name error: not found, or multiple.")
  }

  # Merge ---------------------------------------------------------------------

  # "Sample.File.Name" must be changed to "Sample.File" before mergin.
  # NB! Sample.File is the only common information.
  # NB! This mean that it is not possible to distinguish between re-injections (runs)!
  # NB! The only option if re-injections are used is to use positional information.
  # NB!  i.e. firs re-injection comes first followed by the second and so on...
  if (!"Sample.File" %in% names(plot_table)) {
    if ("Sample.File.Name" %in% names(plot_table)) {
      if (debug) {
        print("Change column names from:")
        print(names(plot_table))
      }

      # Change column name.
      colnames(plot_table)[which(colnames(plot_table) == "Sample.File.Name")] <- "Sample.File"

      if (debug) {
        print("To:")
        print(names(plot_table))
      }
    }
  }

  # Merge data frames.
  df <- merge(plot_table, samples_table, by = "Sample.File")

  # Prepare -------------------------------------------------------------------

  # Check data type of Height.
  if (is.character(df$Height)) {
    message("'Height' is character. Converting to numeric.")
    # Convert to numeric.
    df$Height <- as.numeric(df$Height)
  }

  # Check data type of Height.
  if (is.character(df$Size)) {
    message("'Size' is character. Converting to numeric.")
    # Convert to numeric.
    df$Size <- as.numeric(df$Size)
  }

  # Add information -----------------------------------------------------------

  # Get instrument type.
  instrument <- unique(df$Instrument.Type)
  if (length(instrument) != 1L || is.na(instrument)) {
    stop("The matched data must contain exactly one instrument type.", call. = FALSE)
  }
  capillary_count <- switch(instrument, ABI3500 = 24L, ABI3130 = 16L)
  if (is.null(capillary_count)) {
    stop("Specific information not available for instrument of type: ", instrument, call. = FALSE)
  }

  # GeneMapper exports the capillary number. Map the 96-well plate positions
  # to injections and use the same layout to label missing observations.
  well <- sprintf("%s%02d", rep(LETTERS[1:8], 12L), rep(seq_len(12L), each = 8L))
  lane <- match(df$Well, well)
  if (anyNA(lane)) stop("Expected 96-well plate positions A01 through H12.", call. = FALSE)
  injection <- rep(seq_len(96L / capillary_count), each = capillary_count)
  capillary <- rep(
    as.vector(t(matrix(seq_len(capillary_count), nrow = capillary_count / 8L))),
    times = 96L / capillary_count
  )
  df$Injection <- injection[lane]

  if (debug) {
    print("Extra information added:")
    print(head(df))
  }

  # Nothing to separeate one run (i.e. 4 injections of the same plate run in sequence.)
  # Solution is to create separate projects in GMIDX and export on run per file.
  # Separate per capillary instead.

  # Declare temporary vector variables.
  vecHeight <- vector()
  vecSQ <- vector()
  vecInj <- vector()
  vecCap <- vector()
  vecWell <- vector()
  vecCom <- vector()

  # Initiate row/lane index.
  r <- 1

  # Get instrument type.
  id <- unique(df$Instrument.ID)
  if (length(id) == 1) {
    instrumentID <- id
  } else {
    instrumentID <- NA
    message("Multiple instrument ID's present. Will use 'NA'.")
  }

  # Get all capillaries.
  cap <- unique(df$Cap)

  # Loop over all capillaries.
  for (c in seq(along = cap)) {
    # Make selection for current capillary.
    selCap <- df$Cap == cap[c]

    # Make selection for current capillary.
    inj <- unique(df$Injection)

    # Loop over all injections.
    for (i in seq(along = inj)) {
      # Make selection for current injection.
      selInj <- df$Injection == inj[i]

      # Make combined selection for current capillary and injection.
      selection <- selCap & selInj

      # Check if empty selection.
      if (sum(selection) != 0) {
        # Check current sizing quality.
        csq <- unique(df[selection, ]$SQ)

        # Expect only one value.
        if (length(csq) != 1) {
          stop(paste(
            "Error in dataset or selection",
            "\nCurrent capillary:", cap[c],
            "\nCurrent injection:", inj[i],
            "\nSQ:", paste(csq, collapse = "")
          ))
        }

        # Check if sizing quality pass threshold.
        # Default is 0, everything accepted.
        if (!(csq < sq)) {
          # Select one sample.
          # Sum peaks, remember to filter first!

          # Get peak sizes.
          pz <- df[selection, ]$Size

          # Get peak heights.
          ph <- df[selection, ]$Height

          if (debug) {
            print("Peak size:")
            print(pz)
            print("Peak heights:")
            print(ph)
          }

          # Filter peak heights not in ILS.
          ph <- ph[pz %in% sizes]

          if (debug) {
            print("Filtered peak heights:")
            print(ph)
          }

          # Calculate mean and save information in tmp vectors.
          vecHeight[r] <- mean(ph)
          vecSQ[r] <- unique(df[selection, ]$SQ)
          vecInj[r] <- unique(df[selection, ]$Injection)
          vecCap[r] <- unique(df[selection, ]$Cap)
          vecWell[r] <- unique(df[selection, ]$Well)
          vecCom[r] <- NA
        } else {
          # Size quality below threshold.

          vecHeight[r] <- NA
          vecSQ[r] <- unique(df[selection, ]$SQ)
          vecInj[r] <- unique(df[selection, ]$Injection)
          vecCap[r] <- unique(df[selection, ]$Cap)
          vecWell[r] <- unique(df[selection, ]$Well)
          vecCom[r] <- paste("SQ <", sq)
        }
      } else {
        # Data is missing.

        if (debug) {
          print(paste("Data is missing for capillary", cap[c], "injection", inj[i]))
        }

        vecHeight[r] <- NA
        vecSQ[r] <- NA
        vecInj[r] <- inj[i]
        vecCap[r] <- cap[c]
        expected <- capillary == as.integer(cap[c]) & injection == inj[i]
        vecWell[r] <- well[which(expected)[1L]]
        vecCom[r] <- "Missing"
      }

      # Increase vector index.
      r <- r + 1
    }
  }

  # Create result data frame.
  res <- data.frame(
    Instrument = instrument,
    Instrument.ID = instrumentID,
    Run = run,
    Mean.Height = vecHeight,
    SQ = vecSQ,
    Injection = vecInj,
    Capillary = vecCap,
    Well = vecWell,
    Comment = vecCom,
    stringsAsFactors = FALSE
  )

  # Update audit trail.
  res <- audit_trail(obj = res, f_call = match.call(), package = "strvalidator")

  if (debug) {
    print(paste("EXIT:", match.call()[[1]]))
  }

  # Return result.
  return(res)
}
