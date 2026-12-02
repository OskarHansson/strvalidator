#' Check sizing precision across injections and capillaries
#'
#' Calculate how much fragment sizes vary within each injection and how much
#' the injection averages vary. Use a plate plan and a verified profile to see
#' which expected allele observations are missing or unusable.
#'
#' @param data A slimmed peak table with one row per called allele and columns
#'   `Run.Name`, `Cap`, `Sample.Type`, `Marker`, `Allele`, and `Size`.
#'   Analyse one plate and one instrument at a time. In observed-data mode,
#'   use optional `Profile.ID` values to keep different materials or planned
#'   occupancies separate. Otherwise all eligible wells are treated as one group.
#' @param kit_sizes Optional table with one nominal size per `Marker` and
#'   `Allele`, in a column called `Size`. For example,
#'   `get_kit("Fusion 6C", what = "Size")`. Missing nominal sizes leave the
#'   nominal deviation fields blank.
#' @param plate_id Label for the plate in the results.
#' @param include_ladder Include wells marked as allelic ladders? The default
#'   suits a study that uses the true ladder as a reference and the remaining
#'   wells as test material.
#' @param plate_plan Optional table with one row per planned well and columns
#'   `Run.Name` and `Cap`, using the same identifiers as the peak table.
#'   List test wells only, or use `Sample.Type` to mark true allelic ladder
#'   wells. Use `Profile.ID` when different wells have different reference
#'   profiles. Supply `expected_profile` together with this table.
#' @param expected_profile Optional table with a row for each distinct expected
#'   `Marker` and `Allele` in the verified test material. List one row for
#'   a homozygous allele. If the plate plan uses `Profile.ID`, supply the same
#'   column here. Allele labels such as `9.3` are best imported as text.
#'
#' @details
#' For a 24-capillary injection with one true ladder and 23 wells containing the
#' same pseudo-ladder, enter the 23 test wells in the plan and supply the
#' pseudo-ladder profile once. The plan gives 23 expected observations per
#' profile allele. This includes alleles or entire injections missing from the
#' peak export. List the actual test wells for each injection when the ladder
#' rotates or the plate is partly filled. The plan records the study design
#' recommended by ENFSI and helps document which capillary positions were
#' covered for SWGDAM validation.
#'
#' If the plan and profile are omitted, each marker and allele is assigned the
#' highest usable capillary count in any comparable injection. Use this
#' suggestion to flag lower counts and review it against the study design. A
#' peak absent from every injection is invisible to this estimate. Completeness
#' and the number of missing observations stay unknown in this mode.
#'
#' An expected allele is observed if its label appears in the correct well.
#' It is usable for sizing when there is exactly one matching row and its size
#' is a finite positive number. All rows for a duplicate well/marker/allele are set aside
#' for review. Off-ladder calls and unexpected calls are reported separately.
#'
#' A standard deviation (SD) describes the spread of the measured sizes.
#' The population SD describes the wells or injections actually measured.
#' At least two usable values are needed for an SD. The across-injection
#' table includes means from partially observed injections and reports how
#' many injections were usable and how many were complete. The deviation
#' columns describe distance from nominal kit size. A separate comparison
#' with the measured allelic ladder is needed to assess the ENFSI 0.5 bp window.
#'
#' @return A list of two tables. `within` shows results by injection, profile,
#'   marker and allele. `N.Expected.Alleles` is the planned count or suggested
#'   count and `Expected.Source` identifies which was used. `N.Observed.Alleles`
#'   counts wells with a matching call, `N.Usable.Alleles` counts those used
#'   for sizing, and `N.Unusable.Alleles` counts observed wells set aside.
#'   `N.Duplicate.Caps` and `N.Invalid.Size.Caps` explain why wells were set
#'   aside. A well can have both problems.
#'   `N.Missing.Alleles` and `Obs.Complete` describe planned coverage.
#'   `Missing.Caps` and `Unusable.Caps` identify the capillaries to review.
#'   `N.Below.Suggestion` shows the shortfall against an estimated count.
#'   `Mean.Dev`, `Min.Dev`, and `Max.Dev` are absolute deviations from nominal
#'   kit size. `across` gives the mean, SD and range endpoints of the available
#'   injection averages. `N.Runs` counts averages used, and `N.Planned.Runs`
#'   and `N.Complete.Runs` give planned coverage.
#'
#' @references
#' ENFSI DNA Working Group (2023).
#' \emph{Guideline for internal validation/verification of various aspects of
#' the DNA profiling process}. DNA-GDL-002, sections 5.1 and 5.6.
#' \url{https://enfsi.eu/wp-content/uploads/2024/02/ENFSI-Validation-Guideline-04012024.pdf}
#'
#' SWGDAM (2026). \emph{Autosomal Multiplex Kit Internal Validation Module},
#' sections 4.2 and 4.3. \url{https://www.swgdam.org/_files/ugd/c380e4_d26decb4e4d44c4cb51e3ed45f9b9eea.pdf}
#'
#' @examples
#' peaks <- data.frame(
#'   Run.Name = "Injection1", Cap = 1:2, Sample.Type = "Sample",
#'   Marker = "TH01", Allele = "9.3", Size = c(155.20, 155.30)
#' )
#' plan <- data.frame(Run.Name = "Injection1", Cap = 1:3)
#' profile <- data.frame(Marker = "TH01", Allele = "9.3")
#' calculate_precision(peaks, plate_plan = plan, expected_profile = profile)$within
#' @md
#' @export
calculate_precision <- function(
  data,
  kit_sizes = NULL,
  plate_id = "Plate1",
  include_ladder = FALSE,
  plate_plan = NULL,
  expected_profile = NULL
) {
  if (xor(is.null(plate_plan), is.null(expected_profile))) {
    stop("Supply both the plate plan and expected profile for planned coverage.", call. = FALSE)
  }
  if (!is.character(plate_id) || length(plate_id) != 1L ||
    is.na(plate_id) || !nzchar(trimws(plate_id))) {
    stop("Provide one nonempty label for the plate.", call. = FALSE)
  }
  if (!is.logical(include_ladder) || length(include_ladder) != 1L || is.na(include_ladder)) {
    stop("Set include_ladder to TRUE or FALSE.", call. = FALSE)
  }

  well_key <- c("Run.Name", "Cap")
  allele_key <- c("Marker", "Allele")
  group_key <- c("Run.Name", "Profile.ID", allele_key)
  peak_key <- c(well_key, "Profile.ID", allele_key)
  check_precision_columns(data, c(well_key, "Sample.Type", allele_key, "Size"), "Peak table")
  for (key in intersect(c("Plate.ID", "Instrument.ID"), names(data))) {
    if (length(unique(stats::na.omit(precision_text(data[[key]])))) > 1L) {
      stop("Analyse one plate and instrument at a time. Multiple ", key, " values were found.", call. = FALSE)
    }
  }

  data <- as.data.frame(data)
  data_has_profile <- "Profile.ID" %in% names(data)
  if (!data_has_profile) {
    data$Profile.ID <- rep("Reference", nrow(data))
  }
  peaks <- data |>
    dplyr::transmute(
      Run.Name = precision_text(.data$Run.Name),
      Cap = precision_capillary(.data$Cap),
      Sample.Type = precision_text(.data$Sample.Type),
      Profile.ID = precision_text(.data$Profile.ID),
      Marker = precision_text(.data$Marker),
      Allele = precision_text(.data$Allele),
      Size = precision_number(.data$Size)
    )
  peaks <- precision_test_wells(peaks, include_ladder)

  off_ladder <- toupper(peaks$Allele) %in% c("OL", "OFF LADDER", "OFF-LADDER")
  assigned <- !is.na(peaks$Run.Name) & !is.na(peaks$Cap)
  planned <- !is.null(plate_plan)
  if (planned) {
    has_profile_ids <- "Profile.ID" %in% names(plate_plan)
    if (!has_profile_ids && dplyr::n_distinct(peaks$Profile.ID, na.rm = TRUE) > 1L) {
      stop("Use Profile.ID in the plan and expected profile for different test materials.", call. = FALSE)
    }
    expected <- precision_expected_peaks(plate_plan, expected_profile, include_ladder)
    wells <- dplyr::distinct(expected, .data$Run.Name, .data$Cap, .data$Profile.ID)
    assigned_peaks <- dplyr::left_join(
      dplyr::rename(peaks, Observed.Profile = "Profile.ID"), wells,
      by = well_key, na_matches = "never"
    )
    matches_profile <- !is.na(assigned_peaks$Profile.ID)
    if (has_profile_ids && data_has_profile) {
      matches_profile <- matches_profile & !is.na(assigned_peaks$Observed.Profile) &
        assigned_peaks$Observed.Profile == assigned_peaks$Profile.ID
    }
    assigned_peaks$Profile.ID[!matches_profile] <- NA_character_
  } else {
    assigned_peaks <- peaks
  }
  assigned <- assigned & !is.na(assigned_peaks$Profile.ID)
  called <- assigned & !off_ladder & !is.na(peaks$Allele) & !is.na(peaks$Marker)
  calls <- assigned_peaks[called, c(peak_key, "Size")]

  # A duplicate call leaves the true measurement uncertain for this well.
  observations <- calls |>
    dplyr::group_by(dplyr::across(dplyr::all_of(peak_key))) |>
    dplyr::summarise(
      Duplicate = dplyr::n() > 1L,
      Invalid.Size = any(!is.finite(.data$Size) | .data$Size <= 0),
      Size = if (.data$Duplicate || .data$Invalid.Size) NA_real_ else dplyr::first(.data$Size),
      .groups = "drop"
    )
  if (planned) {
    unexpected <- nrow(dplyr::anti_join(calls, expected, by = peak_key))
    observations <- dplyr::left_join(expected, observations, by = peak_key)
  } else {
    unexpected <- 0L
  }

  # Nominal size is only used for the deviation columns.
  kit <- precision_nominal_sizes(kit_sizes)
  observations <- observations |>
    dplyr::left_join(kit, by = allele_key) |>
    dplyr::mutate(Abs.Dev = abs(.data$Size - .data$Expected.Size))

  within <- observations |>
    dplyr::group_by(dplyr::across(dplyr::all_of(group_key))) |>
    dplyr::summarise(
      N.Expected.Alleles = if (planned) dplyr::n() else NA_integer_,
      N.Observed.Alleles = sum(!is.na(.data$Duplicate)),
      N.Usable.Alleles = sum(is.finite(.data$Size)),
      N.Duplicate.Caps = sum(.data$Duplicate, na.rm = TRUE),
      N.Invalid.Size.Caps = sum(.data$Invalid.Size, na.rm = TRUE),
      Missing.Caps = if (planned) {
        paste(sort(.data$Cap[is.na(.data$Duplicate)]), collapse = ", ")
      } else {
        NA_character_
      },
      Unusable.Caps = paste(sort(.data$Cap[!is.na(.data$Duplicate) & !is.finite(.data$Size)]), collapse = ", "),
      Mean.Size = precision_stat(.data$Size, mean),
      SD = sd_pop(.data$Size, na_rm = TRUE),
      Min.Size = precision_stat(.data$Size, min),
      Max.Size = precision_stat(.data$Size, max),
      Mean.Dev = precision_stat(.data$Abs.Dev, mean),
      Min.Dev = precision_stat(.data$Abs.Dev, min),
      Max.Dev = precision_stat(.data$Abs.Dev, max),
      .groups = "drop"
    )

  if (!planned) {
    runs <- dplyr::distinct(assigned_peaks[assigned, ], .data$Run.Name, .data$Profile.ID)
    within <- precision_suggest_counts(within, runs, group_key)
  }
  within <- within |>
    dplyr::mutate(
      Plate = plate_id,
      Expected.Source = if (planned) "Plate plan and verified profile" else "Estimated from observed data",
      N.Unusable.Alleles = .data$N.Observed.Alleles - .data$N.Usable.Alleles,
      N.Missing.Alleles = if (planned) .data$N.Expected.Alleles - .data$N.Observed.Alleles else NA_integer_,
      Obs.Complete = if (planned) .data$N.Usable.Alleles == .data$N.Expected.Alleles else NA,
      N.Below.Suggestion = if (planned) NA_integer_ else .data$N.Expected.Alleles - .data$N.Usable.Alleles
    ) |>
    dplyr::relocate("Plate")

  across <- within |>
    dplyr::group_by(.data$Plate, .data$Profile.ID, .data$Marker, .data$Allele, .data$Expected.Source) |>
    dplyr::summarise(
      N.Runs = sum(.data$N.Usable.Alleles > 0L),
      N.Planned.Runs = if (planned) dplyr::n() else NA_integer_,
      N.Complete.Runs = if (planned) sum(.data$Obs.Complete) else NA_integer_,
      Mean.Size.Mean = precision_stat(.data$Mean.Size, mean),
      Mean.Size.SD = sd_pop(.data$Mean.Size, na_rm = TRUE),
      Mean.Size.Min = precision_stat(.data$Mean.Size, min),
      Mean.Size.Max = precision_stat(.data$Mean.Size, max),
      .groups = "drop"
    )

  issues <- c(
    "Rows with no matching well or profile" = sum(!assigned),
    "Off-ladder calls" = sum(off_ladder & assigned),
    "Sized rows with no marker or allele label" = sum(
      assigned & is.finite(peaks$Size) & (is.na(peaks$Marker) | is.na(peaks$Allele))
    ),
    "Unexpected allele calls" = unexpected,
    "Missing planned observations" = sum(within$N.Missing.Alleles, na.rm = TRUE),
    "Observed wells with unusable measurements" = sum(within$N.Unusable.Alleles)
  )
  issues <- issues[issues > 0L]
  if (length(issues)) {
    warning(
      "Review sizing observations. ",
      paste(sprintf("%s (%d)", names(issues), issues), collapse = ", "), ".",
      call. = FALSE
    )
  }

  f_call <- match.call()
  list(
    within = audit_trail(within, f_call, package = "strvalidator"),
    across = audit_trail(across, f_call, package = "strvalidator")
  )
}

# Make keys comparable while keeping microvariant labels as text.
precision_text <- function(x) {
  dplyr::na_if(trimws(as.character(x)), "")
}

precision_number <- function(x) {
  if (is.numeric(x) && !is.complex(x)) as.double(x) else suppressWarnings(as.numeric(as.character(x)))
}

precision_capillary <- function(x) {
  x <- precision_number(x)
  valid <- is.finite(x) & x > 0 & x <= .Machine$integer.max & x == trunc(x)
  as.integer(ifelse(valid, x, NA_real_))
}

check_precision_columns <- function(data, required, label) {
  if (!is.data.frame(data)) {
    stop(label, " must be a table.", call. = FALSE)
  }
  missing <- setdiff(required, names(data))
  if (length(missing)) {
    stop(label, " is missing columns: ", paste(missing, collapse = ", "), ".", call. = FALSE)
  }
}

precision_test_wells <- function(data, include_ladder) {
  if (!include_ladder) {
    data <- data[!grepl("allelic ladder", data$Sample.Type, ignore.case = TRUE), ]
  }
  data
}

# Expand each planned well by the distinct alleles in its verified profile.
precision_expected_peaks <- function(plate_plan, expected_profile, include_ladder) {
  well_key <- c("Run.Name", "Cap")
  allele_key <- c("Marker", "Allele")
  check_precision_columns(plate_plan, well_key, "Plate plan")
  check_precision_columns(expected_profile, allele_key, "Expected profile")

  plan_has_id <- "Profile.ID" %in% names(plate_plan)
  if (plan_has_id != ("Profile.ID" %in% names(expected_profile))) {
    stop("Use Profile.ID in both the plate plan and expected profile, or omit it from both.", call. = FALSE)
  }
  plate_plan <- as.data.frame(plate_plan)
  expected_profile <- as.data.frame(expected_profile)
  if (!"Sample.Type" %in% names(plate_plan)) {
    plate_plan$Sample.Type <- rep(NA_character_, nrow(plate_plan))
  }
  if (!plan_has_id) {
    plate_plan$Profile.ID <- rep("Reference", nrow(plate_plan))
    expected_profile$Profile.ID <- rep("Reference", nrow(expected_profile))
  }
  wells <- plate_plan |>
    dplyr::transmute(
      Run.Name = precision_text(.data$Run.Name),
      Cap = precision_capillary(.data$Cap),
      Sample.Type = precision_text(.data$Sample.Type),
      Profile.ID = precision_text(.data$Profile.ID)
    )
  if (anyNA(wells[well_key]) || anyDuplicated(wells[well_key])) {
    stop("Each planned well must have a unique Run.Name and positive whole-number Cap.", call. = FALSE)
  }
  wells <- precision_test_wells(wells, include_ladder)
  if (!nrow(wells)) {
    stop("The plate plan has no wells to check.", call. = FALSE)
  }

  profile <- expected_profile |>
    dplyr::transmute(
      Profile.ID = precision_text(.data$Profile.ID),
      Marker = precision_text(.data$Marker),
      Allele = precision_text(.data$Allele)
    )
  if (anyNA(profile) || any(toupper(profile$Allele) %in% c("OL", "OFF LADDER", "OFF-LADDER"))) {
    stop("The expected profile needs a marker and a verified allele label for every row.", call. = FALSE)
  }
  if (anyDuplicated(profile)) {
    stop("List each distinct allele once per marker and profile.", call. = FALSE)
  }
  if (anyNA(wells$Profile.ID) || !all(wells$Profile.ID %in% profile$Profile.ID)) {
    stop("Every eligible planned well needs a matching expected profile.", call. = FALSE)
  }

  merge(wells[c(well_key, "Profile.ID")], profile, by = "Profile.ID", sort = FALSE)
}

# Add rows for zero observations in injections present in the export and
# use the highest usable count for each allele in comparable injections.
precision_suggest_counts <- function(within, runs, group_key) {
  alleles <- dplyr::distinct(within, .data$Profile.ID, .data$Marker, .data$Allele)
  groups <- merge(runs, alleles, by = "Profile.ID", sort = FALSE)
  within |>
    dplyr::right_join(groups, by = group_key) |>
    dplyr::mutate(
      dplyr::across(dplyr::starts_with("N."), ~ dplyr::coalesce(.x, 0L)),
      Unusable.Caps = dplyr::coalesce(.data$Unusable.Caps, "")
    ) |>
    dplyr::group_by(.data$Profile.ID, .data$Marker, .data$Allele) |>
    dplyr::mutate(N.Expected.Alleles = dplyr::na_if(max(c(0L, .data$N.Usable.Alleles)), 0L)) |>
    dplyr::ungroup()
}

precision_nominal_sizes <- function(kit_sizes) {
  if (is.null(kit_sizes)) {
    return(data.frame(Marker = character(), Allele = character(), Expected.Size = numeric()))
  }
  check_precision_columns(kit_sizes, c("Marker", "Allele", "Size"), "Kit sizes")
  kit <- kit_sizes |>
    dplyr::ungroup() |>
    dplyr::transmute(
      Marker = precision_text(.data$Marker), Allele = precision_text(.data$Allele),
      Expected.Size = precision_number(.data$Size)
    )
  key <- kit[c("Marker", "Allele")]
  if (anyNA(key) || anyDuplicated(key)) {
    stop("Kit sizes must have one row per marker and allele.", call. = FALSE)
  }
  kit$Expected.Size[!is.finite(kit$Expected.Size)] <- NA_real_
  kit
}

# A missing group has no mean, range endpoint, or standard deviation.
precision_stat <- function(x, fun) {
  x <- x[is.finite(x)]
  if (length(x)) fun(x) else NA_real_
}

sd_pop <- function(x, na_rm = FALSE) {
  if (na_rm) {
    x <- x[!is.na(x)]
  }
  if (length(x) < 2L) {
    return(NA_real_)
  }
  sqrt(mean((x - mean(x))^2))
}
