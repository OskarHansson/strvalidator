#' Plot serial-dilution heatmaps
#'
#' Plot the median of the available peak height ratios or stochastic threshold
#' estimates for each dilution amount and marker or model. Grey cells indicate
#' combinations with no finite value.
#'
#' @param data A nonempty data frame with results from one serial-dilution study.
#' @param amount_col Name of the column containing input DNA amounts.
#'   Use a single unit throughout. Values must be finite and nonnegative.
#' @param group_col Name of the column identifying markers or threshold models.
#' @param value_col Name of the numeric column to plot. Missing and non-finite
#'   values are omitted from the median.
#'
#' @details
#' For peak height ratio, add the DNA amount for each sample to the output of
#' \code{\link[=calculateHb]{calculate_hb()}} and use the default columns. Use the same
#' definition of \code{Hb} for all samples in the study.
#'
#' For stochastic threshold, combine the results of \code{\link[=calculateAllT]{calculate_all_t()}}
#' for each dilution amount and include the amount used in each analysis. Set
#' \code{group_col = "Explanatory_variable"} and select a point or conservative
#' threshold with \code{value_col}. Use the same model settings and accepted
#' dropout risk across amounts. The heatmap displays existing estimates.
#'
#' @return A ggplot object.
#' @export
#'
#' @examples
#' balance <- data.frame(
#'   Amount = c(0.125, 0.125, 0.25), Marker = "TH01", Hb = c(0.62, 0.72, 0.86)
#' )
#' plot_dilution_heatmap(balance)
#'
#' thresholds <- data.frame(
#'   Amount = c(0.125, 0.25), Explanatory_variable = "Random (Ph)",
#'   "P(dropout)=0.01@T" = c(60, 44), check.names = FALSE
#' )
#' plot_dilution_heatmap(thresholds, group_col = "Explanatory_variable",
#'                      value_col = "P(dropout)=0.01@T")
plot_dilution_heatmap <- function(data, amount_col = "Amount",
                                 group_col = "Marker", value_col = "Hb") {
  if (!is.data.frame(data) || nrow(data) == 0L) {
    stop("Supply a nonempty data frame of dilution results.", call. = FALSE)
  }

  columns <- list(amount_col, group_col, value_col)
  if (!all(vapply(columns, function(x) {
    is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x)
  }, logical(1)))) {
    stop("Supply one column name for each of amount, group and value.", call. = FALSE)
  }
  columns <- unlist(columns, use.names = FALSE)
  if (anyDuplicated(columns) || !all(columns %in% names(data))) {
    stop("Select three distinct columns present in the data.", call. = FALSE)
  }

  selected <- lapply(columns, function(column) data[[column]])
  if (!all(vapply(selected, function(x) is.atomic(x) && is.null(dim(x)), logical(1)))) {
    stop("Amount, group and value must each be a vector.", call. = FALSE)
  }

  amounts <- suppressWarnings(as.numeric(as.character(data[[amount_col]])))
  if (any(!is.finite(amounts) | amounts < 0)) {
    stop("Dilution amounts must be finite, nonnegative numbers.", call. = FALSE)
  }
  groups <- trimws(as.character(data[[group_col]]))
  if (anyNA(groups) || any(!nzchar(groups))) {
    stop("Each result needs a marker or model name.", call. = FALSE)
  }
  values <- data[[value_col]]
  if (!is.numeric(values)) {
    stop("The value column must be numeric.", call. = FALSE)
  }

  cells <- tibble::tibble(amount = amounts, group = groups, value = values) |>
    dplyr::group_by(.data$amount, .data$group) |>
    dplyr::summarise(value = stats::median(.data$value[is.finite(.data$value)]),
                     .groups = "drop") |>
    tidyr::complete(.data$amount, .data$group) |>
    dplyr::mutate(
      amount = factor(.data$amount, levels = sort(unique(amounts))),
      group = factor(.data$group, levels = rev(unique(groups)))
    )

  ggplot2::ggplot(cells, ggplot2::aes(x = .data$amount, y = .data$group, fill = .data$value)) +
    ggplot2::geom_tile(colour = "white") +
    ggplot2::scale_fill_gradient(low = "#e6f2ff", high = "#17517d", na.value = "grey82") +
    ggplot2::labs(
      x = amount_col, y = group_col, fill = paste("Median", value_col),
      subtitle = "Grey cells have no estimate."
    ) +
    ggplot2::theme_minimal()
}
