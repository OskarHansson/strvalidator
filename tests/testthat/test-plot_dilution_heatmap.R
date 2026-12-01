test_that("dilution heatmaps aggregate replicate ratios and complete missing cells", {
  results <- data.frame(
    Amount = c("2", "0.125", "2", "2", "0.5"),
    Marker = c("TH01", "TH01", "TH01", "FGA", "FGA"),
    Hb = c(0.8, 0.5, 0.6, Inf, 0.7)
  )

  plot <- plot_dilution_heatmap(results)
  expect_identical(levels(plot$data$amount), c("0.125", "0.5", "2"))
  expect_equal(nrow(plot$data), 6)
  expect_equal(plot$data$value[plot$data$amount == "2" & plot$data$group == "TH01"], 0.7)
  expect_true(is.na(plot$data$value[plot$data$amount == "2" & plot$data$group == "FGA"]))
  expect_true(is.na(plot$data$value[plot$data$amount == "0.5" & plot$data$group == "TH01"]))
  expect_equal(nrow(ggplot2::ggplot_build(plot)$data[[1L]]), 6)
  expect_equal(plot_dilution_heatmap(data.table::as.data.table(results))$data, plot$data)
})

test_that("dilution heatmaps accept named stochastic threshold result columns", {
  thresholds <- data.frame(
    Input.ng = c(0.1, 0.2), Explanatory_variable = "Random (Ph)",
    "P(dropout)=0.01@T" = c(60, 44), check.names = FALSE
  )
  result <- plot_dilution_heatmap(thresholds, "Input.ng", "Explanatory_variable",
                                  "P(dropout)=0.01@T")
  expect_equal(result$data$value, c(60, 44))
  expect_error(plot_dilution_heatmap(thresholds), "three distinct columns")

  thresholds$Input.ng[1L] <- NA_real_
  expect_error(plot_dilution_heatmap(thresholds, "Input.ng", "Explanatory_variable",
                                    "P(dropout)=0.01@T"),
               "Dilution amounts must be finite")
})
