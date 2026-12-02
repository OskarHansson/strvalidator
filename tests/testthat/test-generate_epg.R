test_that("EPG plots sum repeated peaks and keep their triangle coordinates", {
  input <- data.frame(
    Sample.Name = c("run1", "run2", "run3"), Marker = "TH01", Allele = "6",
    Size = 173, Height = c(300, 500, NA_real_)
  )

  result <- suppressMessages(generate_epg(input, "SGMPlus", silent = TRUE))
  expect_warning(built <- ggplot2::ggplot_build(result), NA)
  expect_equal(built$data[[1L]]$x, c(172.5, 173, 173.5))
  expect_equal(built$data[[1L]]$y, c(0, 800, 0))
  expect_equal(length(unique(built$data[[1L]]$group)), 1)

  separate <- suppressMessages(generate_epg(
    input, "SGMPlus", sum_profiles = FALSE, silent = TRUE
  ))
  vertices <- ggplot2::ggplot_build(separate)$data[[1L]]
  expect_equal(length(unique(vertices$group)), 2)
  expect_equal(sort(vertices$y[vertices$y > 0]), c(300, 500))
})

test_that("EPG boxplots use called alleles above the analytical threshold", {
  input <- data.frame(
    Marker = "TH01", Allele = c("6", "6", "6", "?", "OL"),
    Size = 173, Height = c(300, 500, 50, 1000, 1000)
  )

  result <- suppressMessages(generate_epg(input, "SGMPlus", boxplot = TRUE,
                                          wrap = FALSE, at = 100, silent = TRUE))
  expect_equal(result$layers[[1L]]$data$Height, c(300, 500))
  expect_warning(built <- ggplot2::ggplot_build(result), NA)
  expect_equal(built$data[[2L]]$y, c(0, 400, 0))
  expect_error(suppressMessages(generate_epg(
    input, "SGMPlus", at = 2000, silent = TRUE
  )), "No peaks remain for plotting")
})
