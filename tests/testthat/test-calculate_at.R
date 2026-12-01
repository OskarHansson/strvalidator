test_that("analytical thresholds use the observed sample and dye keys", {
  peaks <- data.frame(
    Sample.File.Name = rep(c("a", "a", "b", "b", "b"), each = 3),
    Dye = rep(c("B", "G", "B", "G", "Y"), each = 3),
    Marker = "TH01",
    Allele = "8",
    Height = c(10, 20, 30, 50, 60, 70, 100, 110, 120, 130, 140, 150, 180, 190, 200),
    Data.Point = seq_len(15),
    Masked = rep(c(TRUE, FALSE, FALSE, FALSE, TRUE), each = 3),
    ILS = FALSE
  )
  peaks$Dye.Sample.Peak <- paste(peaks$Dye, peaks$Data.Point, sep = ",")

  result <- suppressMessages(calculate_at(peaks))[[1L]]
  expect_identical(paste(result$Sample.File.Name, result$Dye), c("a G", "b B", "b G"))
  expect_equal(result$Sample.Mean, c(60, 125, 125))
  expect_equal(result$Sample.Peaks, c(3, 6, 6))
  expect_equal(result$Sample.AT2, c(70, 150, 150))
  expect_equal(result$Global.B.AT2, rep(120, 3))
  expect_equal(result$Global.G.AT2, rep(150, 3))
  expect_true(all(is.na(result$Global.Y.AT2)))

  peaks$Masked <- TRUE
  expect_error(suppressMessages(calculate_at(peaks)), "No unmasked peaks remain")
})
