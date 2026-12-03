test_that("slimming keeps peak slots aligned across fields and through text import", {
  wide <- data.frame(
    Sample.Name = c("sparse", "crossed", "blank"), Marker = "TH01",
    Allele.1 = c(NA, "10", NA), Allele.2 = c("12", NA, NA),
    Height.2 = c(400, 600, NA), Height.1 = c(NA, NA, NA)
  )
  stacked <- slim(wide, c("Sample.Name", "Marker"), c("Allele", "Height"))
  expect_identical(stacked$Sample.Name, c("sparse", "crossed", "crossed", "blank"))
  expect_identical(stacked$Allele, c("12", "10", NA, NA))
  expect_identical(stacked$Height, c("400", NA, "600", NA))
  expect_identical(
    slim(wide, c("Sample.Name", "Marker"), c("Allele", "Height"), keep_na = FALSE)$Height,
    c("400", NA, "600")
  )
  path <- tempfile(fileext = ".txt")
  utils::write.table(wide, path, sep = "\t", quote = FALSE, row.names = FALSE)
  imported <- import(folder = FALSE, import_file = path, auto_slim = TRUE)
  expect_identical(imported$Allele, stacked$Allele)
  expect_equal(imported$Height, c(400, NA, 600, NA))
})

test_that("analytical-threshold masking uses word boundaries only for filenames", {
  peaks <- data.frame(
    Sample.File.Name = "A.fsa", Dye.Sample.Peak = paste0("B", 1:4),
    Marker = "TH01", Allele = c(NA, NA, NA, "10"),
    Height = c(10, 12, 14, 200), Data.Point = c(20, 40, 60, 100)
  )
  ref <- data.frame(Sample.Name = "A", Marker = "TH01", Allele = "10")
  masked <- calculate_at(peaks, ref, word = TRUE, range_sample = 0,
    mask_height = FALSE, mask_ils = FALSE)
  expect_identical(masked[[3L]]$S.Mask, c(FALSE, FALSE, FALSE, TRUE))
  expect_equal(masked[[1L]]$Dye.AT1, 18)
})

test_that("AT2 retains tied maxima and reports consistent cumulative ranks", {
  peaks <- data.frame(
    Sample.File.Name = "A.fsa", Dye.Sample.Peak = paste0("B", 1:100),
    Marker = "TH01", Allele = NA_character_, Height = c(rep(10, 97), rep(20, 3)),
    Data.Point = 1:100
  )
  result <- calculate_at(peaks, mask_height = FALSE, mask_sample = FALSE, mask_ils = FALSE)
  expect_equal(result[[1L]]$Dye.AT2, 20)
  expect_equal(result[[2L]]$Rank, c(0.97, 1))
  expect_equal(result[[2L]]$Observations, c(97, 3))
})

test_that("a model with rising dropout risk supplies a curve but no cutoffs", {
  heights <- seq(100, 900, by = 100)
  dropouts <- c(0, 0, 1, 1, 4, 8, 15, 28, 60)
  data <- data.frame(
    Exp = rep(heights, each = 200),
    Dep = unlist(lapply(dropouts, function(n) rep(c(1, 0), c(n, 200 - n))))
  )
  plot_fit <- suppressWarnings(fit_dropout_threshold(data, FALSE, 0.01, 0.95,
    include_predictions = TRUE))
  expect_true(all(is.na(plot_fit$estimates[c("T", "Tc")])))
  expect_true(all(diff(plot_fit$predictions$Prob) > 0))
  expect_identical(plot_fit$estimates[c("T", "Tc")], calculate_t(data)[c("T", "Tc")])
})

test_that("mixture recovery counts absent loci and proportions exclude drop-ins", {
  peaks <- data.frame(Sample.Name = "major_minor_1", Marker = "TH01",
    Allele = c("9", "10", "11"), Height = c(900, 100, 1000))
  references <- data.frame(Sample.Name = rep(c("major", "minor"), each = 2),
    Marker = rep(c("TH01", "D3S1358"), 2), Allele = c("9", "14", "10", "15"))
  result <- calculate_mixture(peaks, references)
  expect_equal(result$Mx, c(0.1, NA))
  expect_equal(result$Dropin, c(1, 0))
  expect_equal(result$Profile, rep(50, 2))
  expect_identical(result$Style[2L], "Dropout")

  ambiguous <- rbind(references, transform(references[1:2, ], Sample.Name = "maj"))
  expect_error(calculate_mixture(peaks, ambiguous), "Ambiguous contributors")
  unavailable <- calculate_mixture(peaks, references, threshold = 2000, auto_minor_from_mx = TRUE)
  expect_true(all(is.na(unavailable$Mx)))
  expect_equal(unavailable$Profile, c(0, 0))
})

test_that("metadata joins reject conflicts and accept repeated identical lookup values", {
  peaks <- data.frame(Sample.Name = c("S1-rep1", "S10-rep1"))
  amounts <- data.frame(Sample.Name = c("S10", "S1"), Amount = c(0.1, 1))
  expect_error(add_data(peaks, amounts, "Sample.Name", exact = FALSE), "Ambiguous data")

  peaks <- data.frame(Sample.Name = "S", Marker = c("TH01", "FGA", "FGA"))
  lookup <- data.frame(Sample.Name = "S", Marker = c("FGA", "TH01", "FGA"), Amount = c(0.1, 1, 0.1))
  expect_error(add_data(peaks, lookup, "Sample.Name"), "Ambiguous data")
  expect_equal(add_data(peaks, lookup, "Sample.Name", "Marker")$Amount, c(1, 0.1, 0.1))
})

test_that("result typing uses exact sample names and checks all requested subset markers", {
  peaks <- data.frame(Sample.Name = "S1", Sample.File.Name = "S1.fsa",
    Marker = c("TH01", "D3S1358"), Allele = c("9", NA))
  type <- function(markers) calculate_result_type(peaks, add_missing_marker = FALSE,
    marker_subset = markers, subset_name = "Subset")
  expect_identical(as.character(type("VWA|FGA")$Subtype), "Partial")
  expect_identical(as.character(type("TH01|FGA")$Subtype), "Partial")
  expect_identical(as.character(type("TH01")$Subtype), "Complete Subset")
  expect_identical(as.character(type("TH01")$Type), "Partial")
})
