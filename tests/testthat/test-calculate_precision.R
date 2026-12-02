sizing_peaks <- function(run, cap, allele, size, sample_type = "Sample") {
  data.frame(
    Run.Name = run, Cap = cap, Sample.Type = sample_type,
    Marker = rep("TH01", length(cap)), Allele = allele, Size = size
  )
}

test_that("zero and negative fragment sizes make planned wells unusable", {
  peaks <- sizing_peaks("I1", 1:3, "9.3", c(0, -100, 100))
  plan <- peaks[c("Run.Name", "Cap")]
  profile <- unique(peaks[c("Marker", "Allele")])
  expect_warning(
    result <- calculate_precision(peaks, plate_plan = plan, expected_profile = profile),
    "unusable measurements"
  )
  expect_false(result$within$Obs.Complete)
  expect_equal(result$within$N.Invalid.Size.Caps, 2L)
  expect_equal(result$within$N.Usable.Alleles, 1L)
  expect_equal(result$within$Mean.Size, 100)
  expect_identical(result$within$SD, NA_real_)
})

test_that("a plate plan keeps absent wells, alleles and whole injections visible", {
  plan <- expand.grid(Run.Name = c("I1", "I2", "I3"), Cap = 1:3)
  ladder <- plan$Cap == c(3, 2, 1)[match(plan$Run.Name, c("I1", "I2", "I3"))]
  plan$Sample.Type <- ifelse(ladder, "Allelic Ladder", "Sample")
  profile <- data.frame(Marker = "TH01", Allele = c("9", "9.3"))
  peaks <- rbind(
    sizing_peaks("I1", 1:2, "9.3", c(100, 102)),
    sizing_peaks("I2", 1L, "9.3", 103),
    sizing_peaks("I1", 3L, "9.3", 150, "allelic ladder")
  )

  expect_warning(
    result <- calculate_precision(peaks, plate_plan = plan, expected_profile = profile),
    "Missing planned observations \\(9\\)"
  )
  all_absent <- result$within[result$within$Allele == "9", ]
  expect_equal(all_absent$N.Missing.Alleles, rep(2L, 3))
  expect_true(all(is.na(all_absent$Mean.Size)))
  microvariant <- result$within[result$within$Allele == "9.3", ]
  expect_identical(microvariant$Run.Name, c("I1", "I2", "I3"))
  expect_equal(microvariant$N.Expected.Alleles, c(2, 2, 2))
  expect_equal(microvariant$N.Missing.Alleles, c(0, 1, 2))
  expect_identical(microvariant$Missing.Caps, c("", "3", "2, 3"))
  expect_identical(microvariant$Obs.Complete, c(TRUE, FALSE, FALSE))
  expect_equal(microvariant$SD, c(1, NA, NA))

  across <- result$across[result$across$Allele == "9.3", ]
  expect_equal(across$N.Runs, 2)
  expect_equal(across$N.Planned.Runs, 3)
  expect_equal(across$N.Complete.Runs, 1)
  expect_equal(across$Mean.Size.SD, 1)
  expect_identical(across$Expected.Source, "Plate plan and verified profile")
})

test_that("the observed maximum is only a suggestion and compares like profiles", {
  peaks <- rbind(
    sizing_peaks("I1", 1:3, c("9.3", "9.3", "9"), c(100, 102, 96)),
    sizing_peaks("I2", 1:2, c("9.3", NA), c(101, NA)),
    sizing_peaks("I3", 1L, "9", 95),
    sizing_peaks("I1", 4L, "9.3", 125)
  )
  peaks$Profile.ID <- c(rep("Sample A", 6), "Sample B")
  peaks$data <- "A free-text column"

  result <- calculate_precision(peaks)
  sample_a <- result$within[result$within$Profile.ID == "Sample A" & result$within$Allele == "9.3", ]
  sample_b <- result$within[result$within$Profile.ID == "Sample B", ]
  expect_identical(sample_a$Run.Name, c("I1", "I2", "I3"))
  expect_equal(sample_a$N.Expected.Alleles, c(2, 2, 2))
  expect_equal(sample_a$N.Below.Suggestion, c(0, 1, 2))
  expect_equal(sample_b$N.Expected.Alleles, 1)
  expect_true(all(is.na(result$within$N.Missing.Alleles)))
  expect_true(all(is.na(result$within$Obs.Complete)))
  expect_true(all(is.na(result$across$N.Planned.Runs)))
  expect_true(all(result$within$Expected.Source == "Estimated from observed data"))
})

test_that("observed and usable counts distinguish doubtful measurements", {
  peaks <- sizing_peaks(
    "I1", c(1, 1, 2, 3, 4, NA, 2, 5),
    c(rep("9.3", 6), "10", "OL"),
    factor(c("100", "100.1", "100.2", NA, "Inf", "100.5", "105", "98"))
  )
  plan <- data.frame(Run.Name = "I1", Cap = 1:5)
  profile <- data.frame(Marker = "TH01", Allele = "9.3")

  expect_warning(
    result <- calculate_precision(peaks, plate_plan = plan, expected_profile = profile),
    "Rows with no matching well or profile \\(1\\), Off-ladder calls \\(1\\), Unexpected allele calls \\(1\\)"
  )
  expect_equal(result$within$N.Observed.Alleles, 4)
  expect_equal(result$within$N.Usable.Alleles, 1)
  expect_equal(result$within$N.Duplicate.Caps, 1)
  expect_equal(result$within$N.Invalid.Size.Caps, 2)
  expect_equal(result$within$N.Missing.Alleles, 1)
  expect_equal(result$within$N.Unusable.Alleles, 3)
  expect_identical(result$within$Unusable.Caps, "1, 3, 4")
  expect_equal(result$within$Mean.Size, 100.2)
  expect_identical(result$within$SD, NA_real_)
  expect_false(result$within$Obs.Complete)
})

test_that("planned coverage can vary by sample and injection", {
  plan <- data.frame(
    Run.Name = c("I1", "I1", "I2"), Cap = c(1, 2, 1), Profile.ID = c("A", "B", "A")
  )
  profile <- data.frame(Profile.ID = c("A", "B"), Marker = "TH01", Allele = c("9", "9.3"))
  peaks <- rbind(
    sizing_peaks("I1", 1:2, c("9", "9.3"), c(100, 105)),
    sizing_peaks("I2", 1L, "9", 101)
  )
  result <- calculate_precision(peaks, plate_plan = plan, expected_profile = profile)
  expect_equal(result$within$N.Expected.Alleles, rep(1L, 3))
  expect_true(all(result$within$Obs.Complete))
  expect_equal(result$across$N.Planned.Runs, c(2, 1))
  peaks$Profile.ID <- c("A", "B", "A")
  expect_error(
    calculate_precision(peaks, plate_plan = plan[1:2], expected_profile = profile[-1]),
    "Use Profile.ID"
  )
})

test_that("nominal sizes affect deviations and leave the sizing results intact", {
  peaks <- sizing_peaks("I1", 1:2, "9.3", c(100, 102))
  kit <- data.frame(Marker = "TH01", Allele = "9.3", Size = factor("99"))
  reference <- calculate_precision(peaks, kit)$within
  without_reference <- calculate_precision(peaks, kit[FALSE, ])$within

  expect_equal(reference$SD, 1)
  expect_identical(reference$SD, without_reference$SD)
  expect_equal(reference$Mean.Dev, 2)
  expect_identical(without_reference$Mean.Dev, NA_real_)
  expect_error(calculate_precision(peaks, rbind(kit, kit)), "one row per marker and allele")
})

test_that("contradictory plans are rejected and empty exports can be assessed", {
  peaks <- sizing_peaks("I1", 1L, "9.3", 100)
  plan <- data.frame(Run.Name = "I1", Cap = 1L)
  profile <- data.frame(Marker = "TH01", Allele = "9.3")

  expect_error(calculate_precision(peaks, plate_plan = plan), "both the plate plan")
  expect_error(
    calculate_precision(peaks, plate_plan = rbind(plan, plan), expected_profile = profile),
    "unique Run.Name"
  )
  expect_error(
    calculate_precision(peaks, plate_plan = plan, expected_profile = rbind(profile, profile)),
    "distinct allele once"
  )
  expect_warning(
    result <- calculate_precision(peaks[FALSE, ], plate_plan = plan, expected_profile = profile),
    "Missing planned observations \\(1\\)"
  )
  expect_equal(result$within$N.Missing.Alleles, 1)
  expect_equal(result$across$N.Runs, 0)
  expect_identical(result$across$Mean.Size.Mean, NA_real_)
  expect_no_warning(estimate <- calculate_precision(peaks[FALSE, ]))
  expect_equal(nrow(estimate$within), 0)
})
