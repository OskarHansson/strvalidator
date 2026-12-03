test_that("profile filtering and its preview use literal exact names", {
  peaks <- data.frame(Sample.Name = c("Donor.1", "DonorX1", "Donor.10", "donor.1"),
    Marker = "TH01", Allele = "8")
  ref <- peaks[1, ]
  for (keep_na in c(FALSE, TRUE)) {
    exact <- filter_profile(peaks, ref, exact = TRUE, word = TRUE,
      ignore_case = FALSE, keep_na = keep_na)
    expect_identical(exact$Sample.Name, "Donor.1")
  }
  report <- check_subset(peaks, ref, console = FALSE, exact = TRUE, ignore_case = FALSE)
  expect_match(report, "Matched samples: Donor.1\n", fixed = TRUE)
  expect_false(grepl("DonorX1", report, fixed = TRUE))
  reversed <- check_subset(peaks, ref, console = FALSE, reverse = TRUE, exact = TRUE,
    ignore_case = FALSE)
  expect_match(reversed, "Sample name: DonorX1\nMatched references: <none>", fixed = TRUE)
})

test_that("word boundaries work in both profile filtering paths", {
  peaks <- data.frame(Sample.Name = c("Donor", "run-Donor-1", "Donor2", "XDonor"),
    Marker = "TH01", Allele = "8")
  ref <- peaks[1, ]
  for (keep_na in c(FALSE, TRUE)) {
    word <- filter_profile(peaks, ref, word = TRUE, keep_na = keep_na)
    expect_identical(word$Sample.Name, peaks$Sample.Name[1:2])
    substring <- filter_profile(peaks, ref, word = FALSE, keep_na = keep_na)
    expect_identical(substring$Sample.Name, peaks$Sample.Name)
  }
})

test_that("both balance calculations honour the exact-match case setting", {
  peaks <- data.frame(Sample.Name = rep(c("Donor.1", "donor.1", "DonorX1"), each = 2),
    Marker = "TH01", Allele = c("8", "9"), Height = c(100, 110), Dye = "G")
  ref <- peaks[1:2, c("Sample.Name", "Marker", "Allele")]
  for (ignore_case in c(FALSE, TRUE)) {
    expected <- if (ignore_case) c("Donor.1", "donor.1") else "Donor.1"
    hb <- calculate_hb(peaks, ref, hb = 3, kit = "ESX17", exact = TRUE, ignore_case = ignore_case)
    lb <- calculate_lb(peaks, ref, kit = "ESX17", exact = TRUE, ignore_case = ignore_case)
    expect_identical(unique(hb$Sample.Name), expected)
    expect_identical(unique(lb$Sample.Name), expected)
  }
})

test_that("peak mode requires a reference or supplied copy counts", {
  peaks <- data.frame(Sample.Name = "control", Marker = c("TH01", "vWA"),
    Allele = c("8", "15"), Height = c(100, 400), Dye = "G")
  expect_error(calculate_lb(peaks, option = "peak", kit = "ESX17"), "reference or a 'Copies' column")
  peaks$Copies <- c(1, 2)
  result <- calculate_lb(peaks, option = "peak", kit = "ESX17")
  expect_equal(result$Lb, 0.5)
})

test_that("workspace items are unique and sorted by numeric size", {
  workspace <- list2env(list(small = raw(10), large = raw(1000),
    dual = structure(data.frame(x = 1), class = c("custom", "data.frame"))))
  expect_identical(list_objects(workspace, obj_class = c("custom", "data.frame")), "dual")
  expect_identical(list_objects(workspace, obj_class = "raw", sort = "size"), c("large", "small"))
  expect_identical(list_objects(workspace, obj_class = "raw", sort = "size", decreasing = FALSE),
    c("small", "large"))
})

test_that("GeneMapper UD1 is retained for each unambiguous slope group", {
  peaks <- data.frame(Sample.Name = rep(c("control", "other"), each = 3),
    Marker = "TH01", Allele = rep(c("7", "8", "9"), 2), Size = c(110, 114, 118),
    Height = c(200, 150, 125), User.Defined.Column.1 = c("UD1-a", NA, "UD1-a", "x", "y", ""))
  ref <- peaks[c("Sample.Name", "Marker", "Allele")]
  result <- calculate_slope(peaks, ref, exact = TRUE, kit = "ESX17")
  slopes <- calculate_slope(peaks[setdiff(names(peaks), "User.Defined.Column.1")], ref, exact = TRUE)
  expect_identical(result$User.Defined.Column.1, c("UD1-a", NA_character_))
  expect_equal(result$Slope, slopes$Slope)
  imported <- calculate_slope(transform(peaks, Size = as.character(Size)), ref, exact = TRUE)
  expect_equal(imported$Slope, result$Slope)
  expect_identical(imported$User.Defined.Column.1, result$User.Defined.Column.1)
  estimated <- calculate_slope(peaks[setdiff(names(peaks), "Size")], ref, exact = TRUE, kit = "ESX17")
  expect_identical(estimated$User.Defined.Column.1, result$User.Defined.Column.1)
  expect_identical(estimated$Kit, rep("ESX17", 2))
  expect_error(calculate_slope(peaks, ref, kit = TRUE), "kit names or indices")
})

test_that("Y-only strata without eligible profiles return unavailable thresholds", {
  observations <- data.frame(Marker = "DYS391", Heterozygous = 0,
    Height = c(100, 200), H = c(100, 200), Method1 = 0:1, Method2 = 0:1,
    MethodX = 0:1, MethodL = c(0, 2), MethodL.Ph = c(100, NA))
  haploid <- calculate_all_t(observations, kit = "GlobalFiler", rm_sex = FALSE)
  expect_true(all(is.na(haploid[2:3])))
  expect_true(all(haploid$Observed == 0 & haploid$Dropout == 0))

  sex_filtered <- calculate_all_t(transform(observations, Heterozygous = 1),
    kit = "GlobalFiler", rm_sex = TRUE)
  expect_equal(sex_filtered, haploid, ignore_attr = TRUE)
})
