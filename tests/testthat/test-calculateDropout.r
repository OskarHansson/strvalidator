################################################################################
# CHANGE LOG
# 22.03.2019: Changed deprecated 'matches' to 'expect_match'.
# 07.12.2015: Fixed reference sample name subsetting bug.
#
# require(testthat)
# test_dir("inst/tests/")
# test_file("tests/testthat/test-calculateDropout.r")
# test_dir("tests/testthat")

test_that("calculateDropout", {
  # Get test data.
  data(set4)
  data(ref4)

  # TEST 01 -------------------------------------------------------------------
  # Test that analysis of one sample works with double ref allele entries.

  # Get sample.
  testSample <- set4[set4$Sample.Name == "18-A2.14", ]

  res <- calculate_dropout(data = testSample, ref = ref4, ignore_case = TRUE)

  # Check return class.
  expect_match(class(res), class(data.frame()))

  # Check that expected columns and rows exist.
  # expect_that(ncol(res), equals(7)) # TODO: Number of columns not fixed yet.
  expect_equal(nrow(res), 24)
  expect_true(any(grepl("Sample.Name", names(res))))
  expect_true(any(grepl("Marker", names(res))))
  expect_true(any(grepl("Allele", names(res))))
  expect_true(any(grepl("Height", names(res))))
  expect_true(any(grepl("Dropout", names(res))))
  expect_true(any(grepl("Rfu", names(res))))
  expect_true(any(grepl("Heterozygous", names(res))))

  # Check for NA's.
  expect_false(any(is.na(res$Sample.Name)))
  expect_false(any(is.na(res$Marker)))
  expect_false(any(is.na(res$Dropout)))
  expect_false(any(is.na(res$Heterozygous)))
  expect_true(any(is.na(res$Allele)))
  expect_true(any(is.na(res$Height)))
  expect_true(any(is.na(res$Rfu)))

  # Check result.
  expect_equal(sum(res$Dropout == 0), 16)
  expect_equal(sum(res$Dropout == 1), 7)
  expect_equal(sum(res$Dropout == 2), 1)

  expect_equal(sum(res$Heterozygous == 0), 2)
  expect_equal(sum(res$Heterozygous == 1), 22)

  expect_equal(sum(res$Height, na.rm = TRUE), 5954)
  expect_equal(sum(is.na(res$Height)), 1)

  expect_equal(sum(res$Rfu, na.rm = TRUE), 1647)
  expect_equal(sum(is.na(res$Rfu)), 17)

  # TEST 02 -------------------------------------------------------------------
  # Test that analysis of one sample works with single ref allele entries.

  # Get sample.
  testSample <- set4[set4$Sample.Name == "37-F2.8", ]

  res <- calculate_dropout(data = testSample, ref = ref4, kit = "ESX17", ignore_case = TRUE)

  # Check return class.
  expect_match(class(res), class(data.frame()))

  # Check that expected columns and rows exist.
  # expect_that(ncol(res), equals(7))  # TODO: Number of columns not fixed yet.
  expect_equal(nrow(res), 18)
  expect_true(any(grepl("Sample.Name", names(res))))
  expect_true(any(grepl("Marker", names(res))))
  expect_true(any(grepl("Allele", names(res))))
  expect_true(any(grepl("Height", names(res))))
  expect_true(any(grepl("Dropout", names(res))))
  expect_true(any(grepl("Rfu", names(res))))
  expect_true(any(grepl("Heterozygous", names(res))))

  # Check for NA's.
  expect_false(any(is.na(res$Sample.Name)))
  expect_false(any(is.na(res$Marker)))
  expect_false(any(is.na(res$Dropout)))
  expect_false(any(is.na(res$Heterozygous)))
  expect_true(any(is.na(res$Allele)))
  expect_true(any(is.na(res$Height)))
  expect_true(any(is.na(res$Rfu)))

  # Check result.
  expect_equal(sum(res$Dropout == 0), 5)
  expect_equal(sum(res$Dropout == 1), 4)
  expect_equal(sum(res$Dropout == 2), 9)

  expect_equal(sum(res$Heterozygous == 0), 4)
  expect_equal(sum(res$Heterozygous == 1), 14)

  expect_equal(sum(res$Height, na.rm = TRUE), 2936)
  expect_equal(sum(is.na(res$Height)), 9)

  expect_equal(sum(res$Rfu, na.rm = TRUE), 802)
  expect_equal(sum(is.na(res$Rfu)), 14)

  # TEST 03 -------------------------------------------------------------------
  # Test that analysis of one sample works with double ref allele entries
  # and ignore case = TRUE.

  # Get sample.
  testSample <- set4[set4$Sample.Name == "09-BC8", ]

  res <- calculate_dropout(data = testSample, ref = ref4, kit = "ESX17", ignore_case = TRUE)

  # Check return class.
  expect_match(class(res), class(data.frame()))

  # Check that expected columns and rows exist.
  # expect_that(ncol(res), equals(7))  # TODO: Number of columns not fixed yet.
  expect_equal(nrow(res), 20)
  expect_true(any(grepl("Sample.Name", names(res))))
  expect_true(any(grepl("Marker", names(res))))
  expect_true(any(grepl("Allele", names(res))))
  expect_true(any(grepl("Height", names(res))))
  expect_true(any(grepl("Dropout", names(res))))
  expect_true(any(grepl("Rfu", names(res))))
  expect_true(any(grepl("Heterozygous", names(res))))

  # Check for NA's.
  expect_false(any(is.na(res$Sample.Name)))
  expect_false(any(is.na(res$Marker)))
  expect_false(any(is.na(res$Dropout)))
  expect_false(any(is.na(res$Heterozygous)))
  expect_true(any(is.na(res$Allele)))
  expect_true(any(is.na(res$Height)))
  expect_true(any(is.na(res$Rfu)))

  # Check result.
  expect_equal(sum(res$Dropout == 0), 7)
  expect_equal(sum(res$Dropout == 1), 5)
  expect_equal(sum(res$Dropout == 2), 8)

  expect_equal(sum(res$Heterozygous == 0), 1)
  expect_equal(sum(res$Heterozygous == 1), 19)

  expect_equal(sum(res$Height, na.rm = TRUE), 1532)
  expect_equal(sum(is.na(res$Height)), 8)

  expect_equal(sum(res$Rfu, na.rm = TRUE), 684)
  expect_equal(sum(is.na(res$Rfu)), 15)


  # TEST 04 -------------------------------------------------------------------
  # Test that analysis of one sample works with double ref allele entries
  # and ignore case = FALSE.

  # Get sample.
  testSample <- set4[set4$Sample.Name == "09-BC8", ]

  res <- calculate_dropout(data = testSample, ref = ref4, kit = "ESX17", ignore_case = FALSE)

  # Check return class.
  expect_match(class(res), class(data.frame()))

  # Check that expected columns and rows exist.
  # expect_that(ncol(res), equals(7))  # TODO: Number of columns not fixed yet.
  expect_equal(nrow(res), 0)
  expect_true(any(grepl("Sample.Name", names(res))))
  expect_true(any(grepl("Marker", names(res))))
  expect_true(any(grepl("Allele", names(res))))
  expect_true(any(grepl("Height", names(res))))
  expect_true(any(grepl("Dropout", names(res))))
  expect_true(any(grepl("Rfu", names(res))))
  expect_true(any(grepl("Heterozygous", names(res))))

  # TEST 05 -------------------------------------------------------------------
  # Test that analysis of multiple samples works with double ref allele entries,
  # and ignore case = TRUE.

  # Get samples.
  testSample <- set4[set4$Sample.Name == "09-BC8" | set4$Sample.Name == "10-bc9", ]

  res <- calculate_dropout(data = testSample, ref = ref4, kit = "ESX17", ignore_case = TRUE)

  # Check return class.
  expect_match(class(res), class(data.frame()))

  # Check that expected columns and rows exist.
  # expect_that(ncol(res), equals(7))  # TODO: Number of columns not fixed yet.
  expect_equal(nrow(res), 37)
  expect_true(any(grepl("Sample.Name", names(res))))
  expect_true(any(grepl("Marker", names(res))))
  expect_true(any(grepl("Allele", names(res))))
  expect_true(any(grepl("Height", names(res))))
  expect_true(any(grepl("Dropout", names(res))))
  expect_true(any(grepl("Rfu", names(res))))
  expect_true(any(grepl("Heterozygous", names(res))))

  # Check for NA's.
  expect_false(any(is.na(res$Sample.Name)))
  expect_false(any(is.na(res$Marker)))
  expect_false(any(is.na(res$Dropout)))
  expect_false(any(is.na(res$Heterozygous)))
  expect_true(any(is.na(res$Allele)))
  expect_true(any(is.na(res$Height)))
  expect_true(any(is.na(res$Rfu)))

  # Check result.
  expect_equal(sum(res$Dropout == 0), 7)
  expect_equal(sum(res$Dropout == 1), 7)
  expect_equal(sum(res$Dropout == 2), 23)

  expect_equal(sum(res$Heterozygous == 0), 2)
  expect_equal(sum(res$Heterozygous == 1), 35)

  expect_equal(sum(res$Height, na.rm = TRUE), 1746)
  expect_equal(sum(is.na(res$Height)), 23)

  expect_equal(sum(res$Rfu, na.rm = TRUE), 898)
  expect_equal(sum(is.na(res$Rfu)), 30)


  # TEST 06 -------------------------------------------------------------------
  # Test that analysis of multiple samples work with double ref allele entries,
  # and ignore case = FALSE.

  # Get samples.
  testSample <- set4[set4$Sample.Name == "09-BC8" | set4$Sample.Name == "10-bc9", ]

  res <- calculate_dropout(data = testSample, ref = ref4, kit = "ESX17", ignore_case = FALSE)

  # Check return class.
  expect_match(class(res), class(data.frame()))

  # Check that expected columns and rows exist.
  # expect_that(ncol(res), equals(7))  # TODO: Number of columns not fixed yet.
  expect_equal(nrow(res), 17)
  expect_true(any(grepl("Sample.Name", names(res))))
  expect_true(any(grepl("Marker", names(res))))
  expect_true(any(grepl("Allele", names(res))))
  expect_true(any(grepl("Height", names(res))))
  expect_true(any(grepl("Dropout", names(res))))
  expect_true(any(grepl("Rfu", names(res))))
  expect_true(any(grepl("Heterozygous", names(res))))

  # Check for NA's.
  expect_false(any(is.na(res$Sample.Name)))
  expect_false(any(is.na(res$Marker)))
  expect_false(any(is.na(res$Dropout)))
  expect_false(any(is.na(res$Heterozygous)))
  expect_true(any(is.na(res$Allele)))
  expect_true(any(is.na(res$Height)))
  expect_true(any(is.na(res$Rfu)))

  # Check result.
  expect_equal(sum(res$Dropout == 0), 0)
  expect_equal(sum(res$Dropout == 1), 2)
  expect_equal(sum(res$Dropout == 2), 15)

  expect_equal(sum(res$Heterozygous == 0), 1)
  expect_equal(sum(res$Heterozygous == 1), 16)

  expect_equal(sum(res$Height, na.rm = TRUE), 214)
  expect_equal(sum(is.na(res$Height)), 15)

  expect_equal(sum(res$Rfu, na.rm = TRUE), 214)
  expect_equal(sum(is.na(res$Rfu)), 15)


  # TEST 07 -------------------------------------------------------------------
  # Test with missing markers.

  # Get samples.
  testSample <- set4[set4$Sample.Name == "09-BC8" | set4$Sample.Name == "10-bc9", ]
  # Remove all rows without an allele.
  testSample <- testSample[!is.na(testSample$Allele), ]

  res <- calculate_dropout(data = testSample, ref = ref4, kit = "ESX17", ignore_case = TRUE)

  # Check return class.
  expect_match(class(res), class(data.frame()))

  # Check that expected columns and rows exist.
  # expect_that(ncol(res), equals(7))  # TODO: Number of columns not fixed yet.
  expect_equal(nrow(res), 37)
  expect_true(any(grepl("Sample.Name", names(res))))
  expect_true(any(grepl("Marker", names(res))))
  expect_true(any(grepl("Allele", names(res))))
  expect_true(any(grepl("Height", names(res))))
  expect_true(any(grepl("Dropout", names(res))))
  expect_true(any(grepl("Rfu", names(res))))
  expect_true(any(grepl("Heterozygous", names(res))))

  # Check for NA's.
  expect_false(any(is.na(res$Sample.Name)))
  expect_false(any(is.na(res$Marker)))
  expect_false(any(is.na(res$Dropout)))
  expect_false(any(is.na(res$Heterozygous)))
  expect_true(any(is.na(res$Allele)))
  expect_true(any(is.na(res$Height)))
  expect_true(any(is.na(res$Rfu)))

  # Check result.
  expect_equal(sum(res$Dropout == 0), 7)
  expect_equal(sum(res$Dropout == 1), 7)
  expect_equal(sum(res$Dropout == 2), 23)

  expect_equal(sum(res$Heterozygous == 0), 2)
  expect_equal(sum(res$Heterozygous == 1), 35)

  expect_equal(sum(res$Height, na.rm = TRUE), 1746)
  expect_equal(sum(is.na(res$Height)), 23)

  expect_equal(sum(res$Rfu, na.rm = TRUE), 898)
  expect_equal(sum(is.na(res$Rfu)), 30)

  # TEST 08 -------------------------------------------------------------------
  # Test with "OL" alleles and no dropout.

  # Get samples.
  testSample <- set4[set4$Sample.Name == "03-A2.1", ]

  res <- calculate_dropout(data = testSample, ref = ref4, kit = "ESX17", ignore_case = TRUE)

  # Check return class.
  expect_match(class(res), class(data.frame()))

  # Check that expected columns and rows exist.
  # expect_that(ncol(res), equals(7))  # TODO: Number of columns not fixed yet.
  expect_equal(nrow(res), 32)
  expect_true(any(grepl("Sample.Name", names(res))))
  expect_true(any(grepl("Marker", names(res))))
  expect_true(any(grepl("Allele", names(res))))
  expect_true(any(grepl("Height", names(res))))
  expect_true(any(grepl("Dropout", names(res))))
  expect_true(any(grepl("Rfu", names(res))))
  expect_true(any(grepl("Heterozygous", names(res))))

  # Check for NA's.
  expect_false(any(is.na(res$Sample.Name)))
  expect_false(any(is.na(res$Marker)))
  expect_false(any(is.na(res$Dropout)))
  expect_false(any(is.na(res$Heterozygous)))
  expect_false(any(is.na(res$Allele)))
  expect_false(any(is.na(res$Height)))
  expect_true(any(is.na(res$Rfu)))

  # Check result.
  expect_equal(sum(res$Dropout == 0), 32)
  expect_equal(sum(res$Dropout == 1), 0)
  expect_equal(sum(res$Dropout == 2), 0)

  expect_equal(sum(res$Heterozygous == 0), 2)
  expect_equal(sum(res$Heterozygous == 1), 30)

  expect_equal(sum(res$Height, na.rm = TRUE), 583706)
  expect_equal(sum(is.na(res$Height)), 0)

  expect_equal(sum(res$Rfu, na.rm = TRUE), 0)
  expect_equal(sum(is.na(res$Rfu)), 32)

  # TEST 09 -------------------------------------------------------------------
  # Test reference subsetting bug.
  # This test gives error in version 1.5.2 and earlier because
  # reference alleles from 'A2' and 'A2B' get mixed.

  # Get sample.
  testSample <- set4[set4$Sample.Name == "18-A2.14", ]

  # Rename F2 to A2B wich match with A2
  testRef <- ref4
  testRef[testRef$Sample.Name == "F2", ]$Sample.Name <- "A2B"

  res <- calculate_dropout(data = testSample, ref = testRef, kit = "ESX17", ignore_case = TRUE)

  # Check return class.
  expect_match(class(res), class(data.frame()))

  # Check that expected columns and rows exist.
  # expect_that(ncol(res), equals(7)) # TODO: Number of columns not fixed yet.
  expect_equal(nrow(res), 24)
  expect_true(any(grepl("Sample.Name", names(res))))
  expect_true(any(grepl("Marker", names(res))))
  expect_true(any(grepl("Allele", names(res))))
  expect_true(any(grepl("Height", names(res))))
  expect_true(any(grepl("Dropout", names(res))))
  expect_true(any(grepl("Rfu", names(res))))
  expect_true(any(grepl("Heterozygous", names(res))))

  # Check for NA's.
  expect_false(any(is.na(res$Sample.Name)))
  expect_false(any(is.na(res$Marker)))
  expect_false(any(is.na(res$Dropout)))
  expect_false(any(is.na(res$Heterozygous)))
  expect_true(any(is.na(res$Allele)))
  expect_true(any(is.na(res$Height)))
  expect_true(any(is.na(res$Rfu)))

  # Check result.
  expect_equal(sum(res$Dropout == 0), 16)
  expect_equal(sum(res$Dropout == 1), 7)
  expect_equal(sum(res$Dropout == 2), 1)

  expect_equal(sum(res$Heterozygous == 0), 2)
  expect_equal(sum(res$Heterozygous == 1), 22)

  expect_equal(sum(res$Height, na.rm = TRUE), 5954)
  expect_equal(sum(is.na(res$Height)), 1)

  expect_equal(sum(res$Rfu, na.rm = TRUE), 1647)
  expect_equal(sum(is.na(res$Rfu)), 17)
})
