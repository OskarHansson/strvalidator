################################################################################
# CHANGE LOG
# 22.03.2019: Changed deprecated 'matches' to 'expect_match'.
# 22.03.2019: Added tests for new option "peak".
# 29.08.2016: Added  kit = "SGMplus" for performance.
# 01.03.2016: Upgraded to work with version 1.6.0.9002.
# 26.12.2015: First version.
#
# require(strvalidator)
# require(testthat)
# test_dir("inst/tests/")
# test_file("tests/testthat/test-calculateLb.r")
# test_dir("tests/testthat")

test_that("calculateLb", {
  # Get test data.
  data(set1)
  data(ref1)
  data(set2)
  data(ref2)

  # Extract sample PC2 and fix datasets.
  set1Fat <- set1[set1$Sample.Name == "PC2", ]
  set1 <- slim(data = set1Fat, fix = c("Sample.Name", "Marker", "Dye"), stack = c("Allele", "Height"))
  ref1 <- slim(data = ref1, fix = c("Sample.Name", "Marker"), stack = c("Allele"))

  # TEST 01 -------------------------------------------------------------------
  # Test that proportional Lb by dye can be calculated for data including
  # one locus dropout.

  # Analyse dataframe.
  res <- calculate_lb(
    data = set2, ref = NULL, option = "prop", by_dye = TRUE,
    ol_rm = FALSE, sex_rm = FALSE, na = NULL, kit = "SGMplus",
    ignore_case = TRUE, word = FALSE, exact = FALSE
  )

  # Check return class.
  expect_match(class(res), class(data.frame()))

  # Check that expected columns exist.
  expect_false(is.null(res$Sample.Name))
  expect_false(is.null(res$Marker))
  expect_false(is.null(res$TPH))
  expect_false(is.null(res$Peaks))
  expect_false(is.null(res$Dye))
  expect_false(is.null(res$TPPH))
  expect_false(is.null(res$Lb))

  # Check for NA's.
  expect_false(any(is.na(res$Sample.Name)))
  expect_false(any(is.na(res$Marker)))
  expect_true(any(is.na(res$TPH)))
  expect_false(any(is.na(res$Peaks)))
  expect_false(any(is.na(res$Dye)))
  expect_true(any(is.na(res$TPPH)))
  expect_true(any(is.na(res$Lb)))

  # Check result: Locus balance.
  expect_equal(res$Lb[1], 862 / 3005)
  expect_equal(res$Lb[2], 506 / 3005)
  expect_equal(res$Lb[3], 914 / 3005)
  expect_equal(res$Lb[4], 723 / 3005)
  expect_equal(res$Lb[5], 1219 / 3363)
  expect_equal(res$Lb[6], 619 / 3363)
  expect_equal(res$Lb[7], 766 / 3363)
  expect_equal(res$Lb[8], 759 / 3363)
  expect_equal(res$Lb[9], 592 / 1760)
  expect_equal(res$Lb[10], 743 / 1760)
  expect_equal(res$Lb[11], 425 / 1760)

  expect_equal(res$Lb[12], 440 / 1530)
  expect_equal(res$Lb[13], 304 / 1530)
  expect_equal(res$Lb[14], 439 / 1530)
  expect_equal(res$Lb[15], 347 / 1530)
  expect_equal(res$Lb[16], 638 / 1750)
  expect_equal(res$Lb[17], 309 / 1750)
  expect_equal(res$Lb[18], 402 / 1750)
  expect_equal(res$Lb[19], 401 / 1750)
  expect_equal(res$Lb[20], as.numeric(NA))
  expect_equal(res$Lb[21], as.numeric(NA))
  expect_equal(res$Lb[22], as.numeric(NA))

  # Check result: Total peak height.
  expect_equal(res$TPH[1], 862)
  expect_equal(res$TPH[2], 506)
  expect_equal(res$TPH[3], 914)
  expect_equal(res$TPH[4], 723)
  expect_equal(res$TPH[5], 1219)
  expect_equal(res$TPH[6], 619)
  expect_equal(res$TPH[7], 766)
  expect_equal(res$TPH[8], 759)
  expect_equal(res$TPH[9], 592)
  expect_equal(res$TPH[10], 743)
  expect_equal(res$TPH[11], 425)

  expect_equal(res$TPH[12], 440)
  expect_equal(res$TPH[13], 304)
  expect_equal(res$TPH[14], 439)
  expect_equal(res$TPH[15], 347)
  expect_equal(res$TPH[16], 638)
  expect_equal(res$TPH[17], 309)
  expect_equal(res$TPH[18], 402)
  expect_equal(res$TPH[19], 401)
  expect_equal(res$TPH[20], 284)
  expect_equal(res$TPH[21], 362)
  expect_equal(res$TPH[22], as.numeric(NA))

  # Check result: Total profile peak height.
  expect_equal(unique(res$TPPH), c(3005, 3363, 1760, 1530, 1750, NA))


  # TEST 02 -------------------------------------------------------------------
  # Test that global proportional Lb can be calculated for data including
  # one locus dropout.

  res <- calculate_lb(
    data = set2, ref = NULL, option = "prop", by_dye = FALSE,
    ol_rm = FALSE, sex_rm = FALSE, na = NULL, kit = "SGMplus",
    ignore_case = TRUE, word = FALSE, exact = FALSE
  )

  # Check return class.
  expect_match(class(res), class(data.frame()))

  # Check that expected columns exist.
  expect_false(is.null(res$Sample.Name))
  expect_false(is.null(res$Marker))
  expect_false(is.null(res$TPH))
  expect_false(is.null(res$Peaks))
  expect_false(is.null(res$Dye))
  expect_false(is.null(res$TPPH))
  expect_false(is.null(res$Lb))

  # Check for NA's.
  expect_false(any(is.na(res$Sample.Name)))
  expect_false(any(is.na(res$Marker)))
  expect_true(any(is.na(res$TPH)))
  expect_false(any(is.na(res$Peaks)))
  expect_false(any(is.na(res$Dye)))
  expect_true(any(is.na(res$TPPH)))
  expect_true(any(is.na(res$Lb)))

  # Check result: Locus balance.
  expect_equal(res$Lb[1], 862 / 8128)
  expect_equal(res$Lb[2], 506 / 8128)
  expect_equal(res$Lb[3], 914 / 8128)
  expect_equal(res$Lb[4], 723 / 8128)
  expect_equal(res$Lb[5], 1219 / 8128)
  expect_equal(res$Lb[6], 619 / 8128)
  expect_equal(res$Lb[7], 766 / 8128)
  expect_equal(res$Lb[8], 759 / 8128)
  expect_equal(res$Lb[9], 592 / 8128)
  expect_equal(res$Lb[10], 743 / 8128)
  expect_equal(res$Lb[11], 425 / 8128)

  expect_equal(res$Lb[12], as.numeric(NA))
  expect_equal(res$Lb[13], as.numeric(NA))
  expect_equal(res$Lb[14], as.numeric(NA))
  expect_equal(res$Lb[15], as.numeric(NA))
  expect_equal(res$Lb[16], as.numeric(NA))
  expect_equal(res$Lb[17], as.numeric(NA))
  expect_equal(res$Lb[18], as.numeric(NA))
  expect_equal(res$Lb[19], as.numeric(NA))
  expect_equal(res$Lb[20], as.numeric(NA))
  expect_equal(res$Lb[21], as.numeric(NA))
  expect_equal(res$Lb[22], as.numeric(NA))

  # Check result: Total peak height.
  expect_equal(res$TPH[1], 862)
  expect_equal(res$TPH[2], 506)
  expect_equal(res$TPH[3], 914)
  expect_equal(res$TPH[4], 723)
  expect_equal(res$TPH[5], 1219)
  expect_equal(res$TPH[6], 619)
  expect_equal(res$TPH[7], 766)
  expect_equal(res$TPH[8], 759)
  expect_equal(res$TPH[9], 592)
  expect_equal(res$TPH[10], 743)
  expect_equal(res$TPH[11], 425)

  expect_equal(res$TPH[12], 440)
  expect_equal(res$TPH[13], 304)
  expect_equal(res$TPH[14], 439)
  expect_equal(res$TPH[15], 347)
  expect_equal(res$TPH[16], 638)
  expect_equal(res$TPH[17], 309)
  expect_equal(res$TPH[18], 402)
  expect_equal(res$TPH[19], 401)
  expect_equal(res$TPH[20], 284)
  expect_equal(res$TPH[21], 362)
  expect_equal(res$TPH[22], as.numeric(NA))

  # Check result: Total profile peak height.
  expect_equal(unique(res$TPPH), c(8128, NA))


  # TEST 03 -------------------------------------------------------------------
  # Test that normalized Lb by dye can be calculated for data including
  # one locus dropout.

  res <- calculate_lb(
    data = set2, ref = NULL, option = "norm", by_dye = TRUE,
    ol_rm = FALSE, sex_rm = FALSE, na = NULL, kit = "SGMplus",
    ignore_case = TRUE, word = FALSE, exact = FALSE
  )

  # Check return class.
  expect_match(class(res), class(data.frame()))

  # Check that expected columns exist.
  expect_false(is.null(res$Sample.Name))
  expect_false(is.null(res$Marker))
  expect_false(is.null(res$TPH))
  expect_false(is.null(res$Peaks))
  expect_false(is.null(res$Dye))
  expect_false(is.null(res$MTPH))
  expect_false(is.null(res$Lb))

  # Check for NA's.
  expect_false(any(is.na(res$Sample.Name)))
  expect_false(any(is.na(res$Marker)))
  expect_true(any(is.na(res$TPH)))
  expect_false(any(is.na(res$Peaks)))
  expect_false(any(is.na(res$Dye)))
  expect_true(any(is.na(res$MTPH)))
  expect_true(any(is.na(res$Lb)))

  # Check result: Locus balance.
  expect_equal(res$Lb[1], 862 / 914)
  expect_equal(res$Lb[2], 506 / 914)
  expect_equal(res$Lb[3], 914 / 914)
  expect_equal(res$Lb[4], 723 / 914)
  expect_equal(res$Lb[5], 1219 / 1219)
  expect_equal(res$Lb[6], 619 / 1219)
  expect_equal(res$Lb[7], 766 / 1219)
  expect_equal(res$Lb[8], 759 / 1219)
  expect_equal(res$Lb[9], 592 / 743)
  expect_equal(res$Lb[10], 743 / 743)
  expect_equal(res$Lb[11], 425 / 743)

  expect_equal(res$Lb[12], 440 / 440)
  expect_equal(res$Lb[13], 304 / 440)
  expect_equal(res$Lb[14], 439 / 440)
  expect_equal(res$Lb[15], 347 / 440)
  expect_equal(res$Lb[16], 638 / 638)
  expect_equal(res$Lb[17], 309 / 638)
  expect_equal(res$Lb[18], 402 / 638)
  expect_equal(res$Lb[19], 401 / 638)
  expect_equal(res$Lb[20], as.numeric(NA))
  expect_equal(res$Lb[21], as.numeric(NA))
  expect_equal(res$Lb[22], as.numeric(NA))

  # Check result: Total peak height.
  expect_equal(res$TPH[1], 862)
  expect_equal(res$TPH[2], 506)
  expect_equal(res$TPH[3], 914)
  expect_equal(res$TPH[4], 723)
  expect_equal(res$TPH[5], 1219)
  expect_equal(res$TPH[6], 619)
  expect_equal(res$TPH[7], 766)
  expect_equal(res$TPH[8], 759)
  expect_equal(res$TPH[9], 592)
  expect_equal(res$TPH[10], 743)
  expect_equal(res$TPH[11], 425)

  expect_equal(res$TPH[12], 440)
  expect_equal(res$TPH[13], 304)
  expect_equal(res$TPH[14], 439)
  expect_equal(res$TPH[15], 347)
  expect_equal(res$TPH[16], 638)
  expect_equal(res$TPH[17], 309)
  expect_equal(res$TPH[18], 402)
  expect_equal(res$TPH[19], 401)
  expect_equal(res$TPH[20], 284)
  expect_equal(res$TPH[21], 362)
  expect_equal(res$TPH[22], as.numeric(NA))

  # Check result: Maximum total peak height.
  expect_equal(unique(res$MTPH), c(914, 1219, 743, 440, 638, NA))


  # TEST 04 -------------------------------------------------------------------
  # Test that global normalized Lb can be calculated for data including
  # one locus dropout.

  res <- calculate_lb(
    data = set2, ref = NULL, option = "norm", by_dye = FALSE,
    ol_rm = FALSE, sex_rm = FALSE, na = NULL, kit = "SGMplus",
    ignore_case = TRUE, word = FALSE, exact = FALSE
  )

  # Check return class.
  expect_match(class(res), class(data.frame()))

  # Check that expected columns exist.
  expect_false(is.null(res$Sample.Name))
  expect_false(is.null(res$Marker))
  expect_false(is.null(res$TPH))
  expect_false(is.null(res$Peaks))
  expect_false(is.null(res$Dye))
  expect_false(is.null(res$MTPH))
  expect_false(is.null(res$Lb))

  # Check for NA's.
  expect_false(any(is.na(res$Sample.Name)))
  expect_false(any(is.na(res$Marker)))
  expect_true(any(is.na(res$TPH)))
  expect_false(any(is.na(res$Peaks)))
  expect_false(any(is.na(res$Dye)))
  expect_true(any(is.na(res$MTPH)))
  expect_true(any(is.na(res$Lb)))

  # Check result: Locus balance.
  expect_equal(res$Lb[1], 862 / 1219)
  expect_equal(res$Lb[2], 506 / 1219)
  expect_equal(res$Lb[3], 914 / 1219)
  expect_equal(res$Lb[4], 723 / 1219)
  expect_equal(res$Lb[5], 1219 / 1219)
  expect_equal(res$Lb[6], 619 / 1219)
  expect_equal(res$Lb[7], 766 / 1219)
  expect_equal(res$Lb[8], 759 / 1219)
  expect_equal(res$Lb[9], 592 / 1219)
  expect_equal(res$Lb[10], 743 / 1219)
  expect_equal(res$Lb[11], 425 / 1219)

  expect_equal(res$Lb[12], as.numeric(NA))
  expect_equal(res$Lb[13], as.numeric(NA))
  expect_equal(res$Lb[14], as.numeric(NA))
  expect_equal(res$Lb[15], as.numeric(NA))
  expect_equal(res$Lb[16], as.numeric(NA))
  expect_equal(res$Lb[17], as.numeric(NA))
  expect_equal(res$Lb[18], as.numeric(NA))
  expect_equal(res$Lb[19], as.numeric(NA))
  expect_equal(res$Lb[20], as.numeric(NA))
  expect_equal(res$Lb[21], as.numeric(NA))
  expect_equal(res$Lb[22], as.numeric(NA))

  # Check result: Total peak height.
  expect_equal(res$TPH[1], 862)
  expect_equal(res$TPH[2], 506)
  expect_equal(res$TPH[3], 914)
  expect_equal(res$TPH[4], 723)
  expect_equal(res$TPH[5], 1219)
  expect_equal(res$TPH[6], 619)
  expect_equal(res$TPH[7], 766)
  expect_equal(res$TPH[8], 759)
  expect_equal(res$TPH[9], 592)
  expect_equal(res$TPH[10], 743)
  expect_equal(res$TPH[11], 425)

  expect_equal(res$TPH[12], 440)
  expect_equal(res$TPH[13], 304)
  expect_equal(res$TPH[14], 439)
  expect_equal(res$TPH[15], 347)
  expect_equal(res$TPH[16], 638)
  expect_equal(res$TPH[17], 309)
  expect_equal(res$TPH[18], 402)
  expect_equal(res$TPH[19], 401)
  expect_equal(res$TPH[20], 284)
  expect_equal(res$TPH[21], 362)
  expect_equal(res$TPH[22], as.numeric(NA))

  # Check result: Maximum total peak height.
  expect_equal(unique(res$MTPH), c(1219, NA))


  # TEST 05 -------------------------------------------------------------------
  # Test that centred quantities Lb by dye can be calculated for data including
  # one locus dropout.

  res <- calculate_lb(
    data = set2, ref = NULL, option = "cent", by_dye = TRUE,
    ol_rm = FALSE, sex_rm = FALSE, na = NULL, kit = "SGMplus",
    ignore_case = TRUE, word = FALSE, exact = FALSE
  )

  # Check return class.
  expect_match(class(res), class(data.frame()))

  # Check that expected columns exist.
  expect_false(is.null(res$Sample.Name))
  expect_false(is.null(res$Marker))
  expect_false(is.null(res$TPH))
  expect_false(is.null(res$Peaks))
  expect_false(is.null(res$Dye))
  expect_false(is.null(res$MPH))
  expect_false(is.null(res$Lb))

  # Check for NA's.
  expect_false(any(is.na(res$Sample.Name)))
  expect_false(any(is.na(res$Marker)))
  expect_true(any(is.na(res$TPH)))
  expect_false(any(is.na(res$Peaks)))
  expect_false(any(is.na(res$Dye)))
  expect_true(any(is.na(res$MPH)))
  expect_true(any(is.na(res$Lb)))

  # Check result: Locus balance.
  expect_equal(res$Lb[1], (862 - 751.25) / sqrt(751.25))
  expect_equal(res$Lb[2], (506 - 751.25) / sqrt(751.25))
  expect_equal(res$Lb[3], (914 - 751.25) / sqrt(751.25))
  expect_equal(res$Lb[4], (723 - 751.25) / sqrt(751.25))
  expect_equal(res$Lb[5], (1219 - 840.75) / sqrt(840.75))
  expect_equal(res$Lb[6], (619 - 840.75) / sqrt(840.75))
  expect_equal(res$Lb[7], (766 - 840.75) / sqrt(840.75))
  expect_equal(res$Lb[8], (759 - 840.75) / sqrt(840.75))
  expect_equal(res$Lb[9], (592 - (586 + 2 / 3)) / sqrt(586 + 2 / 3))
  expect_equal(res$Lb[10], (743 - (586 + 2 / 3)) / sqrt(586 + 2 / 3))
  expect_equal(res$Lb[11], (425 - (586 + 2 / 3)) / sqrt(586 + 2 / 3))

  expect_equal(res$Lb[12], (440 - 382.5) / sqrt(382.5))
  expect_equal(res$Lb[13], (304 - 382.5) / sqrt(382.5))
  expect_equal(res$Lb[14], (439 - 382.5) / sqrt(382.5))
  expect_equal(res$Lb[15], (347 - 382.5) / sqrt(382.5))
  expect_equal(res$Lb[16], (638 - 437.5) / sqrt(437.5))
  expect_equal(res$Lb[17], (309 - 437.5) / sqrt(437.5))
  expect_equal(res$Lb[18], (402 - 437.5) / sqrt(437.5))
  expect_equal(res$Lb[19], (401 - 437.5) / sqrt(437.5))
  expect_equal(res$Lb[20], as.numeric(NA))
  expect_equal(res$Lb[21], as.numeric(NA))
  expect_equal(res$Lb[22], as.numeric(NA))

  # Check result: Total peak height.
  expect_equal(res$TPH[1], 862)
  expect_equal(res$TPH[2], 506)
  expect_equal(res$TPH[3], 914)
  expect_equal(res$TPH[4], 723)
  expect_equal(res$TPH[5], 1219)
  expect_equal(res$TPH[6], 619)
  expect_equal(res$TPH[7], 766)
  expect_equal(res$TPH[8], 759)
  expect_equal(res$TPH[9], 592)
  expect_equal(res$TPH[10], 743)
  expect_equal(res$TPH[11], 425)

  expect_equal(res$TPH[12], 440)
  expect_equal(res$TPH[13], 304)
  expect_equal(res$TPH[14], 439)
  expect_equal(res$TPH[15], 347)
  expect_equal(res$TPH[16], 638)
  expect_equal(res$TPH[17], 309)
  expect_equal(res$TPH[18], 402)
  expect_equal(res$TPH[19], 401)
  expect_equal(res$TPH[20], 284)
  expect_equal(res$TPH[21], 362)
  expect_equal(res$TPH[22], as.numeric(NA))

  # Check result: Mean peak height.
  expect_equal(unique(res$MPH), c(751.25, 840.75, 586 + 2 / 3, 382.5, 437.5, NA))


  # TEST 06 -------------------------------------------------------------------
  # Test that global centred quantity Lb can be calculated for data including
  # one locus dropout.

  res <- calculate_lb(
    data = set2, ref = NULL, option = "cent", by_dye = FALSE,
    ol_rm = FALSE, sex_rm = FALSE, na = NULL, kit = "SGMplus",
    ignore_case = TRUE, word = FALSE, exact = FALSE
  )

  # Check return class.
  expect_match(class(res), class(data.frame()))

  # Check that expected columns exist.
  expect_false(is.null(res$Sample.Name))
  expect_false(is.null(res$Marker))
  expect_false(is.null(res$TPH))
  expect_false(is.null(res$Peaks))
  expect_false(is.null(res$Dye))
  expect_false(is.null(res$MPH))
  expect_false(is.null(res$Lb))

  # Check for NA's.
  expect_false(any(is.na(res$Sample.Name)))
  expect_false(any(is.na(res$Marker)))
  expect_true(any(is.na(res$TPH)))
  expect_false(any(is.na(res$Peaks)))
  expect_false(any(is.na(res$Dye)))
  expect_true(any(is.na(res$MPH)))
  expect_true(any(is.na(res$Lb)))

  # Check result: Locus balance.
  expect_equal(round(res$Lb[1], 4), round((862 - 738.9091) / sqrt(738.9091), 4))
  expect_equal(round(res$Lb[2], 4), round((506 - 738.9091) / sqrt(738.9091), 4))
  expect_equal(round(res$Lb[3], 4), round((914 - 738.9091) / sqrt(738.9091), 4))
  expect_equal(round(res$Lb[4], 4), round((723 - 738.9091) / sqrt(738.9091), 4))
  expect_equal(round(res$Lb[5], 4), round((1219 - 738.9091) / sqrt(738.9091), 4))
  expect_equal(round(res$Lb[6], 4), round((619 - 738.9091) / sqrt(738.9091), 4))
  expect_equal(round(res$Lb[7], 4), round((766 - 738.9091) / sqrt(738.9091), 4))
  expect_equal(round(res$Lb[8], 4), round((759 - 738.9091) / sqrt(738.9091), 4))
  expect_equal(round(res$Lb[9], 4), round((592 - 738.9091) / sqrt(738.9091), 4))
  expect_equal(round(res$Lb[10], 4), round((743 - 738.9091) / sqrt(738.9091), 4))
  expect_equal(round(res$Lb[11], 4), round((425 - 738.9091) / sqrt(738.9091), 4))

  expect_equal(res$Lb[12], as.numeric(NA))
  expect_equal(res$Lb[13], as.numeric(NA))
  expect_equal(res$Lb[14], as.numeric(NA))
  expect_equal(res$Lb[15], as.numeric(NA))
  expect_equal(res$Lb[16], as.numeric(NA))
  expect_equal(res$Lb[17], as.numeric(NA))
  expect_equal(res$Lb[18], as.numeric(NA))
  expect_equal(res$Lb[19], as.numeric(NA))
  expect_equal(res$Lb[20], as.numeric(NA))
  expect_equal(res$Lb[21], as.numeric(NA))
  expect_equal(res$Lb[22], as.numeric(NA))

  # Check result: Total peak height.
  expect_equal(res$TPH[1], 862)
  expect_equal(res$TPH[2], 506)
  expect_equal(res$TPH[3], 914)
  expect_equal(res$TPH[4], 723)
  expect_equal(res$TPH[5], 1219)
  expect_equal(res$TPH[6], 619)
  expect_equal(res$TPH[7], 766)
  expect_equal(res$TPH[8], 759)
  expect_equal(res$TPH[9], 592)
  expect_equal(res$TPH[10], 743)
  expect_equal(res$TPH[11], 425)

  expect_equal(res$TPH[12], 440)
  expect_equal(res$TPH[13], 304)
  expect_equal(res$TPH[14], 439)
  expect_equal(res$TPH[15], 347)
  expect_equal(res$TPH[16], 638)
  expect_equal(res$TPH[17], 309)
  expect_equal(res$TPH[18], 402)
  expect_equal(res$TPH[19], 401)
  expect_equal(res$TPH[20], 284)
  expect_equal(res$TPH[21], 362)
  expect_equal(res$TPH[22], as.numeric(NA))

  # Check result: Mean peak height.
  expect_equal(unique(res$MPH), c(738.9091, NA))


  # TEST 07 -------------------------------------------------------------------
  # Test that peak ratio Lb by dye can be calculated for data including
  # one locus dropout.

  # Analyse dataframe.
  res <- calculate_lb(
    data = set2, ref = ref2, option = "peak", by_dye = TRUE,
    ol_rm = FALSE, sex_rm = FALSE, na = NULL, kit = "SGMplus",
    ignore_case = TRUE, word = FALSE, exact = FALSE
  )

  # Check return class.
  expect_match(class(res), class(data.frame()))

  # Check that expected columns exist.
  expect_false(is.null(res$Sample.Name))
  expect_false(is.null(res$Dye))
  expect_false(is.null(res$Min))
  expect_false(is.null(res$Max))
  expect_false(is.null(res$Peaks))
  expect_false(is.null(res$Lb))

  # Check for NA's.
  expect_false(any(is.na(res$Sample.Name)))
  expect_false(any(is.na(res$Dye)))
  expect_true(any(is.na(res$Min)))
  expect_true(any(is.na(res$Max)))
  expect_false(any(is.na(res$Peaks)))
  expect_true(any(is.na(res$Lb)))

  # Check result: Locus balance.
  expect_equal(res$Lb[1], 253 / 491)
  expect_equal(res$Lb[2], 309.5 / 632)
  expect_equal(res$Lb[3], 212.5 / 384)

  expect_equal(res$Lb[4], 152 / 241)
  expect_equal(res$Lb[5], 154.5 / 326)
  expect_equal(res$Lb[6], as.numeric(NA))

  # Check result: Peaks.
  expect_equal(res$Peaks[1], 6)
  expect_equal(res$Peaks[2], 6)
  expect_equal(res$Peaks[3], 4)

  expect_equal(res$Peaks[4], 6)
  expect_equal(res$Peaks[5], 6)
  expect_equal(res$Peaks[6], 4)

  # Check result: Min peak height.
  expect_equal(unique(res$Min), c(253, 309.5, 212.5, 152, 154.5, NA))

  # Check result: Max peak height.
  expect_equal(unique(res$Max), c(491, 632, 384, 241, 326, NA))


  # TEST 08 -------------------------------------------------------------------
  # Test that peak ratio Lb can be calculated for data including
  # one locus dropout.

  res <- calculate_lb(
    data = set2, ref = ref2, option = "peak", by_dye = FALSE,
    ol_rm = FALSE, sex_rm = FALSE, na = NULL, kit = "SGMplus",
    ignore_case = TRUE, word = FALSE, exact = FALSE
  )

  # Check return class.
  expect_match(class(res), class(data.frame()))

  # Check that expected columns exist.
  expect_false(is.null(res$Sample.Name))
  expect_false(is.null(res$Min))
  expect_false(is.null(res$Max))
  expect_false(is.null(res$Peaks))
  expect_false(is.null(res$Lb))

  # Check for NA's.
  expect_false(any(is.na(res$Sample.Name)))
  expect_true(any(is.na(res$Min)))
  expect_true(any(is.na(res$Max)))
  expect_false(any(is.na(res$Peaks)))
  expect_true(any(is.na(res$Lb)))

  # Check result: Locus balance.
  expect_equal(res$Lb[1], 212.5 / 632)

  expect_equal(res$Lb[2], as.numeric(NA))

  # Check result: Peaks.
  expect_equal(res$Peaks[1], 16)

  expect_equal(res$Peaks[2], 16)

  # Check result: Min peak height.
  expect_equal(unique(res$Min), c(212.5, NA))

  # Check result: Max peak height.
  expect_equal(unique(res$Max), c(632, NA))


  # TEST 09 -------------------------------------------------------------------
  # Test that proportional Lb by dye can be calculated for unfiltered data.

  # Analyse dataframe.
  res <- calculate_lb(
    data = set1, ref = NULL, option = "prop", by_dye = TRUE,
    ol_rm = FALSE, sex_rm = FALSE, na = NULL, kit = "SGMplus",
    ignore_case = TRUE, word = FALSE, exact = FALSE
  )

  # Check return class.
  expect_match(class(res), class(data.frame()))

  # Check that expected columns exist.
  expect_false(is.null(res$Sample.Name))
  expect_false(is.null(res$Marker))
  expect_false(is.null(res$TPH))
  expect_false(is.null(res$Peaks))
  expect_false(is.null(res$Dye))
  expect_false(is.null(res$TPPH))
  expect_false(is.null(res$Lb))

  # Check for NA's.
  expect_false(any(is.na(res$Sample.Name)))
  expect_false(any(is.na(res$Marker)))
  expect_false(any(is.na(res$TPH)))
  expect_false(any(is.na(res$Peaks)))
  expect_false(any(is.na(res$Dye)))
  expect_false(any(is.na(res$TPPH)))
  expect_false(any(is.na(res$Lb)))

  # Check result: Locus balance.
  expect_equal(res$Lb[1], 7324 / 34486)
  expect_equal(res$Lb[2], 7648 / 34486)
  expect_equal(res$Lb[3], 7911 / 34486)
  expect_equal(res$Lb[4], 6774 / 34486)
  expect_equal(res$Lb[5], 4829 / 34486)
  expect_equal(res$Lb[6], 5482 / 26214)
  expect_equal(res$Lb[7], 8098 / 26214)
  expect_equal(res$Lb[8], 6629 / 26214)
  expect_equal(res$Lb[9], 6005 / 26214)
  expect_equal(res$Lb[10], 5548 / 24822)
  expect_equal(res$Lb[11], 4975 / 24822)
  expect_equal(res$Lb[12], 7320 / 24822)
  expect_equal(res$Lb[13], 6979 / 24822)
  expect_equal(res$Lb[14], 16865 / 50136)
  expect_equal(res$Lb[15], 10906 / 50136)
  expect_equal(res$Lb[16], 10649 / 50136)
  expect_equal(res$Lb[17], 11716 / 50136)

  # Check result: Total peak height.
  expect_equal(res$TPH[1], 7324)
  expect_equal(res$TPH[2], 7648)
  expect_equal(res$TPH[3], 7911)
  expect_equal(res$TPH[4], 6774)
  expect_equal(res$TPH[5], 4829)
  expect_equal(res$TPH[6], 5482)
  expect_equal(res$TPH[7], 8098)
  expect_equal(res$TPH[8], 6629)
  expect_equal(res$TPH[9], 6005)
  expect_equal(res$TPH[10], 5548)
  expect_equal(res$TPH[11], 4975)
  expect_equal(res$TPH[12], 7320)
  expect_equal(res$TPH[13], 6979)
  expect_equal(res$TPH[14], 16865)
  expect_equal(res$TPH[15], 10906)
  expect_equal(res$TPH[16], 10649)
  expect_equal(res$TPH[17], 11716)

  # Check result: Total profile peak height.
  expect_equal(unique(res$TPPH), c(34486, 26214, 24822, 50136))


  # TEST 10 -------------------------------------------------------------------
  # Test that proportional Lb by dye can be calculated for unfiltered data
  # and off-ladder peaks removed.

  # Analyse dataframe.
  res <- calculate_lb(
    data = set1, ref = NULL, option = "prop", by_dye = TRUE,
    ol_rm = TRUE, sex_rm = FALSE, na = NULL, kit = "SGMplus",
    ignore_case = TRUE, word = FALSE, exact = FALSE
  )

  # Check return class.
  expect_match(class(res), class(data.frame()))

  # Check that expected columns exist.
  expect_false(is.null(res$Sample.Name))
  expect_false(is.null(res$Marker))
  expect_false(is.null(res$TPH))
  expect_false(is.null(res$Peaks))
  expect_false(is.null(res$Dye))
  expect_false(is.null(res$TPPH))
  expect_false(is.null(res$Lb))

  # Check for NA's.
  expect_false(any(is.na(res$Sample.Name)))
  expect_false(any(is.na(res$Marker)))
  expect_false(any(is.na(res$TPH)))
  expect_false(any(is.na(res$Peaks)))
  expect_false(any(is.na(res$Dye)))
  expect_false(any(is.na(res$TPPH)))
  expect_false(any(is.na(res$Lb)))

  # Check result: Locus balance.
  expect_equal(res$Lb[1], 7131 / 34293)
  expect_equal(res$Lb[2], 7648 / 34293)
  expect_equal(res$Lb[3], 7911 / 34293)
  expect_equal(res$Lb[4], 6774 / 34293)
  expect_equal(res$Lb[5], 4829 / 34293)
  expect_equal(res$Lb[6], 5482 / 26214)
  expect_equal(res$Lb[7], 8098 / 26214)
  expect_equal(res$Lb[8], 6629 / 26214)
  expect_equal(res$Lb[9], 6005 / 26214)
  expect_equal(res$Lb[10], 5548 / 24822)
  expect_equal(res$Lb[11], 4975 / 24822)
  expect_equal(res$Lb[12], 7320 / 24822)
  expect_equal(res$Lb[13], 6979 / 24822)
  expect_equal(res$Lb[14], 16865 / 50136)
  expect_equal(res$Lb[15], 10906 / 50136)
  expect_equal(res$Lb[16], 10649 / 50136)
  expect_equal(res$Lb[17], 11716 / 50136)

  # Check result: Total peak height.
  expect_equal(res$TPH[1], 7131)
  expect_equal(res$TPH[2], 7648)
  expect_equal(res$TPH[3], 7911)
  expect_equal(res$TPH[4], 6774)
  expect_equal(res$TPH[5], 4829)
  expect_equal(res$TPH[6], 5482)
  expect_equal(res$TPH[7], 8098)
  expect_equal(res$TPH[8], 6629)
  expect_equal(res$TPH[9], 6005)
  expect_equal(res$TPH[10], 5548)
  expect_equal(res$TPH[11], 4975)
  expect_equal(res$TPH[12], 7320)
  expect_equal(res$TPH[13], 6979)
  expect_equal(res$TPH[14], 16865)
  expect_equal(res$TPH[15], 10906)
  expect_equal(res$TPH[16], 10649)
  expect_equal(res$TPH[17], 11716)

  # Check result: Total profile peak height.
  expect_equal(unique(res$TPPH), c(34293, 26214, 24822, 50136))


  # TEST 11 -------------------------------------------------------------------
  # Test that proportional Lb by dye can be calculated for unfiltered data,
  # with off-ladder peaks, and sex markers removed.

  # Analyse dataframe.
  res <- calculate_lb(
    data = set1, ref = NULL, option = "prop", by_dye = TRUE,
    ol_rm = TRUE, sex_rm = TRUE, na = NULL, kit = "SGMplus",
    ignore_case = TRUE, word = FALSE, exact = FALSE
  )

  # Check return class.
  expect_match(class(res), class(data.frame()))

  # Check that expected columns exist.
  expect_false(is.null(res$Sample.Name))
  expect_false(is.null(res$Marker))
  expect_false(is.null(res$TPH))
  expect_false(is.null(res$Peaks))
  expect_false(is.null(res$Dye))
  expect_false(is.null(res$TPPH))
  expect_false(is.null(res$Lb))

  # Check for NA's.
  expect_false(any(is.na(res$Sample.Name)))
  expect_false(any(is.na(res$Marker)))
  expect_false(any(is.na(res$TPH)))
  expect_false(any(is.na(res$Peaks)))
  expect_false(any(is.na(res$Dye)))
  expect_false(any(is.na(res$TPPH)))
  expect_false(any(is.na(res$Lb)))

  # Check result: Locus balance.
  expect_equal(res$Lb[1], 7648 / 27162)
  expect_equal(res$Lb[2], 7911 / 27162)
  expect_equal(res$Lb[3], 6774 / 27162)
  expect_equal(res$Lb[4], 4829 / 27162)
  expect_equal(res$Lb[5], 5482 / 26214)
  expect_equal(res$Lb[6], 8098 / 26214)
  expect_equal(res$Lb[7], 6629 / 26214)
  expect_equal(res$Lb[8], 6005 / 26214)
  expect_equal(res$Lb[9], 5548 / 24822)
  expect_equal(res$Lb[10], 4975 / 24822)
  expect_equal(res$Lb[11], 7320 / 24822)
  expect_equal(res$Lb[12], 6979 / 24822)
  expect_equal(res$Lb[13], 16865 / 50136)
  expect_equal(res$Lb[14], 10906 / 50136)
  expect_equal(res$Lb[15], 10649 / 50136)
  expect_equal(res$Lb[16], 11716 / 50136)

  # Check result: Total peak height.
  expect_equal(res$TPH[1], 7648)
  expect_equal(res$TPH[2], 7911)
  expect_equal(res$TPH[3], 6774)
  expect_equal(res$TPH[4], 4829)
  expect_equal(res$TPH[5], 5482)
  expect_equal(res$TPH[6], 8098)
  expect_equal(res$TPH[7], 6629)
  expect_equal(res$TPH[8], 6005)
  expect_equal(res$TPH[9], 5548)
  expect_equal(res$TPH[10], 4975)
  expect_equal(res$TPH[11], 7320)
  expect_equal(res$TPH[12], 6979)
  expect_equal(res$TPH[13], 16865)
  expect_equal(res$TPH[14], 10906)
  expect_equal(res$TPH[15], 10649)
  expect_equal(res$TPH[16], 11716)

  # Check result: Total profile peak height.
  expect_equal(unique(res$TPPH), c(27162, 26214, 24822, 50136))


  # TEST 12 -------------------------------------------------------------------
  # Test that proportional Lb by dye can be calculated for filtered data.

  # Analyse dataframe.
  res <- calculate_lb(
    data = set1, ref = ref1, option = "prop", by_dye = TRUE,
    ol_rm = FALSE, sex_rm = FALSE, na = NULL, kit = "SGMplus",
    ignore_case = TRUE, word = FALSE, exact = FALSE
  )

  # Check return class.
  expect_match(class(res), class(data.frame()))

  # Check that expected columns exist.
  expect_false(is.null(res$Sample.Name))
  expect_false(is.null(res$Marker))
  expect_false(is.null(res$TPH))
  expect_false(is.null(res$Peaks))
  expect_false(is.null(res$Dye))
  expect_false(is.null(res$TPPH))
  expect_false(is.null(res$Lb))

  # Check for NA's.
  expect_false(any(is.na(res$Sample.Name)))
  expect_false(any(is.na(res$Marker)))
  expect_false(any(is.na(res$TPH)))
  expect_false(any(is.na(res$Peaks)))
  expect_false(any(is.na(res$Dye)))
  expect_false(any(is.na(res$TPPH)))
  expect_false(any(is.na(res$Lb)))

  # Check result: Locus balance.
  expect_equal(res$Lb[1], 7131 / 33079)
  expect_equal(res$Lb[2], 7308 / 33079)
  expect_equal(res$Lb[3], 7911 / 33079)
  expect_equal(res$Lb[4], 6282 / 33079)
  expect_equal(res$Lb[5], 4447 / 33079)
  expect_equal(res$Lb[6], 5033 / 24651)
  expect_equal(res$Lb[7], 7847 / 24651)
  expect_equal(res$Lb[8], 6088 / 24651)
  expect_equal(res$Lb[9], 5683 / 24651)
  expect_equal(res$Lb[10], 4757 / 22933)
  expect_equal(res$Lb[11], 4573 / 22933)
  expect_equal(res$Lb[12], 7005 / 22933)
  expect_equal(res$Lb[13], 6598 / 22933)
  expect_equal(res$Lb[14], 16099 / 47097)
  expect_equal(res$Lb[15], 9805 / 47097)
  expect_equal(res$Lb[16], 10287 / 47097)
  expect_equal(res$Lb[17], 10906 / 47097)

  # Check result: Total peak height.
  expect_equal(res$TPH[1], 7131)
  expect_equal(res$TPH[2], 7308)
  expect_equal(res$TPH[3], 7911)
  expect_equal(res$TPH[4], 6282)
  expect_equal(res$TPH[5], 4447)
  expect_equal(res$TPH[6], 5033)
  expect_equal(res$TPH[7], 7847)
  expect_equal(res$TPH[8], 6088)
  expect_equal(res$TPH[9], 5683)
  expect_equal(res$TPH[10], 4757)
  expect_equal(res$TPH[11], 4573)
  expect_equal(res$TPH[12], 7005)
  expect_equal(res$TPH[13], 6598)
  expect_equal(res$TPH[14], 16099)
  expect_equal(res$TPH[15], 9805)
  expect_equal(res$TPH[16], 10287)
  expect_equal(res$TPH[17], 10906)

  # Check result: Total profile peak height.
  expect_equal(unique(res$TPPH), c(33079, 24651, 22933, 47097))


  # TEST 13 -------------------------------------------------------------------
  # Test that proportional Lb by dye can be calculated for filtered data
  # and off-ladder peaks removed.

  # Analyse dataframe.
  res <- calculate_lb(
    data = set1, ref = ref1, option = "prop", by_dye = TRUE,
    ol_rm = TRUE, sex_rm = FALSE, na = NULL, kit = "SGMplus",
    ignore_case = TRUE, word = FALSE, exact = FALSE
  )

  # Check return class.
  expect_match(class(res), class(data.frame()))

  # Check that expected columns exist.
  expect_false(is.null(res$Sample.Name))
  expect_false(is.null(res$Marker))
  expect_false(is.null(res$TPH))
  expect_false(is.null(res$Peaks))
  expect_false(is.null(res$Dye))
  expect_false(is.null(res$TPPH))
  expect_false(is.null(res$Lb))

  # Check for NA's.
  expect_false(any(is.na(res$Sample.Name)))
  expect_false(any(is.na(res$Marker)))
  expect_false(any(is.na(res$TPH)))
  expect_false(any(is.na(res$Peaks)))
  expect_false(any(is.na(res$Dye)))
  expect_false(any(is.na(res$TPPH)))
  expect_false(any(is.na(res$Lb)))

  # Check result: Locus balance.
  expect_equal(res$Lb[1], 7131 / 33079)
  expect_equal(res$Lb[2], 7308 / 33079)
  expect_equal(res$Lb[3], 7911 / 33079)
  expect_equal(res$Lb[4], 6282 / 33079)
  expect_equal(res$Lb[5], 4447 / 33079)
  expect_equal(res$Lb[6], 5033 / 24651)
  expect_equal(res$Lb[7], 7847 / 24651)
  expect_equal(res$Lb[8], 6088 / 24651)
  expect_equal(res$Lb[9], 5683 / 24651)
  expect_equal(res$Lb[10], 4757 / 22933)
  expect_equal(res$Lb[11], 4573 / 22933)
  expect_equal(res$Lb[12], 7005 / 22933)
  expect_equal(res$Lb[13], 6598 / 22933)
  expect_equal(res$Lb[14], 16099 / 47097)
  expect_equal(res$Lb[15], 9805 / 47097)
  expect_equal(res$Lb[16], 10287 / 47097)
  expect_equal(res$Lb[17], 10906 / 47097)

  # Check result: Total peak height.
  expect_equal(res$TPH[1], 7131)
  expect_equal(res$TPH[2], 7308)
  expect_equal(res$TPH[3], 7911)
  expect_equal(res$TPH[4], 6282)
  expect_equal(res$TPH[5], 4447)
  expect_equal(res$TPH[6], 5033)
  expect_equal(res$TPH[7], 7847)
  expect_equal(res$TPH[8], 6088)
  expect_equal(res$TPH[9], 5683)
  expect_equal(res$TPH[10], 4757)
  expect_equal(res$TPH[11], 4573)
  expect_equal(res$TPH[12], 7005)
  expect_equal(res$TPH[13], 6598)
  expect_equal(res$TPH[14], 16099)
  expect_equal(res$TPH[15], 9805)
  expect_equal(res$TPH[16], 10287)
  expect_equal(res$TPH[17], 10906)

  # Check result: Total profile peak height.
  expect_equal(unique(res$TPPH), c(33079, 24651, 22933, 47097))


  # TEST 14 -------------------------------------------------------------------
  # Test that proportional Lb by dye can be calculated for filtered data,
  # with off-ladder peaks, and sex markers removed.

  # Analyse dataframe.
  res <- calculate_lb(
    data = set1, ref = ref1, option = "prop", by_dye = TRUE,
    ol_rm = TRUE, sex_rm = TRUE, na = NULL, kit = "SGMplus",
    ignore_case = TRUE, word = FALSE, exact = FALSE
  )

  # Check return class.
  expect_match(class(res), class(data.frame()))

  # Check that expected columns exist.
  expect_false(is.null(res$Sample.Name))
  expect_false(is.null(res$Marker))
  expect_false(is.null(res$TPH))
  expect_false(is.null(res$Peaks))
  expect_false(is.null(res$Dye))
  expect_false(is.null(res$TPPH))
  expect_false(is.null(res$Lb))

  # Check for NA's.
  expect_false(any(is.na(res$Sample.Name)))
  expect_false(any(is.na(res$Marker)))
  expect_false(any(is.na(res$TPH)))
  expect_false(any(is.na(res$Peaks)))
  expect_false(any(is.na(res$Dye)))
  expect_false(any(is.na(res$TPPH)))
  expect_false(any(is.na(res$Lb)))

  # Check result: Locus balance.
  expect_equal(res$Lb[1], 7308 / 25948)
  expect_equal(res$Lb[2], 7911 / 25948)
  expect_equal(res$Lb[3], 6282 / 25948)
  expect_equal(res$Lb[4], 4447 / 25948)
  expect_equal(res$Lb[5], 5033 / 24651)
  expect_equal(res$Lb[6], 7847 / 24651)
  expect_equal(res$Lb[7], 6088 / 24651)
  expect_equal(res$Lb[8], 5683 / 24651)
  expect_equal(res$Lb[9], 4757 / 22933)
  expect_equal(res$Lb[10], 4573 / 22933)
  expect_equal(res$Lb[11], 7005 / 22933)
  expect_equal(res$Lb[12], 6598 / 22933)
  expect_equal(res$Lb[13], 16099 / 47097)
  expect_equal(res$Lb[14], 9805 / 47097)
  expect_equal(res$Lb[15], 10287 / 47097)
  expect_equal(res$Lb[16], 10906 / 47097)

  # Check result: Total peak height.
  expect_equal(res$TPH[1], 7308)
  expect_equal(res$TPH[2], 7911)
  expect_equal(res$TPH[3], 6282)
  expect_equal(res$TPH[4], 4447)
  expect_equal(res$TPH[5], 5033)
  expect_equal(res$TPH[6], 7847)
  expect_equal(res$TPH[7], 6088)
  expect_equal(res$TPH[8], 5683)
  expect_equal(res$TPH[9], 4757)
  expect_equal(res$TPH[10], 4573)
  expect_equal(res$TPH[11], 7005)
  expect_equal(res$TPH[12], 6598)
  expect_equal(res$TPH[13], 16099)
  expect_equal(res$TPH[14], 9805)
  expect_equal(res$TPH[15], 10287)
  expect_equal(res$TPH[16], 10906)

  # Check result: Total profile peak height.
  expect_equal(unique(res$TPPH), c(25948, 24651, 22933, 47097))


  # TEST 15 -------------------------------------------------------------------
  # Test when a marker is missing from a sample.

  # Remove TH01 from the first sample.
  setMissing <- set2[!(set2$Marker == "TH01" & set2$Sample.Name == "SampleA01"), ]

  # Test that proportional Lb by dye can be calculated for filtered data,
  # with off-ladder peaks removed and markers are missing.

  # This work since ref is provided (data is filtered and missing markers added).
  res <- calculate_lb(
    data = setMissing, ref = ref2, option = "prop", by_dye = TRUE,
    ol_rm = TRUE, sex_rm = FALSE, na = NULL, kit = "SGMplus",
    ignore_case = TRUE, word = FALSE, exact = FALSE
  )

  # Same as above but global Lb.
  res <- calculate_lb(
    data = setMissing, ref = ref2, option = "prop", by_dye = FALSE,
    ol_rm = TRUE, sex_rm = FALSE, na = NULL, kit = "SGMplus",
    ignore_case = TRUE, word = FALSE, exact = FALSE
  )

  # This work in version >=1.6.0.9002 since the missing marker is detected and added.
  res <- calculate_lb(
    data = setMissing, ref = NULL, option = "prop", by_dye = TRUE,
    ol_rm = TRUE, sex_rm = FALSE, na = NULL, kit = "SGMplus",
    ignore_case = TRUE, word = FALSE, exact = FALSE
  )

  # Same as above but global Lb (this work in version >=1.6.0.9002).
  res <- calculate_lb(
    data = setMissing, ref = NULL, option = "prop", by_dye = FALSE,
    ol_rm = TRUE, sex_rm = FALSE, na = NULL, kit = "SGMplus",
    ignore_case = TRUE, word = FALSE, exact = FALSE
  )


  # TEST 16 -------------------------------------------------------------------
  # Test when all markers in one dye channel is missing from a sample.

  # Remove yellow dye channel from the first sample.
  setMissing <- set2[!(set2$Dye == "Y" & set2$Sample.Name == "SampleA01"), ]

  # Test that proportional Lb by dye can be calculated for filtered data,
  # with off-ladder peaks removed and markers are missing.

  # This work since ref is provided (data is filtered and missing markers added).
  res <- calculate_lb(
    data = setMissing, ref = ref2, option = "prop", by_dye = TRUE,
    ol_rm = TRUE, sex_rm = FALSE, na = NULL, kit = "SGMplus",
    ignore_case = TRUE, word = FALSE, exact = FALSE
  )

  # Same as above but global Lb.
  res <- calculate_lb(
    data = setMissing, ref = ref2, option = "prop", by_dye = FALSE,
    ol_rm = TRUE, sex_rm = FALSE, na = NULL, kit = "SGMplus",
    ignore_case = TRUE, word = FALSE, exact = FALSE
  )

  # This work in version >=1.6.0.9002 since the missing marker is detected and added.
  res <- calculate_lb(
    data = setMissing, ref = NULL, option = "prop", by_dye = TRUE,
    ol_rm = TRUE, sex_rm = FALSE, na = NULL, kit = "SGMplus",
    ignore_case = TRUE, word = FALSE, exact = FALSE
  )

  # Same as above but global Lb (this work in version >=1.6.0.9002).
  res <- calculate_lb(
    data = setMissing, ref = NULL, option = "prop", by_dye = FALSE,
    ol_rm = TRUE, sex_rm = FALSE, na = NULL, kit = "SGMplus",
    ignore_case = TRUE, word = FALSE, exact = FALSE
  )


  # TEST 17 -------------------------------------------------------------------
  # Test that 'fat' data throws error.

  # Expect error due to 'fat' data.
  expect_error(calculate_lb(data = set1Fat))
  
  
  # NEW TEST for option "marker" ----------------------------------------------
  # TEST 18 -------------------------------------------------------------------
  # Test that marker ratio Lb by dye can be calculated for data including
  # one locus dropout.
  
  # Analyse dataframe for "marker" option by dye
  res <- calculate_lb(
    data = set2, ref = ref2, option = "marker", by_dye = TRUE,
    ol_rm = FALSE, sex_rm = FALSE, na = NULL, kit = "SGMplus",
    ignore_case = TRUE, word = FALSE, exact = FALSE
  )
  
  # Check return class.
  expect_match(class(res), class(data.frame()))
  
  # Check that expected columns exist.
  expect_false(is.null(res$Sample.Name))
  expect_false(is.null(res$Dye))
  expect_false(is.null(res$Min.TPH))
  expect_false(is.null(res$Max.TPH))
  expect_false(is.null(res$Peaks))
  expect_false(is.null(res$Lb))
  
  # Check for NA's.
  expect_false(any(is.na(res$Sample.Name)))
  expect_false(any(is.na(res$Dye)))
  expect_true(any(is.na(res$Min.TPH)))
  expect_true(any(is.na(res$Max.TPH)))
  expect_false(any(is.na(res$Peaks)))
  expect_true(any(is.na(res$Lb)))
  
  # Check result: Locus balance.
  expect_equal(res$Lb[1], 506 / 914)
  expect_equal(res$Lb[2], 619 / 1219)
  expect_equal(res$Lb[3], 425 / 743)
  
  expect_equal(res$Lb[4], 304 / 440)
  expect_equal(res$Lb[5], 309 / 638)
  expect_equal(res$Lb[6], as.numeric(NA))
  
  # Check result: Markers.
  expect_equal(res$Peaks[1], 6)
  expect_equal(res$Peaks[2], 6)
  expect_equal(res$Peaks[3], 4)
  
  expect_equal(res$Peaks[4], 6)
  expect_equal(res$Peaks[5], 6)
  expect_equal(res$Peaks[6], 4)
  
  # Check result: Min marker height.
  expect_equal(unique(res$Min.TPH), c(506, 619, 425, 304, 309, NA))
  
  # Check result: Max marker height.
  expect_equal(unique(res$Max.TPH), c(914, 1219, 743, 440, 638, NA))
  
  
  # TEST 19 -------------------------------------------------------------------
  # Test that marker ratio Lb can be calculated for data including
  # one locus dropout globally.
  
  res <- calculate_lb(
    data = set2, ref = ref2, option = "marker", by_dye = FALSE,
    ol_rm = FALSE, sex_rm = FALSE, na = NULL, kit = "SGMplus",
    ignore_case = TRUE, word = FALSE, exact = FALSE
  )
  
  # Check return class.
  expect_match(class(res), class(data.frame()))
  
  # Check that expected columns exist.
  expect_false(is.null(res$Sample.Name))
  expect_false(is.null(res$Min.TPH))
  expect_false(is.null(res$Max.TPH))
  expect_false(is.null(res$Peaks))
  expect_false(is.null(res$Lb))
  
  # Check for NA's.
  expect_false(any(is.na(res$Sample.Name)))
  expect_true(any(is.na(res$Min.TPH)))
  expect_true(any(is.na(res$Max.TPH)))
  expect_false(any(is.na(res$Peaks)))
  expect_true(any(is.na(res$Lb)))
  
  # Check result: Locus balance.
  expect_equal(res$Lb[1], 425 / 1219)
  
  expect_equal(res$Lb[2], as.numeric(NA))
  
  # Check result: Markers.
  expect_equal(res$Peaks[1], 16)
  
  expect_equal(res$Peaks[2], 16)
  
  # Check result: Min marker height.
  expect_equal(unique(res$Min.TPH), c(425, NA))
  
  # Check result: Max marker height.
  expect_equal(unique(res$Max.TPH), c(1219, NA))
  
  
})
