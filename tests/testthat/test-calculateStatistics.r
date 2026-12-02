################################################################################
# CHANGE LOG
# 10.08.2024: Updated test 4 to match strvalidator > 2.4.1 
# 23.05.2020: First version.
#
# require(testthat)
# test_dir("inst/tests/")
# test_file("tests/testthat/test-calculateStatistics.r")
# test_dir("tests/testthat")

test_that("calculateStatistics", {
  # Toleranse for numeric comparisons as absolute difference.
  threshold <- 0.00001

  # Get test data.
  data(set2)
  data(ref2)

  data(set1)
  data(ref1)

  set1 <- slim(
    data = set1,
    fix = c("Sample.Name", "Marker", "Dye"),
    stack = c("Allele", "Height")
  )

  ref1 <- slim(
    data = ref1,
    fix = c("Sample.Name", "Marker"),
    stack = c("Allele")
  )

  # TEST 01 -------------------------------------------------------------------

  # Analyse dataframe.
  tmp <- calculate_hb(data = set2, ref = ref2, hb = 3, kit = "SGMPlus", ignore_case = TRUE)

  # Calculate summary statistics.
  res <- calculate_statistics(
    data = tmp, target = "Hb",
    quant = 0.05, group = c("Marker")
  )

  # Check return class.
  expect_match(class(res), class(data.frame()))

  # Check that expected columns exist.
  expect_true(is.null(res$Sample.Name))
  expect_false(is.null(res$Marker))
  expect_false(is.null(res$Hb.n))
  expect_false(is.null(res$Hb.Mean))
  expect_false(is.null(res$Hb.Sd))
  expect_false(is.null(res$Hb.Perc.5))

  # Check for NA's.
  expect_false(any(is.na(res$Marker)))
  expect_false(any(is.na(res$Hb.n)))
  expect_false(any(is.na(res$Hb.Min)))
  expect_false(any(is.na(res$Hb.Mean)))
  expect_false(any(is.na(res$Hb.Sd)))
  expect_false(any(is.na(res$Hb.Perc.5)))

  # Check result: number of values for heterozygous balance.
  expect_equal(res$Hb.n[1], 2)
  expect_equal(res$Hb.n[2], 2)
  expect_equal(res$Hb.n[3], 2)
  expect_equal(res$Hb.n[4], 2)
  expect_equal(res$Hb.n[5], 2)

  # Check result: Mean heterozygous balance.
  expect_equal(res$Hb.Mean[1], mean(c(402 / 460, 215 / 225)))
  expect_equal(res$Hb.Mean[2], mean(c(423 / 491, 198 / 241)))
  expect_equal(res$Hb.Mean[3], mean(c(587 / 632, 312 / 326)))
  expect_equal(res$Hb.Mean[4], mean(c(361 / 398, 195 / 206)))
  expect_equal(res$Hb.Mean[5], mean(c(359 / 384, 179 / 183)))

  # Check result: Heterozygous balance standard deviation.
  expect_equal(res$Hb.Sd[1], sd(c(402 / 460, 215 / 225)))
  expect_equal(res$Hb.Sd[2], sd(c(423 / 491, 198 / 241)))
  expect_equal(res$Hb.Sd[3], sd(c(587 / 632, 312 / 326)))
  expect_equal(res$Hb.Sd[4], sd(c(361 / 398, 195 / 206)))
  expect_equal(res$Hb.Sd[5], sd(c(359 / 384, 179 / 183)))

  # Check result: 5 percentile for heterozygous balance.
  expect_equal(res$Hb.Perc.5[1], as.numeric(quantile(c(402 / 460, 215 / 225), 0.05)))
  expect_equal(res$Hb.Perc.5[2], as.numeric(quantile(c(423 / 491, 198 / 241), 0.05)))
  expect_equal(res$Hb.Perc.5[3], as.numeric(quantile(c(587 / 632, 312 / 326), 0.05)))
  expect_equal(res$Hb.Perc.5[4], as.numeric(quantile(c(361 / 398, 195 / 206), 0.05)))
  expect_equal(res$Hb.Perc.5[5], as.numeric(quantile(c(359 / 384, 179 / 183), 0.05)))


  # TEST 02 -------------------------------------------------------------------

  # Analyse dataframe.
  tmp <- calculate_hb(data = set2, ref = ref2, hb = 3, kit = "SGMPlus", ignore_case = TRUE)

  # Calculate summary statistics.
  res <- calculate_statistics(
    data = tmp, target = "Hb",
    quant = 0.10, group = NULL
  )


  # Check return class.
  expect_match(class(res), class(data.frame()))

  # Check that expected columns exist.
  expect_true(is.null(res$Sample.Name))
  expect_true(is.null(res$Marker))
  expect_false(is.null(res$Hb.n))
  expect_false(is.null(res$Hb.Mean))
  expect_false(is.null(res$Hb.Sd))
  expect_false(is.null(res$Hb.Perc.10))

  # Check for NA's.
  expect_false(any(is.na(res$Hb.n)))
  expect_false(any(is.na(res$Hb.Min)))
  expect_false(any(is.na(res$Hb.Mean)))
  expect_false(any(is.na(res$Hb.Sd)))
  expect_false(any(is.na(res$Hb.Perc.10)))

  # Check result: number of values for heterozygous balance.
  expect_equal(res$Hb.n[1], 10)

  # Check result: Mean heterozygous balance.
  expect_equal(res$Hb.Mean[1], mean(c(
    402 / 460, 215 / 225,
    423 / 491, 198 / 241,
    587 / 632, 312 / 326,
    361 / 398, 195 / 206,
    359 / 384, 179 / 183
  )))

  # Check result: Heterozygous balance standard deviation.
  expect_equal(res$Hb.Sd[1], sd(c(
    402 / 460, 215 / 225,
    423 / 491, 198 / 241,
    587 / 632, 312 / 326,
    361 / 398, 195 / 206,
    359 / 384, 179 / 183
  )))

  # Check result: 10 percentile for heterozygous balance.
  expect_equal(res$Hb.Perc.10[1], as.numeric(quantile(c(
    402 / 460, 215 / 225,
    423 / 491, 198 / 241,
    587 / 632, 312 / 326,
    361 / 398, 195 / 206,
    359 / 384, 179 / 183
  ), 0.10)))


  # TEST 03 -------------------------------------------------------------------

  # Analyse dataframe.
  tmp <- calculate_lb(data = set1, ref = ref1, option = "prop", kit = "ESX17", ignore_case = TRUE)

  # Calculate summary statistics.
  res <- calculate_statistics(
    data = tmp, target = "Lb",
    quant = 0.50, group = c("Marker")
  )

  # Check return class.
  expect_match(class(res), class(data.frame()))

  # Check that expected columns exist.
  expect_true(is.null(res$Sample.Name))
  expect_false(is.null(res$Marker))
  expect_false(is.null(res$Lb.n))
  expect_false(is.null(res$Lb.Mean))
  expect_false(is.null(res$Lb.Sd))
  expect_false(is.null(res$Lb.Perc.50))

  # Check for NA's.
  expect_false(any(is.na(res$Marker)))
  expect_false(any(is.na(res$Lb.n)))
  expect_false(any(is.na(res$Lb.Min)))
  expect_false(any(is.na(res$Lb.Mean)))
  expect_false(any(is.na(res$Lb.Sd)))
  expect_false(any(is.na(res$Lb.Perc.50)))

  # Check result: number of values for inter-locus balance.
  expect_true(all(res$Lb.n == 8))

  # Check result: Min inter-locus balance.
  expect_equal(res$Lb.Min[1], 0.048600544)
  expect_equal(res$Lb.Min[2], 0.048662025)
  expect_equal(res$Lb.Min[3], 0.049292203)
  expect_equal(res$Lb.Min[4], 0.037338186)
  expect_equal(res$Lb.Min[5], 0.03024454)
  expect_equal(res$Lb.Min[6], 0.039394177)
  expect_equal(res$Lb.Min[7], 0.048654504)
  expect_equal(res$Lb.Min[8], 0.041719227)
  expect_equal(res$Lb.Min[9], 0.037007766)
  expect_equal(res$Lb.Min[10], 0.034652096)
  expect_equal(res$Lb.Min[11], 0.032356098)
  expect_equal(res$Lb.Min[12], 0.042946988)
  expect_equal(res$Lb.Min[13], 0.04126255)
  expect_equal(res$Lb.Min[14], 0.107477969)
  expect_equal(res$Lb.Min[15], 0.058938857)
  expect_equal(res$Lb.Min[16], 0.080518159)
  expect_equal(res$Lb.Min[17], 0.059245481)

  # Check result: Mean inter-locus balance.
  expect_equal(res$Lb.Mean[1], 0.052283019)
  expect_equal(res$Lb.Mean[2], 0.058387614)
  expect_equal(res$Lb.Mean[3], 0.055042658)
  expect_equal(res$Lb.Mean[4], 0.042483131)
  expect_equal(res$Lb.Mean[5], 0.038350197)
  expect_equal(res$Lb.Mean[6], 0.04650999)
  expect_equal(res$Lb.Mean[7], 0.058029856)
  expect_equal(res$Lb.Mean[8], 0.053037101)
  expect_equal(res$Lb.Mean[9], 0.045257733)
  expect_equal(res$Lb.Mean[10], 0.041672006)
  expect_equal(res$Lb.Mean[11], 0.037998933)
  expect_equal(res$Lb.Mean[12], 0.050232335)
  expect_equal(res$Lb.Mean[13], 0.050088299)
  expect_equal(res$Lb.Mean[14], 0.138718137)
  expect_equal(res$Lb.Mean[15], 0.069514774)
  expect_equal(res$Lb.Mean[16], 0.092054472)
  expect_equal(res$Lb.Mean[17], 0.070339746)

  # Check result: Inter-locus balance standard deviation.
  # Compare against the precision of the rounded reference values.
  expected <- c(
    0.003277776, 0.008279161, 0.004423236, 0.005637513, 0.005354049,
    0.00613077, 0.007031517, 0.006103916, 0.005214698, 0.004914415,
    0.005110143, 0.004469587, 0.005841286, 0.018571829, 0.00769572,
    0.009962088, 0.009275144
  )
  expect_lte(max(abs(res$Lb.Sd - expected)), 5e-10)

  # Check result: Max inter-locus balance.
  expect_equal(res$Lb.Max[1], 0.057763768)
  expect_equal(res$Lb.Max[2], 0.069457361)
  expect_equal(res$Lb.Max[3], 0.061920789)
  expect_equal(res$Lb.Max[4], 0.051510603)
  expect_equal(res$Lb.Max[5], 0.048600544)
  expect_equal(res$Lb.Max[6], 0.059365188)
  expect_equal(res$Lb.Max[7], 0.068569997)
  expect_equal(res$Lb.Max[8], 0.05912144)
  expect_equal(res$Lb.Max[9], 0.052885888)
  expect_equal(res$Lb.Max[10], 0.049457177)
  expect_equal(res$Lb.Max[11], 0.046060889)
  expect_equal(res$Lb.Max[12], 0.0559448)
  expect_equal(res$Lb.Max[13], 0.057138451)
  expect_equal(res$Lb.Max[14], 0.157758543)
  expect_equal(res$Lb.Max[15], 0.079043085)
  expect_equal(res$Lb.Max[16], 0.112178367)
  expect_equal(res$Lb.Max[17], 0.085363181)

  # Check result: 50 percentile for inter-locus balance.
  # Compare against the precision of the rounded reference values.
  expected <- c(
    0.05109985, 0.05865409, 0.05626877, 0.03965191, 0.03881472,
    0.04511564, 0.05743930, 0.05567573, 0.04520154, 0.04158521,
    0.03812017, 0.05022724, 0.05062542, 0.14312375, 0.06942801,
    0.09111388, 0.06878986
  )
  expect_lte(max(abs(res$Lb.Perc.50 - expected)), 5e-9)

  # TEST 04 -------------------------------------------------------------------

  # Analyse dataframe.
  tmp <- calculate_lb(
    data = set1, ref = ref1, option = "peak", by_dye = TRUE,
    kit = "ESX17", ignore_case = TRUE
  )

  # Calculate summary statistics.
  res <- calculate_statistics(
    data = tmp, target = "Lb",
    quant = 0.75, group = c("Dye")
  )

  # Check return class.
  expect_match(class(res), class(data.frame()))

  # Check that expected columns exist.
  expect_true(is.null(res$Sample.Name))
  expect_true(is.null(res$Marker))
  expect_false(is.null(res$Dye))
  expect_false(is.null(res$Lb.n))
  expect_false(is.null(res$Lb.Mean))
  expect_false(is.null(res$Lb.Sd))
  expect_false(is.null(res$Lb.Perc.75))

  # Check for NA's.
  expect_false(any(is.na(res$Lb.n)))
  expect_false(any(is.na(res$Lb.Min)))
  expect_false(any(is.na(res$Lb.Mean)))
  expect_false(any(is.na(res$Lb.Sd)))
  expect_false(any(is.na(res$Lb.Perc.75)))

  # Check result: number of values for inter-locus balance.
  expect_true(all(res$Lb.n == 8))

  # Check result: Min inter-locus balance.
  expect_equal(res$Lb.Min[1], 0.3550158, tolerance = threshold)
  expect_equal(res$Lb.Min[2], 0.503657, tolerance = threshold)
  expect_equal(res$Lb.Min[3], 0.4636628, tolerance = threshold)
  expect_equal(res$Lb.Min[4], 0.2922748, tolerance = threshold)

  # Check result: Mean inter-locus balance.
  expect_equal(res$Lb.Mean[1], 0.4834055, tolerance = threshold)
  expect_equal(res$Lb.Mean[2], 0.5898666, tolerance = threshold)
  expect_equal(res$Lb.Mean[3], 0.5875694, tolerance = threshold)
  expect_equal(res$Lb.Mean[4], 0.3749627, tolerance = threshold)

  # Check result: Inter-locus balance standard deviation.
  expect_equal(res$Lb.Sd[1], 0.1059861, tolerance = threshold)
  expect_equal(res$Lb.Sd[2], 0.0681509, tolerance = threshold)
  expect_equal(res$Lb.Sd[3], 0.09618440, tolerance = threshold)
  expect_equal(res$Lb.Sd[4], 0.08144057, tolerance = threshold)

  # Check result: Max inter-locus balance.
  expect_equal(res$Lb.Max[1], 0.6892895, tolerance = threshold)
  expect_equal(res$Lb.Max[2], 0.6788171, tolerance = threshold)
  expect_equal(res$Lb.Max[3], 0.7592627, tolerance = threshold)
  expect_equal(res$Lb.Max[4], 0.5070651, tolerance = threshold)

  # Check result: 75 percentile for inter-locus balance.
  expect_equal(res$Lb.Perc.75[1], 0.5130642, tolerance = threshold)
  expect_equal(res$Lb.Perc.75[2], 0.6371951, tolerance = threshold)
  expect_equal(res$Lb.Perc.75[3], 0.6304735, tolerance = threshold)
  expect_equal(res$Lb.Perc.75[4], 0.4351632, tolerance = threshold)
})
