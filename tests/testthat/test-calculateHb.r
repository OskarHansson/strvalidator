################################################################################
# CHANGE LOG
# 22.03.2019: Changed deprecated 'matches' to 'expect_match'.
# 29.08.2016: First tests 1-11.
#
# require(strvalidator)
# require(testthat)
# test_dir("inst/tests/")
# test_file("tests/testthat/test-calculateHb.r")
# test_dir("tests/testthat")

test_that("calculateHb", {
  # Get SGM Plus test data.
  data("set2")
  data("ref2")

  # Get Fusion test data and extract one sample.
  data("set6")
  set6 <- subset(set6, Sample.Name == "D_0.50000NG-2")
  data("ref61")
  data("ref62")

  # Create a dataset with two equally high maximum peaks.
  setEqual <- set2
  setEqual[setEqual$Marker == "D3S1358", ]$Height <- 400
  setEqual[setEqual$Marker == "D18S51", ]$Height <- 550

  # Create a dataset with extra peaks (unfiltered data).
  setUnfiltered <- set2
  extraName <- c("SampleA01", "SampleA01", "SampleA02")
  extraMarker <- c("D3S1358", "D16S539", "FGA")
  extraAllele <- c("17", "10", "24")
  extraHeight <- c(50, 400, 40)
  extraDye <- c("B", "B", "Y")
  extra <- data.frame(
    Sample.Name = extraName,
    Marker = extraMarker,
    Allele = extraAllele,
    Height = extraHeight,
    Dye = extraDye,
    stringsAsFactors = FALSE
  )
  setUnfiltered <- rbind(setUnfiltered, extra)



  # TEST 01 -------------------------------------------------------------------
  # Test normal calculation of hb=1.

  # Analyse dataframe.
  res <- calculate_hb(data = set2, ref = ref2, hb = 1, kit = "SGMplus", ignore_case = TRUE)

  # Check return class.
  expect_match(class(res), class(data.frame()))

  # Check that expected columns exist.
  expect_false(is.null(res$Sample.Name))
  expect_false(is.null(res$Marker))
  expect_false(is.null(res$Dye))
  expect_false(is.null(res$Delta))
  expect_false(is.null(res$HMW))
  expect_false(is.null(res$LMW))
  expect_false(is.null(res$MPH))
  expect_false(is.null(res$Hb))

  # Check for NA's.
  expect_false(any(is.na(res$Sample.Name)))
  expect_false(any(is.na(res$Marker)))
  expect_false(any(is.na(res$Dye)))
  expect_false(any(is.na(res$Delta)))
  expect_false(any(is.na(res$HMW)))
  expect_false(any(is.na(res$LMW)))
  expect_false(any(is.na(res$MPH)))
  expect_false(any(is.na(res$Hb)))

  # Check result: Repeat unit difference.
  expect_equal(res$Delta[1], 3)
  expect_equal(res$Delta[2], 2)
  expect_equal(res$Delta[3], 1)
  expect_equal(res$Delta[4], 15.2)
  expect_equal(res$Delta[5], 4)
  expect_equal(res$Delta[6], 3)
  expect_equal(res$Delta[7], 2)
  expect_equal(res$Delta[8], 1)
  expect_equal(res$Delta[9], 15.2)
  expect_equal(res$Delta[10], 4)

  # Check result: Heterozygous balance.
  expect_equal(res$Hb[1], 402 / 460)
  expect_equal(res$Hb[2], 491 / 423)
  expect_equal(res$Hb[3], 587 / 632)
  expect_equal(res$Hb[4], 361 / 398)
  expect_equal(res$Hb[5], 384 / 359)
  expect_equal(res$Hb[6], 215 / 225)
  expect_equal(res$Hb[7], 241 / 198)
  expect_equal(res$Hb[8], 312 / 326)
  expect_equal(res$Hb[9], 195 / 206)
  expect_equal(res$Hb[10], 179 / 183)

  # Check result: Mean peak height.
  expect_equal(res$MPH[1], 431)
  expect_equal(res$MPH[2], 457)
  expect_equal(res$MPH[3], 609.5)
  expect_equal(res$MPH[4], 379.5)
  expect_equal(res$MPH[5], 371.5)
  expect_equal(res$MPH[6], 220)
  expect_equal(res$MPH[7], 219.5)
  expect_equal(res$MPH[8], 319)
  expect_equal(res$MPH[9], 200.5)
  expect_equal(res$MPH[10], 181)


  # TEST 02 -------------------------------------------------------------------
  # Test normal calculation of hb=2.

  # Analyse dataframe.
  res <- calculate_hb(data = set2, ref = ref2, hb = 2, kit = "SGMplus", ignore_case = TRUE)

  # Check return class.
  expect_match(class(res), class(data.frame()))

  # Check that expected columns exist.
  expect_false(is.null(res$Sample.Name))
  expect_false(is.null(res$Marker))
  expect_false(is.null(res$Dye))
  expect_false(is.null(res$Delta))
  expect_false(is.null(res$LMW))
  expect_false(is.null(res$HMW))
  expect_false(is.null(res$MPH))
  expect_false(is.null(res$Hb))

  # Check for NA's.
  expect_false(any(is.na(res$Sample.Name)))
  expect_false(any(is.na(res$Marker)))
  expect_false(any(is.na(res$Dye)))
  expect_false(any(is.na(res$Delta)))
  expect_false(any(is.na(res$LMW)))
  expect_false(any(is.na(res$HMW)))
  expect_false(any(is.na(res$MPH)))
  expect_false(any(is.na(res$Hb)))

  # Check result: Repeat unit difference.
  expect_equal(res$Delta[1], 3)
  expect_equal(res$Delta[2], 2)
  expect_equal(res$Delta[3], 1)
  expect_equal(res$Delta[4], 15.2)
  expect_equal(res$Delta[5], 4)
  expect_equal(res$Delta[6], 3)
  expect_equal(res$Delta[7], 2)
  expect_equal(res$Delta[8], 1)
  expect_equal(res$Delta[9], 15.2)
  expect_equal(res$Delta[10], 4)

  # Check result: Heterozygous balance.
  expect_equal(res$Hb[1], 460 / 402)
  expect_equal(res$Hb[2], 423 / 491)
  expect_equal(res$Hb[3], 632 / 587)
  expect_equal(res$Hb[4], 398 / 361)
  expect_equal(res$Hb[5], 359 / 384)
  expect_equal(res$Hb[6], 225 / 215)
  expect_equal(res$Hb[7], 198 / 241)
  expect_equal(res$Hb[8], 326 / 312)
  expect_equal(res$Hb[9], 206 / 195)
  expect_equal(res$Hb[10], 183 / 179)

  # Check result: Mean peak height.
  expect_equal(res$MPH[1], 431)
  expect_equal(res$MPH[2], 457)
  expect_equal(res$MPH[3], 609.5)
  expect_equal(res$MPH[4], 379.5)
  expect_equal(res$MPH[5], 371.5)
  expect_equal(res$MPH[6], 220)
  expect_equal(res$MPH[7], 219.5)
  expect_equal(res$MPH[8], 319)
  expect_equal(res$MPH[9], 200.5)
  expect_equal(res$MPH[10], 181)


  # TEST 03 -------------------------------------------------------------------
  # Test normal calculation of hb=3.

  # Analyse dataframe.
  res <- calculate_hb(data = set2, ref = ref2, hb = 3, kit = "SGMplus", ignore_case = TRUE)

  # Check return class.
  expect_match(class(res), class(data.frame()))

  # Check that expected columns exist.
  expect_false(is.null(res$Sample.Name))
  expect_false(is.null(res$Marker))
  expect_false(is.null(res$Dye))
  expect_false(is.null(res$Delta))
  expect_false(is.null(res$Small))
  expect_false(is.null(res$Large))
  expect_false(is.null(res$MPH))
  expect_false(is.null(res$Hb))

  # Check for NA's.
  expect_false(any(is.na(res$Sample.Name)))
  expect_false(any(is.na(res$Marker)))
  expect_false(any(is.na(res$Dye)))
  expect_false(any(is.na(res$Delta)))
  expect_false(any(is.na(res$Small)))
  expect_false(any(is.na(res$Large)))
  expect_false(any(is.na(res$MPH)))
  expect_false(any(is.na(res$Hb)))

  # Check result: Repeat unit difference.
  expect_equal(res$Delta[1], 3)
  expect_equal(res$Delta[2], 2)
  expect_equal(res$Delta[3], 1)
  expect_equal(res$Delta[4], 15.2)
  expect_equal(res$Delta[5], 4)
  expect_equal(res$Delta[6], 3)
  expect_equal(res$Delta[7], 2)
  expect_equal(res$Delta[8], 1)
  expect_equal(res$Delta[9], 15.2)
  expect_equal(res$Delta[10], 4)

  # Check result: Heterozygous balance.
  expect_equal(res$Hb[1], 402 / 460)
  expect_equal(res$Hb[2], 423 / 491)
  expect_equal(res$Hb[3], 587 / 632)
  expect_equal(res$Hb[4], 361 / 398)
  expect_equal(res$Hb[5], 359 / 384)
  expect_equal(res$Hb[6], 215 / 225)
  expect_equal(res$Hb[7], 198 / 241)
  expect_equal(res$Hb[8], 312 / 326)
  expect_equal(res$Hb[9], 195 / 206)
  expect_equal(res$Hb[10], 179 / 183)

  # Check result: Mean peak height.
  expect_equal(res$MPH[1], 431)
  expect_equal(res$MPH[2], 457)
  expect_equal(res$MPH[3], 609.5)
  expect_equal(res$MPH[4], 379.5)
  expect_equal(res$MPH[5], 371.5)
  expect_equal(res$MPH[6], 220)
  expect_equal(res$MPH[7], 219.5)
  expect_equal(res$MPH[8], 319)
  expect_equal(res$MPH[9], 200.5)
  expect_equal(res$MPH[10], 181)


  # TEST 04 -------------------------------------------------------------------
  # Test that two equally high maximum peaks works.

  # Analyse dataframe.
  res <- calculate_hb(
    data = setEqual, ref = ref2, hb = 1,
    kit = "SGMplus", ignore_case = TRUE
  )

  # Check result: Heterozygous balance.
  expect_equal(res$Hb[1], 1)
  expect_equal(res$Hb[2], 491 / 423)
  expect_equal(res$Hb[3], 587 / 632)
  expect_equal(res$Hb[4], 1)
  expect_equal(res$Hb[5], 384 / 359)
  expect_equal(res$Hb[6], 1)
  expect_equal(res$Hb[7], 241 / 198)
  expect_equal(res$Hb[8], 312 / 326)
  expect_equal(res$Hb[9], 1)
  expect_equal(res$Hb[10], 179 / 183)

  # Analyse dataframe.
  res <- calculate_hb(
    data = setEqual, ref = ref2, hb = 2,
    kit = "SGMplus", ignore_case = TRUE
  )

  # Check result: Heterozygous balance.
  expect_equal(res$Hb[1], 1)
  expect_equal(res$Hb[2], 423 / 491)
  expect_equal(res$Hb[3], 632 / 587)
  expect_equal(res$Hb[4], 1)
  expect_equal(res$Hb[5], 359 / 384)
  expect_equal(res$Hb[6], 1)
  expect_equal(res$Hb[7], 198 / 241)
  expect_equal(res$Hb[8], 326 / 312)
  expect_equal(res$Hb[9], 1)
  expect_equal(res$Hb[10], 183 / 179)

  # Analyse dataframe.
  res <- calculate_hb(
    data = setEqual, ref = ref2, hb = 3,
    kit = "SGMplus", ignore_case = TRUE
  )

  # Check result: Heterozygous balance.
  expect_equal(res$Hb[1], 1)
  expect_equal(res$Hb[2], 423 / 491)
  expect_equal(res$Hb[3], 587 / 632)
  expect_equal(res$Hb[4], 1)
  expect_equal(res$Hb[5], 359 / 384)
  expect_equal(res$Hb[6], 1)
  expect_equal(res$Hb[7], 198 / 241)
  expect_equal(res$Hb[8], 312 / 326)
  expect_equal(res$Hb[9], 1)
  expect_equal(res$Hb[10], 179 / 183)


  # TEST 05 -------------------------------------------------------------------
  # Test that unfiltered data works.

  # Analyse dataframe.
  res <- calculate_hb(
    data = setUnfiltered, ref = ref2, hb = 1,
    kit = "SGMplus", ignore_case = TRUE
  )

  # Check result: Heterozygous balance.
  expect_equal(res$Hb[1], 402 / 460)
  expect_equal(res$Hb[2], 491 / 423)
  expect_equal(res$Hb[3], 587 / 632)
  expect_equal(res$Hb[4], 361 / 398)
  expect_equal(res$Hb[5], 384 / 359)
  expect_equal(res$Hb[6], 215 / 225)
  expect_equal(res$Hb[7], 241 / 198)
  expect_equal(res$Hb[8], 312 / 326)
  expect_equal(res$Hb[9], 195 / 206)
  expect_equal(res$Hb[10], 179 / 183)

  # Analyse dataframe.
  res <- calculate_hb(
    data = setUnfiltered, ref = ref2, hb = 2,
    kit = "SGMplus", ignore_case = TRUE
  )

  # Check result: Heterozygous balance.
  expect_equal(res$Hb[1], 460 / 402)
  expect_equal(res$Hb[2], 423 / 491)
  expect_equal(res$Hb[3], 632 / 587)
  expect_equal(res$Hb[4], 398 / 361)
  expect_equal(res$Hb[5], 359 / 384)
  expect_equal(res$Hb[6], 225 / 215)
  expect_equal(res$Hb[7], 198 / 241)
  expect_equal(res$Hb[8], 326 / 312)
  expect_equal(res$Hb[9], 206 / 195)
  expect_equal(res$Hb[10], 183 / 179)

  # Analyse dataframe.
  res <- calculate_hb(
    data = setUnfiltered, ref = ref2, hb = 3,
    kit = "SGMplus", ignore_case = TRUE
  )

  # Check result: Heterozygous balance.
  expect_equal(res$Hb[1], 402 / 460)
  expect_equal(res$Hb[2], 423 / 491)
  expect_equal(res$Hb[3], 587 / 632)
  expect_equal(res$Hb[4], 361 / 398)
  expect_equal(res$Hb[5], 359 / 384)
  expect_equal(res$Hb[6], 215 / 225)
  expect_equal(res$Hb[7], 198 / 241)
  expect_equal(res$Hb[8], 312 / 326)
  expect_equal(res$Hb[9], 195 / 206)
  expect_equal(res$Hb[10], 179 / 183)


  # TEST 06 -------------------------------------------------------------------
  # Test that different marker order in ref and data works for hb=1.

  # Analyse dataframe.
  res <- calculate_hb(data = set6, ref = ref61, hb = 1, kit = "Fusion")

  # Check result: Heterozygous balance.
  expect_equal(res$Hb[1], 10166 / 7985)
  expect_equal(res$Hb[2], 9708 / 10860)
  expect_equal(res$Hb[3], 9975 / 7715)
  expect_equal(res$Hb[4], 5653 / 5835)
  expect_equal(res$Hb[5], 6329 / 5730)
  expect_equal(res$Hb[6], 3829 / 6831)
  expect_equal(res$Hb[7], 21648 / 23147)
  expect_equal(res$Hb[8], 10570 / 13931)
  expect_equal(res$Hb[9], 7275 / 10028)
  expect_equal(res$Hb[10], 3774 / 4312)
  expect_equal(res$Hb[11], 2772 / 4196)
  expect_equal(res$Hb[12], 15485 / 15388)
  expect_equal(res$Hb[13], 6422 / 8630)
  expect_equal(res$Hb[14], 8769 / 8860)
  expect_equal(res$Hb[15], 7703 / 6465)
  expect_equal(res$Hb[16], 5132 / 5203)
  expect_equal(res$Hb[17], 5063 / 4745)
  expect_equal(res$Hb[18], 10837 / 13568)
  expect_equal(res$Hb[19], 11850 / 16027)
  expect_equal(res$Hb[20], 8669 / 11523)
  expect_equal(res$Hb[21], 12385 / 7159)
  expect_equal(res$Hb[22], 3341 / 3471)

  # Check result: Mean peak height.
  expect_equal(res$MPH[1], 9075.5)
  expect_equal(res$MPH[2], 10284)
  expect_equal(res$MPH[3], 8845)
  expect_equal(res$MPH[4], 5744)
  expect_equal(res$MPH[5], 6029.5)
  expect_equal(res$MPH[6], 5330)
  expect_equal(res$MPH[7], 22397.5)
  expect_equal(res$MPH[8], 12250.5)
  expect_equal(res$MPH[9], 8651.5)
  expect_equal(res$MPH[10], 4043)
  expect_equal(res$MPH[11], 3484)
  expect_equal(res$MPH[12], 15436.5)
  expect_equal(res$MPH[13], 7526)
  expect_equal(res$MPH[14], 8814.5)
  expect_equal(res$MPH[15], 7084)
  expect_equal(res$MPH[16], 5167.5)
  expect_equal(res$MPH[17], 4904)
  expect_equal(res$MPH[18], 12202.5)
  expect_equal(res$MPH[19], 13938.5)
  expect_equal(res$MPH[20], 10096)
  expect_equal(res$MPH[21], 9772)
  expect_equal(res$MPH[22], 3406)

  # Check result: Allele repeat difference.
  expect_equal(res$Delta[1], 1)
  expect_equal(res$Delta[2], 1)
  expect_equal(res$Delta[3], 2)
  expect_equal(res$Delta[4], 3)
  expect_equal(res$Delta[5], 2)
  expect_equal(res$Delta[6], 1)
  expect_equal(res$Delta[7], 1)
  expect_equal(res$Delta[8], 3)
  expect_equal(res$Delta[9], 3)
  expect_equal(res$Delta[10], 1)
  expect_equal(res$Delta[11], 2)
  expect_equal(res$Delta[12], 1)
  expect_equal(res$Delta[13], 3)
  expect_equal(res$Delta[14], 3)
  expect_equal(res$Delta[15], 2)
  expect_equal(res$Delta[16], 1)
  expect_equal(res$Delta[17], 2)
  expect_equal(res$Delta[18], 3)
  expect_equal(res$Delta[19], 2)
  expect_equal(res$Delta[20], 1)
  expect_equal(res$Delta[21], 2)
  expect_equal(res$Delta[22], 3)

  # TEST 07 -------------------------------------------------------------------
  # Test that different marker order in ref and data works for hb=2.

  # Analyse dataframe.
  res <- calculate_hb(data = set6, ref = ref61, hb = 2, kit = "Fusion")

  # Check result: Heterozygous balance.
  expect_equal(res$Hb[1], 7985 / 10166)
  expect_equal(res$Hb[2], 10860 / 9708)
  expect_equal(res$Hb[3], 7715 / 9975)
  expect_equal(res$Hb[4], 5835 / 5653)
  expect_equal(res$Hb[5], 5730 / 6329)
  expect_equal(res$Hb[6], 6831 / 3829)
  expect_equal(res$Hb[7], 23147 / 21648)
  expect_equal(res$Hb[8], 13931 / 10570)
  expect_equal(res$Hb[9], 10028 / 7275)
  expect_equal(res$Hb[10], 4312 / 3774)
  expect_equal(res$Hb[11], 4196 / 2772)
  expect_equal(res$Hb[12], 15388 / 15485)
  expect_equal(res$Hb[13], 8630 / 6422)
  expect_equal(res$Hb[14], 8860 / 8769)
  expect_equal(res$Hb[15], 6465 / 7703)
  expect_equal(res$Hb[16], 5203 / 5132)
  expect_equal(res$Hb[17], 4745 / 5063)
  expect_equal(res$Hb[18], 13568 / 10837)
  expect_equal(res$Hb[19], 16027 / 11850)
  expect_equal(res$Hb[20], 11523 / 8669)
  expect_equal(res$Hb[21], 7159 / 12385)
  expect_equal(res$Hb[22], 3471 / 3341)

  # Check result: Mean peak height.
  expect_equal(res$MPH[1], 9075.5)
  expect_equal(res$MPH[2], 10284)
  expect_equal(res$MPH[3], 8845)
  expect_equal(res$MPH[4], 5744)
  expect_equal(res$MPH[5], 6029.5)
  expect_equal(res$MPH[6], 5330)
  expect_equal(res$MPH[7], 22397.5)
  expect_equal(res$MPH[8], 12250.5)
  expect_equal(res$MPH[9], 8651.5)
  expect_equal(res$MPH[10], 4043)
  expect_equal(res$MPH[11], 3484)
  expect_equal(res$MPH[12], 15436.5)
  expect_equal(res$MPH[13], 7526)
  expect_equal(res$MPH[14], 8814.5)
  expect_equal(res$MPH[15], 7084)
  expect_equal(res$MPH[16], 5167.5)
  expect_equal(res$MPH[17], 4904)
  expect_equal(res$MPH[18], 12202.5)
  expect_equal(res$MPH[19], 13938.5)
  expect_equal(res$MPH[20], 10096)
  expect_equal(res$MPH[21], 9772)
  expect_equal(res$MPH[22], 3406)

  # Check result: Allele repeat difference.
  expect_equal(res$Delta[1], 1)
  expect_equal(res$Delta[2], 1)
  expect_equal(res$Delta[3], 2)
  expect_equal(res$Delta[4], 3)
  expect_equal(res$Delta[5], 2)
  expect_equal(res$Delta[6], 1)
  expect_equal(res$Delta[7], 1)
  expect_equal(res$Delta[8], 3)
  expect_equal(res$Delta[9], 3)
  expect_equal(res$Delta[10], 1)
  expect_equal(res$Delta[11], 2)
  expect_equal(res$Delta[12], 1)
  expect_equal(res$Delta[13], 3)
  expect_equal(res$Delta[14], 3)
  expect_equal(res$Delta[15], 2)
  expect_equal(res$Delta[16], 1)
  expect_equal(res$Delta[17], 2)
  expect_equal(res$Delta[18], 3)
  expect_equal(res$Delta[19], 2)
  expect_equal(res$Delta[20], 1)
  expect_equal(res$Delta[21], 2)
  expect_equal(res$Delta[22], 3)


  # TEST 08 -------------------------------------------------------------------
  # Test that different marker order in ref and data works for hb=3.

  # Analyse dataframe.
  res <- calculate_hb(data = set6, ref = ref61, hb = 3, kit = "Fusion")

  # Check result: Heterozygous balance.
  expect_equal(res$Hb[1], 7985 / 10166)
  expect_equal(res$Hb[2], 9708 / 10860)
  expect_equal(res$Hb[3], 7715 / 9975)
  expect_equal(res$Hb[4], 5653 / 5835)
  expect_equal(res$Hb[5], 5730 / 6329)
  expect_equal(res$Hb[6], 3829 / 6831)
  expect_equal(res$Hb[7], 21648 / 23147)
  expect_equal(res$Hb[8], 10570 / 13931)
  expect_equal(res$Hb[9], 7275 / 10028)
  expect_equal(res$Hb[10], 3774 / 4312)
  expect_equal(res$Hb[11], 2772 / 4196)
  expect_equal(res$Hb[12], 15388 / 15485)
  expect_equal(res$Hb[13], 6422 / 8630)
  expect_equal(res$Hb[14], 8769 / 8860)
  expect_equal(res$Hb[15], 6465 / 7703)
  expect_equal(res$Hb[16], 5132 / 5203)
  expect_equal(res$Hb[17], 4745 / 5063)
  expect_equal(res$Hb[18], 10837 / 13568)
  expect_equal(res$Hb[19], 11850 / 16027)
  expect_equal(res$Hb[20], 8669 / 11523)
  expect_equal(res$Hb[21], 7159 / 12385)
  expect_equal(res$Hb[22], 3341 / 3471)


  # Check result: Mean peak height.
  expect_equal(res$MPH[1], 9075.5)
  expect_equal(res$MPH[2], 10284)
  expect_equal(res$MPH[3], 8845)
  expect_equal(res$MPH[4], 5744)
  expect_equal(res$MPH[5], 6029.5)
  expect_equal(res$MPH[6], 5330)
  expect_equal(res$MPH[7], 22397.5)
  expect_equal(res$MPH[8], 12250.5)
  expect_equal(res$MPH[9], 8651.5)
  expect_equal(res$MPH[10], 4043)
  expect_equal(res$MPH[11], 3484)
  expect_equal(res$MPH[12], 15436.5)
  expect_equal(res$MPH[13], 7526)
  expect_equal(res$MPH[14], 8814.5)
  expect_equal(res$MPH[15], 7084)
  expect_equal(res$MPH[16], 5167.5)
  expect_equal(res$MPH[17], 4904)
  expect_equal(res$MPH[18], 12202.5)
  expect_equal(res$MPH[19], 13938.5)
  expect_equal(res$MPH[20], 10096)
  expect_equal(res$MPH[21], 9772)
  expect_equal(res$MPH[22], 3406)

  # Check result: Allele repeat difference.
  expect_equal(res$Delta[1], 1)
  expect_equal(res$Delta[2], 1)
  expect_equal(res$Delta[3], 2)
  expect_equal(res$Delta[4], 3)
  expect_equal(res$Delta[5], 2)
  expect_equal(res$Delta[6], 1)
  expect_equal(res$Delta[7], 1)
  expect_equal(res$Delta[8], 3)
  expect_equal(res$Delta[9], 3)
  expect_equal(res$Delta[10], 1)
  expect_equal(res$Delta[11], 2)
  expect_equal(res$Delta[12], 1)
  expect_equal(res$Delta[13], 3)
  expect_equal(res$Delta[14], 3)
  expect_equal(res$Delta[15], 2)
  expect_equal(res$Delta[16], 1)
  expect_equal(res$Delta[17], 2)
  expect_equal(res$Delta[18], 3)
  expect_equal(res$Delta[19], 2)
  expect_equal(res$Delta[20], 1)
  expect_equal(res$Delta[21], 2)
  expect_equal(res$Delta[22], 3)


  # TEST 09 -------------------------------------------------------------------
  # Test that identical marker order in ref and data works for hb=1.

  res <- calculate_hb(data = set6, ref = ref62, hb = 1, kit = "Fusion")

  # Check result: Heterozygous balance.
  expect_equal(res$Hb[1], 10166 / 7985)
  expect_equal(res$Hb[2], 9708 / 10860)
  expect_equal(res$Hb[3], 9975 / 7715)
  expect_equal(res$Hb[4], 5653 / 5835)
  expect_equal(res$Hb[5], 6329 / 5730)
  expect_equal(res$Hb[6], 3829 / 6831)
  expect_equal(res$Hb[7], 21648 / 23147)
  expect_equal(res$Hb[8], 10570 / 13931)
  expect_equal(res$Hb[9], 7275 / 10028)
  expect_equal(res$Hb[10], 3774 / 4312)
  expect_equal(res$Hb[11], 2772 / 4196)
  expect_equal(res$Hb[12], 15485 / 15388)
  expect_equal(res$Hb[13], 6422 / 8630)
  expect_equal(res$Hb[14], 8769 / 8860)
  expect_equal(res$Hb[15], 7703 / 6465)
  expect_equal(res$Hb[16], 5132 / 5203)
  expect_equal(res$Hb[17], 5063 / 4745)
  expect_equal(res$Hb[18], 10837 / 13568)
  expect_equal(res$Hb[19], 11850 / 16027)
  expect_equal(res$Hb[20], 8669 / 11523)
  expect_equal(res$Hb[21], 12385 / 7159)
  expect_equal(res$Hb[22], 3341 / 3471)

  # Check result: Mean peak height.
  expect_equal(res$MPH[1], 9075.5)
  expect_equal(res$MPH[2], 10284)
  expect_equal(res$MPH[3], 8845)
  expect_equal(res$MPH[4], 5744)
  expect_equal(res$MPH[5], 6029.5)
  expect_equal(res$MPH[6], 5330)
  expect_equal(res$MPH[7], 22397.5)
  expect_equal(res$MPH[8], 12250.5)
  expect_equal(res$MPH[9], 8651.5)
  expect_equal(res$MPH[10], 4043)
  expect_equal(res$MPH[11], 3484)
  expect_equal(res$MPH[12], 15436.5)
  expect_equal(res$MPH[13], 7526)
  expect_equal(res$MPH[14], 8814.5)
  expect_equal(res$MPH[15], 7084)
  expect_equal(res$MPH[16], 5167.5)
  expect_equal(res$MPH[17], 4904)
  expect_equal(res$MPH[18], 12202.5)
  expect_equal(res$MPH[19], 13938.5)
  expect_equal(res$MPH[20], 10096)
  expect_equal(res$MPH[21], 9772)
  expect_equal(res$MPH[22], 3406)

  # Check result: Allele repeat difference.
  expect_equal(res$Delta[1], 1)
  expect_equal(res$Delta[2], 1)
  expect_equal(res$Delta[3], 2)
  expect_equal(res$Delta[4], 3)
  expect_equal(res$Delta[5], 2)
  expect_equal(res$Delta[6], 1)
  expect_equal(res$Delta[7], 1)
  expect_equal(res$Delta[8], 3)
  expect_equal(res$Delta[9], 3)
  expect_equal(res$Delta[10], 1)
  expect_equal(res$Delta[11], 2)
  expect_equal(res$Delta[12], 1)
  expect_equal(res$Delta[13], 3)
  expect_equal(res$Delta[14], 3)
  expect_equal(res$Delta[15], 2)
  expect_equal(res$Delta[16], 1)
  expect_equal(res$Delta[17], 2)
  expect_equal(res$Delta[18], 3)
  expect_equal(res$Delta[19], 2)
  expect_equal(res$Delta[20], 1)
  expect_equal(res$Delta[21], 2)
  expect_equal(res$Delta[22], 3)


  # TEST 10 -------------------------------------------------------------------
  # Test that identical marker order in ref and data works for hb=2.

  # Analyse dataframe.
  res <- calculate_hb(data = set6, ref = ref62, hb = 2, kit = "Fusion")

  # Check result: Heterozygous balance.
  expect_equal(res$Hb[1], 7985 / 10166)
  expect_equal(res$Hb[2], 10860 / 9708)
  expect_equal(res$Hb[3], 7715 / 9975)
  expect_equal(res$Hb[4], 5835 / 5653)
  expect_equal(res$Hb[5], 5730 / 6329)
  expect_equal(res$Hb[6], 6831 / 3829)
  expect_equal(res$Hb[7], 23147 / 21648)
  expect_equal(res$Hb[8], 13931 / 10570)
  expect_equal(res$Hb[9], 10028 / 7275)
  expect_equal(res$Hb[10], 4312 / 3774)
  expect_equal(res$Hb[11], 4196 / 2772)
  expect_equal(res$Hb[12], 15388 / 15485)
  expect_equal(res$Hb[13], 8630 / 6422)
  expect_equal(res$Hb[14], 8860 / 8769)
  expect_equal(res$Hb[15], 6465 / 7703)
  expect_equal(res$Hb[16], 5203 / 5132)
  expect_equal(res$Hb[17], 4745 / 5063)
  expect_equal(res$Hb[18], 13568 / 10837)
  expect_equal(res$Hb[19], 16027 / 11850)
  expect_equal(res$Hb[20], 11523 / 8669)
  expect_equal(res$Hb[21], 7159 / 12385)
  expect_equal(res$Hb[22], 3471 / 3341)

  # Check result: Mean peak height.
  expect_equal(res$MPH[1], 9075.5)
  expect_equal(res$MPH[2], 10284)
  expect_equal(res$MPH[3], 8845)
  expect_equal(res$MPH[4], 5744)
  expect_equal(res$MPH[5], 6029.5)
  expect_equal(res$MPH[6], 5330)
  expect_equal(res$MPH[7], 22397.5)
  expect_equal(res$MPH[8], 12250.5)
  expect_equal(res$MPH[9], 8651.5)
  expect_equal(res$MPH[10], 4043)
  expect_equal(res$MPH[11], 3484)
  expect_equal(res$MPH[12], 15436.5)
  expect_equal(res$MPH[13], 7526)
  expect_equal(res$MPH[14], 8814.5)
  expect_equal(res$MPH[15], 7084)
  expect_equal(res$MPH[16], 5167.5)
  expect_equal(res$MPH[17], 4904)
  expect_equal(res$MPH[18], 12202.5)
  expect_equal(res$MPH[19], 13938.5)
  expect_equal(res$MPH[20], 10096)
  expect_equal(res$MPH[21], 9772)
  expect_equal(res$MPH[22], 3406)

  # Check result: Allele repeat difference.
  expect_equal(res$Delta[1], 1)
  expect_equal(res$Delta[2], 1)
  expect_equal(res$Delta[3], 2)
  expect_equal(res$Delta[4], 3)
  expect_equal(res$Delta[5], 2)
  expect_equal(res$Delta[6], 1)
  expect_equal(res$Delta[7], 1)
  expect_equal(res$Delta[8], 3)
  expect_equal(res$Delta[9], 3)
  expect_equal(res$Delta[10], 1)
  expect_equal(res$Delta[11], 2)
  expect_equal(res$Delta[12], 1)
  expect_equal(res$Delta[13], 3)
  expect_equal(res$Delta[14], 3)
  expect_equal(res$Delta[15], 2)
  expect_equal(res$Delta[16], 1)
  expect_equal(res$Delta[17], 2)
  expect_equal(res$Delta[18], 3)
  expect_equal(res$Delta[19], 2)
  expect_equal(res$Delta[20], 1)
  expect_equal(res$Delta[21], 2)
  expect_equal(res$Delta[22], 3)


  # TEST 11 -------------------------------------------------------------------
  # Test that identical marker order in ref and data works for hb=3.

  # Analyse dataframe.
  res <- calculate_hb(data = set6, ref = ref62, hb = 3, kit = "Fusion")

  # Check result: Heterozygous balance.
  expect_equal(res$Hb[1], 7985 / 10166)
  expect_equal(res$Hb[2], 9708 / 10860)
  expect_equal(res$Hb[3], 7715 / 9975)
  expect_equal(res$Hb[4], 5653 / 5835)
  expect_equal(res$Hb[5], 5730 / 6329)
  expect_equal(res$Hb[6], 3829 / 6831)
  expect_equal(res$Hb[7], 21648 / 23147)
  expect_equal(res$Hb[8], 10570 / 13931)
  expect_equal(res$Hb[9], 7275 / 10028)
  expect_equal(res$Hb[10], 3774 / 4312)
  expect_equal(res$Hb[11], 2772 / 4196)
  expect_equal(res$Hb[12], 15388 / 15485)
  expect_equal(res$Hb[13], 6422 / 8630)
  expect_equal(res$Hb[14], 8769 / 8860)
  expect_equal(res$Hb[15], 6465 / 7703)
  expect_equal(res$Hb[16], 5132 / 5203)
  expect_equal(res$Hb[17], 4745 / 5063)
  expect_equal(res$Hb[18], 10837 / 13568)
  expect_equal(res$Hb[19], 11850 / 16027)
  expect_equal(res$Hb[20], 8669 / 11523)
  expect_equal(res$Hb[21], 7159 / 12385)
  expect_equal(res$Hb[22], 3341 / 3471)

  # Check result: Mean peak height.
  expect_equal(res$MPH[1], 9075.5)
  expect_equal(res$MPH[2], 10284)
  expect_equal(res$MPH[3], 8845)
  expect_equal(res$MPH[4], 5744)
  expect_equal(res$MPH[5], 6029.5)
  expect_equal(res$MPH[6], 5330)
  expect_equal(res$MPH[7], 22397.5)
  expect_equal(res$MPH[8], 12250.5)
  expect_equal(res$MPH[9], 8651.5)
  expect_equal(res$MPH[10], 4043)
  expect_equal(res$MPH[11], 3484)
  expect_equal(res$MPH[12], 15436.5)
  expect_equal(res$MPH[13], 7526)
  expect_equal(res$MPH[14], 8814.5)
  expect_equal(res$MPH[15], 7084)
  expect_equal(res$MPH[16], 5167.5)
  expect_equal(res$MPH[17], 4904)
  expect_equal(res$MPH[18], 12202.5)
  expect_equal(res$MPH[19], 13938.5)
  expect_equal(res$MPH[20], 10096)
  expect_equal(res$MPH[21], 9772)
  expect_equal(res$MPH[22], 3406)

  # Check result: Allele repeat difference.
  expect_equal(res$Delta[1], 1)
  expect_equal(res$Delta[2], 1)
  expect_equal(res$Delta[3], 2)
  expect_equal(res$Delta[4], 3)
  expect_equal(res$Delta[5], 2)
  expect_equal(res$Delta[6], 1)
  expect_equal(res$Delta[7], 1)
  expect_equal(res$Delta[8], 3)
  expect_equal(res$Delta[9], 3)
  expect_equal(res$Delta[10], 1)
  expect_equal(res$Delta[11], 2)
  expect_equal(res$Delta[12], 1)
  expect_equal(res$Delta[13], 3)
  expect_equal(res$Delta[14], 3)
  expect_equal(res$Delta[15], 2)
  expect_equal(res$Delta[16], 1)
  expect_equal(res$Delta[17], 2)
  expect_equal(res$Delta[18], 3)
  expect_equal(res$Delta[19], 2)
  expect_equal(res$Delta[20], 1)
  expect_equal(res$Delta[21], 2)
  expect_equal(res$Delta[22], 3)
})
