test_that("pull-up analysis excludes same-dye peaks and filters each ratio", {
  peaks <- data.frame(
    Sample.Name = "control", Marker = "TH01",
    Allele = c("8", "9", "10", "11", "12", "13"),
    Height = c(1000, 800, 100, 1200, 110, 120),
    Dye = c("G", "G", "B", "Y", "G", "R"),
    Size = c(170, 174, 171, 172, 173, 180),
    Data.Point = c(100, 200, 101, 102, 102, 120)
  )
  ref <- peaks[1:2, c("Sample.Name", "Marker", "Allele")]
  result <- calculate_pullup(peaks, ref, discard = TRUE, limit = 0)
  expect_identical(result$P.Allele, c("10", "11"))
  expect_equal(result$Ratio, c(0.1, 1.2))
  expect_equal(result$Delta, c(1, 2))

  limited <- calculate_pullup(peaks, ref, discard = TRUE)
  expect_identical(limited$P.Allele, "10")
  with_unmatched <- calculate_pullup(peaks, ref)
  expect_equal(with_unmatched$Ratio, c(0.1, NA_real_))
})

test_that("spike detection counts the distinct dyes within each peak's tolerance", {
  peaks <- data.frame(
    Sample.Name = "control", File.Name = c(rep("first", 5), "second"),
    Marker = "TH01", Allele = as.character(7:12),
    Dye = c("B", "G", "Y", "B", "Y", "R"),
    Size = c(99, 100, 101, 150, NA, 100)
  )
  result <- calculate_spike(peaks, kit = "ESX17", tolerance = 1, threshold = 3)
  expect_identical(result$Allele, "8")
  expect_equal(result$Peaks, 3)
  expect_equal(result$Dyes, 3)
  expect_identical(result$Dist, "1,2,3")

  # Blank sizes, other injection files and unrelated peaks remain in the data.
  expect_identical(remove_spike(peaks, result)$Allele, c("7", "9", "10", "11", "12"))
  expect_identical(remove_spike(peaks, result, invert = TRUE)$Allele, "8")

  one_injection <- peaks[1:3, setdiff(names(peaks), "File.Name")]
  one_injection$Size <- c(100, 100.1, 100.2)
  quick <- calculate_spike(one_injection, kit = "ESX17", tolerance = 1, threshold = 3, quick = TRUE)
  expect_identical(quick$Allele, c("7", "8", "9"))
  expect_equal(quick$Dyes, rep(3, 3))
  expect_equal(nrow(remove_spike(one_injection, quick)), 0L)
})

test_that("artefact removal preserves other loci and incomplete peak rows", {
  peaks <- data.frame(Marker = c("TH01", "TH01", "vWA", NA, "TH01"),
    Allele = c("9", "10", "9", "9", NA), Height = 100:104
  )
  artefacts <- data.frame(Marker = c("TH01", "TH01", "vWA"),
    Allele = c("9", "10", "9"), Allele.Proportion = c(0.6, NA, 0.4)
  )
  result <- remove_artefact(peaks, artefact = artefacts, threshold = 0.5)
  expect_identical(result$Height, 101:104)
  result <- remove_artefact(peaks, marker = "TH01", allele = "9", na_rm = TRUE)
  expect_identical(result$Height, 101:103)
})
