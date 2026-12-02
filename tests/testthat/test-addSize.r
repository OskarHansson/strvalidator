test_that("add_size uses SGMPlus bins and preserves the order of resolved rows", {
  data(set2)
  kit <- get_kit("SGMPlus", what = "Size")
  expected <- c(
    126, 138, 169, 258, 266, 305, 107, 113, 144, 211, NA, 301,
    130, 173, 189, 247, 126, 138, 169, 258, 266, 305, 107, 113,
    144, 211, NA, 301, 130, 173, 189, NA
  )

  for (rows in list(seq_len(nrow(set2)), c(7:8, 1:6, 9:16))) {
    input <- set2[rows, ]
    sizes <- expected[rows]
    resolved <- !is.na(sizes)
    result <- suppressMessages(add_size(input, kit))

    expect_s3_class(result, "data.frame")
    expect_named(result, c(names(input), "Size"))
    expect_identical(lapply(result[names(input)], identity),
                     lapply(input[resolved, ], identity))
    expect_equal(result$Size, sizes[resolved])
  }
})

test_that("add_size preserves known ESX17 kit sizes", {
  data(ref4)
  input <- ref4[ref4$Sample.Name == "A2", ]
  kit <- get_kit("ESX17", what = "Size")
  result <- add_size(input, kit)

  expect_equal(result$Size, c(
    81.79, 81.79, 122.88, 126.97, 168.62, 168.62, 215.03, 219.03,
    311.67, 315.56, 101.28, 105.42, 146.92, 159.18, 227.63, 247.60,
    289.13, 301.08, 90.14, 105.15, 153.06, 161.12, 215.57, 227.59,
    291.31, 306.69, 103.29, 112.67, 152.82, 169.06, 218.83, 226.77,
    321.53, 368.23
  ), tolerance = 1e-5)
})

test_that("add_size interpolates, extrapolates and uses offset and repeat when needed", {
  kit <- data.frame(
    Marker = c("M1", "M1", "M2"), Allele = c("10", "14", "X"),
    Size = c(100, 116, 75), Offset = c(60, 60, 50), Repeat = c(4, 4, 5)
  )
  input <- data.frame(
    Marker = rep(c("M1", "M2"), each = 4),
    Allele = c("10", "12", "15", "9", "X", "6", "OL", NA_character_)
  )

  result <- suppressMessages(add_size(input, kit))
  expect_identical(result$Allele, input$Allele[1:6])
  expect_equal(result$Size, c(100, 108, 120, 96, 75, 80))
})

test_that("add_size interprets a microvariant suffix as a base-pair count", {
  kit <- data.frame(
    Marker = c("M1", "M1", "M2"), Allele = c("10", "11", "X"),
    Size = c(100, 104, 75), Repeat = 4, Offset = 60
  )
  data <- data.frame(Marker = c(rep("M1", 4), "M2"),
    Allele = c("9.3", "10.3", "11.1", "10", "6.2"))
  expect_equal(suppressMessages(add_size(data, kit))$Size, c(99, 103, 105, 100, 86))
  legacy <- suppressWarnings(suppressMessages(addSize(data, kit, FALSE, FALSE, FALSE)))
  expect_equal(legacy$Size, c(99, 103, 105, 100, 86))
})
