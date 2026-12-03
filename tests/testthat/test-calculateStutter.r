benchmark <- read.csv(test_path("fixtures", "stutter-benchmark.csv"),
  colClasses = c(Allele = "character", Stutter = "character")
)
data("set4", "ref4", envir = environment())
example_sample <- subset(set4, Sample.Name == "03-A2.1")
stutter_sample <- transform(example_sample, Height = as.numeric(Height))

expect_stutter_benchmark <- function(result, case) {
  expected <- benchmark[benchmark$Case == case, -1L]
  actual <- result[names(expected)]
  actual$Ratio <- round(actual$Ratio, 4)

  key <- c("Sample.Name", "Marker", "Allele", "Stutter")
  sort_peaks <- function(table) {
    table <- table[do.call(order, table[key]), ]
    rownames(table) <- NULL
    table
  }
  expect_equal(sort_peaks(actual), sort_peaks(expected))
}

test_that("stutter calculation warns before coercing character peak heights", {
  expect_warning(
    result <- calculate_stutter(example_sample, ref4),
    "'Height' must be numeric. Coercing to numeric.", fixed = TRUE
  )
  expect_s3_class(result, "data.frame")
  expect_named(result, c("Sample.Name", "Marker", "Allele", "HeightA",
    "Stutter", "HeightS", "Ratio", "Type"))
})

for (back in 0:3) {
  for (forward in 0:3) {
    if (back == 0L && forward == 0L) next
    test_that(sprintf("calculates %d backward and %d forward stutters", back, forward), {
      result <- calculate_stutter(stutter_sample, ref4, back = back, forward = forward)
      expect_stutter_benchmark(result, sprintf("back-%d-forward-%d", back, forward))
    })
  }
}

test_that("stutter interference allows overlapping stutters", {
  result <- calculate_stutter(stutter_sample, ref4, interference = 1)
  expect_stutter_benchmark(result, "stutter-interference")
})

test_that("allele interference allows overlapping alleles", {
  result <- calculate_stutter(stutter_sample, ref4, interference = 2)
  expect_stutter_benchmark(result, "allele-interference")
})

test_that("selected stutter offsets can be relabelled", {
  result <- calculate_stutter(stutter_sample, ref4,
    replace_val = c(-1.8, -0.8), by_val = c(-1.2, -0.2)
  )
  expect_stutter_benchmark(result, "replace-offsets")
})

test_that("a single reference entry per homozygote preserves stutter results", {
  single_entry_ref <- ref4[-c(2L, 6L), ]
  result <- calculate_stutter(stutter_sample, single_entry_ref)
  expect_stutter_benchmark(result, "back-2-forward-1")
})

test_that("a reference sample absent from the data does not affect other samples", {
  data_without_sample <- subset(set4, Sample.Name != "07-A2.5")
  data_without_sample$Height <- as.numeric(data_without_sample$Height)
  result <- calculate_stutter(data_without_sample, ref4)
  expect_false("07-A2.5" %in% result$Sample.Name)
  expect_stutter_benchmark(subset(result, Sample.Name == "03-A2.1"), "back-2-forward-1")
})
