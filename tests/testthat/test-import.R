test_that("single-file import preserves allele labels and parses default missing values", {
  path <- tempfile(fileext = ".txt")
  writeLines(c(
    "Sample.Name\tAllele\tHeight",
    "sample1\t9.3\t120",
    "sample2\tNA\t",
    "sample3\t9.0\tNA"
  ), path)

  peaks <- import(folder = FALSE, import_file = path, time_stamp = FALSE)

  expect_identical(peaks$Allele, c("9.3", NA_character_, "9.0"))
  expect_identical(peaks$Height, c(120, NA_real_, NA_real_))
  expect_identical(peaks$File.Name, rep(basename(path), 3))
})

test_that("folder import applies custom missing-value strings to every file", {
  folder <- tempfile()
  dir.create(folder)
  writeLines(c("Sample.Name,Allele,Height", "sample1,missing,120"),
             file.path(folder, "a.csv"))
  writeLines(c("Sample.Name,Allele,Height", "sample2,13,missing"),
             file.path(folder, "b.csv"))

  peaks <- import(folder_name = folder, extension = "csv", separator = ",",
                  na_strings = "missing", time_stamp = FALSE)

  expect_identical(peaks$Allele, c(NA_character_, "13"))
  expect_identical(peaks$Height, c(120, NA_real_))
  expect_identical(peaks$File.Name, c("a.csv", "b.csv"))
})
