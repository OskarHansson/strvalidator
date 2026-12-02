test_that("single-file import preserves allele labels and parses default missing values", {
  path <- tempfile(fileext = ".txt")
  writeLines(c(
    "Sample.Name\tAllele\tHeight",
    "sample#1\t9.3\t120",
    "sample2\tNA\t",
    "sample3\t9.0\tNA"
  ), path)

  peaks <- import(folder = FALSE, import_file = path, time_stamp = FALSE)

  expect_identical(peaks$Allele, c("9.3", NA_character_, "9.0"))
  expect_identical(peaks$Sample.Name, c("sample#1", "sample2", "sample3"))
  expect_identical(peaks$Height, c(120, NA_real_, NA_real_))
  expect_identical(peaks$File.Name, rep(basename(path), 3))
})

test_that("empty imports keep their columns with the default metadata", {
  path <- tempfile(fileext = ".txt")
  header <- "Sample.Name\tAllele\tHeight"
  writeLines(header, path)
  empty <- import(folder = FALSE, import_file = path)
  expect_equal(nrow(empty), 0L)
  expect_named(empty, c("Sample.Name", "Allele", "Height", "File.Name", "File.Time"))

  writeLines(c(header, "sample1\t9.3\t120"), path)
  trimmed <- import(folder = FALSE, import_file = path, auto_trim = TRUE,
    trim_samples = "sample1", trim_invert = TRUE)
  expect_equal(nrow(trimmed), 0L)
  expect_named(trimmed, names(empty))
})

test_that("public data-preparation functions accept their old dotted arguments", {
  path <- tempfile(fileext = ".txt")
  writeLines(c("Sample.Name\tAllele", "example\tmissing"), path)
  peaks <- import(folder = FALSE, import.file = path, time.stamp = FALSE, na.strings = "missing")
  expect_identical(peaks$Allele, NA_character_)
  expect_false("File.Time" %in% names(peaks))
  expect_error(import(import_file = path, import.file = path), "more than once")
  selected <- trim(data.frame(Sample.Name = c("A", "B")), samples = "A", invert.s = TRUE)
  expect_identical(selected$Sample.Name, "B")
  wide <- data.frame(Sample.Name = c("A", "B"), Allele.1 = c("9", NA_character_))
  expect_identical(slim(wide, fix = "Sample.Name", stack = "Allele", keep.na = FALSE)$Sample.Name, "A")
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
