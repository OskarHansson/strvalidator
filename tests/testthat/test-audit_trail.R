test_that("audit trails preserve names and settings through legacy calls", {
  peaks <- data.frame(Marker = "TH01", Allele = "9.3", Sample.Name = "sample_detail")
  kit_sizes <- data.frame(Marker = "TH01", Allele = "9.3", Size = 155.25)
  attr(peaks, "audit trail") <- "Previous audit entry."

  expect_warning(
    result <- addSize(data = peaks, kit = kit_sizes, ignore.case = TRUE),
    class = "deprecatedWarning"
  )
  trail <- attr(result, "audit trail", exact = TRUE)

  expect_match(trail, "Previous audit entry.", fixed = TRUE)
  expect_match(trail, "add_size(data = peaks, kit = kit_sizes, ignore_case = TRUE)",
               fixed = TRUE)
  expect_match(trail, "arguments=function", fixed = TRUE)
  expect_false(grepl("sample_detail", trail, fixed = TRUE))
  expect_equal(result$Size, 155.25)
})

test_that("evaluated data and function bodies are represented by summaries", {
  peaks <- data.frame(Sample.Name = rep("sample_detail", 100))
  log_result <- function(data, config = list(), sample_ids = NULL, threshold = 0) {
    function_body_detail <- TRUE
    audit_trail(data, match.call(), key = "input", value = list(data))
  }
  threshold <- structure(50, source_data = data.frame(Sample = "private_attribute_value"))
  result <- do.call(log_result, list(peaks, list(peaks, peaks), c("sample_a", "sample_b"), threshold))
  trail <- attr(result, "audit trail", exact = TRUE)

  expect_match(trail, '<data.frame [100 x 1]>', fixed = TRUE)
  expect_match(trail, '<list [2]>', fixed = TRUE)
  expect_match(trail, '<character [2]>', fixed = TRUE)
  expect_false(grepl("sample_detail|function_body_detail|sample_a|sample_b", trail))
  expect_match(trail, "threshold = 50", fixed = TRUE)
  expect_false(grepl("private_attribute_value", trail, fixed = TRUE))
  expect_lt(nchar(trail), 1000)
})

test_that("audit logging keeps caller expressions, labels and metadata options", {
  result <- audit_trail(
    data.frame(),
    f_call = quote(stats::lm(y ~ x, data = stop("do not evaluate"))),
    label = "regression", key = "data", value = "selected_table",
    r_version = FALSE, timestamp = FALSE
  )
  trail <- attr(result, "audit trail", exact = TRUE)
  expect_match(trail, "regression, call=stats::lm", fixed = TRUE)
  expect_match(trail, "regression, arguments=function", fixed = TRUE)
  expect_match(trail, "regression, data=selected_table", fixed = TRUE)
  expect_false(grepl("R version", trail, fixed = TRUE))
  expect_null(attr(result, "timestamp", exact = TRUE))
  expect_null(attr(audit_trail(result, remove = TRUE), "audit trail", exact = TRUE))

  expect_warning(
    legacy <- auditTrail(data.frame(), label = "legacy", rversion = FALSE),
    class = "deprecatedWarning"
  )
  expect_false(grepl("R version", attr(legacy, "audit trail"), fixed = TRUE))
})

test_that("named metadata uses the same audit text as legacy arguments", {
  input <- structure(data.frame(), "audit trail" = "Earlier entry.")
  settings <- list(data = "peaks", markers = c("TH01", "FGA"), ref = NULL,
                   kit = data.frame(Size = 155.25))
  legacy <- audit_trail(input, NULL, names(settings), settings, "review",
                        FALSE, TRUE, FALSE, NULL, FALSE, TRUE)
  result <- audit_trail(input, label = "review", r_version = FALSE, metadata = settings)
  mixed <- audit_trail(input, key = "data", value = "peaks", label = "review",
                       r_version = FALSE, metadata = settings[-1L])
  empty <- audit_trail(input, label = "review", r_version = FALSE, metadata = list())

  audit_text <- function(object) {
    trail <- attr(object, "audit trail", exact = TRUE)
    sub("^[^,]+, ", "", strsplit(trail, "\n", fixed = TRUE)[[1L]])
  }

  expect_identical(audit_text(result), audit_text(legacy))
  expect_identical(audit_text(result), audit_text(mixed))
  expect_identical(audit_text(result), c(
    "Earlier entry.", "review, data=peaks", "review, markers=TH01,FGA",
    "review, ref=", "review, kit=<data.frame [1 x 1]>"
  ))
  expect_identical(audit_text(empty), "Earlier entry.")
})

test_that("named metadata requires a list with a name for each entry", {
  for (invalid in list(c(data = "peaks"), data.frame(data = "peaks"),
                       list("peaks"), list(data = "peaks", TRUE),
                       setNames(list("peaks"), NA_character_))) {
    expect_error(audit_trail(data.frame(), metadata = invalid),
                 "must be a list with a nonempty name for each entry", fixed = TRUE)
  }
})

test_that("analytical threshold tables keep their history after conversion", {
  peaks <- data.frame(
    Dye.Sample.Peak = rep("B", 3),
    Sample.File.Name = rep("private_sample_name", 3),
    Marker = rep("TH01", 3), Allele = as.character(8:10),
    Height = c(10, 20, 30), Data.Point = 100:102,
    Dye = "B", Masked = FALSE, ILS = FALSE
  )
  attr(peaks, "audit trail") <- "Previous audit entry."

  result <- suppressMessages(calculate_at(peaks))
  expect_length(result, 3)
  for (table in result) {
    trail <- attr(table, "audit trail", exact = TRUE)
    expect_match(trail, "Previous audit entry.", fixed = TRUE)
    expect_match(trail, "calculate_at(data = peaks)", fixed = TRUE)
    expect_false(grepl("private_sample_name", trail, fixed = TRUE))
  }
})

test_that("both sizing precision tables contain input provenance", {
  peaks <- data.frame(
    Run.Name = "Injection1", Cap = 1:2, Sample.Type = "Sample",
    Marker = "TH01", Allele = "9.3", Size = c(155.20, 155.30)
  )
  kit_sizes <- data.frame(Marker = "TH01", Allele = "9.3", Size = 155.25)
  result <- calculate_precision(peaks, kit_sizes, plate_id = "Plate1")

  for (table in result) {
    trail <- attr(table, "audit trail", exact = TRUE)
    expect_match(trail, 'calculate_precision(data = peaks, kit_sizes = kit_sizes, plate_id = "Plate1")',
                 fixed = TRUE)
    expect_false(grepl("Injection1", trail, fixed = TRUE))
  }
})
