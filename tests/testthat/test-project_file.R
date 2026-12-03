test_that("projects round-trip typed forensic data and metadata", {
  data <- data.frame(
    Allele = c("001", "10.3", "NA", NA, "", "\\u0000"),
    Height = c(100L, 200L, NA_integer_, 0L, -1L, 4L),
    Size = c(pi, .Machine$double.xmin, NA, NaN, Inf, -Inf),
    Keep = c(TRUE, FALSE, NA, TRUE, FALSE, NA),
    Dye = ordered(c("blue", "red", NA, "red", "blue", NA), c("red", "blue")),
    Run = as.Date("2026-01-01") + c(0:4, NA),
    Time = as.POSIXct("2026-01-01", tz = "UTC") + c(0:4, NA),
    row.names = paste0("sample", 1:6)
  )
  attr(data, "audit trail") <- "Imported test data."
  attr(data, "timestamp") <- "2026-01-01 00:00:00"
  attr(data, "kit") <- 12
  sized <- data.frame(Marker = "TH01", Allele = "9.3", Size = 155.5)
  attr(sized, "kit") <- data.frame(Marker = "TH01", Allele = "9.3", Size = 155.5)
  workspace <- list2env(list(
    samples = data, empty = data[FALSE, ],
    zero_columns = data[, FALSE], integer_rows = data.frame(x = 1:2)[2L, , drop = FALSE],
    sized = sized, .strvalidator_project_path = "local-only"
  ))
  description <- "Forensic validation\nCaf\u00e9 and \"quoted\" metadata."
  path <- tempfile(fileext = project_extension)

  expect_true(write_workspace_project(path, workspace, description, confirm_skip = stop))
  result <- read_workspace_project(path, confirm_legacy = stop)

  expect_identical(read_project_description(path), description)
  expect_identical(result$description, description)
  expect_named(result$objects, c("empty", "integer_rows", "samples", "sized", "zero_columns"))
  expect_identical(result$objects$samples, data)
  expect_identical(result$objects$empty, workspace$empty)
  expect_identical(result$objects$zero_columns, workspace$zero_columns)
  expect_identical(result$objects$integer_rows, workspace$integer_rows)
  expect_identical(result$objects$sized, sized)
})

test_that("legacy files are read only after confirmation and stay intact during conversion", {
  path <- tempfile(fileext = ".RData")
  samples <- data.frame(Allele = "001")
  .strvalidator_project_description <- "Legacy description"
  .strvalidator_project_path <- "legacy-local-path"
  save(samples, .strvalidator_project_description, .strvalidator_project_path, file = path)
  original_md5 <- tools::md5sum(path)

  missing_path <- paste0(path, ".rda")
  expect_null(read_project_description(path))
  expect_null(read_project_description(missing_path))
  expect_null(read_workspace_project(missing_path))
  project <- read_workspace_project(path, confirm_legacy = function(selected) {
    expect_identical(selected, path)
    TRUE
  })
  expect_identical(project$objects, list(samples = samples))
  expect_identical(project$description, "Legacy description")

  workspace <- list2env(project$objects, parent = emptyenv())
  converted <- tempfile(fileext = project_extension)
  expect_true(write_workspace_project(converted, workspace, project$description, stop))
  expect_identical(read_workspace_project(converted), project)
  expect_identical(tools::md5sum(path), original_md5)
})

test_that("invalid projects fail before the workspace is modified", {
  path <- tempfile(fileext = project_extension)
  workspace <- list2env(list(samples = data.frame(Allele = "001")))
  writeLines('{"format":"strvalidator","version":2,"description":"","tables":[]}', path)
  expect_error(import_workspace_project(path, workspace, FALSE, stop, stop), "version")

  writeLines('{"format":"strvalidator","version":1,"description":"","tables":[{}]}', path)
  expect_error(import_workspace_project(path, workspace, TRUE, stop, stop), "table")

  writeLines('{"format":"strvalidator","version":1,"description":"\\u0000","tables":[]}', path)
  expect_error(read_project_description(path), "text")
  writeLines(paste0(strrep("[", 9), strrep("]", 9)), path)
  expect_error(read_workspace_project(path, confirm_legacy = stop), "nesting")

  expect_identical(as.list(workspace), list(samples = data.frame(Allele = "001")))
})

test_that("merge requires confirmation for collisions and Open keeps local preferences", {
  current <- list2env(list(
    samples = data.frame(Allele = "001"), other = data.frame(x = 1L),
    .strvalidator_setting = TRUE
  ))
  replacement <- list2env(list(samples = data.frame(Allele = "002")))
  path <- tempfile(fileext = project_extension)
  expect_true(write_workspace_project(path, replacement, "Incoming description", stop))

  expect_null(import_workspace_project(path, current, TRUE, stop, function(names) {
    expect_identical(names, "samples")
    FALSE
  }))
  expect_identical(current$samples$Allele, "001")

  opened <- import_workspace_project(path, current, FALSE, stop, stop)
  expect_identical(opened$workspace$samples$Allele, "002")
  expect_null(opened$workspace$other)
  expect_identical(opened$workspace$.strvalidator_setting, TRUE)
  expect_identical(current$samples$Allele, "001")

  added <- import_workspace_project(path, current, TRUE, stop, function(names) TRUE)
  expect_identical(added$workspace, current)
  expect_identical(added$workspace$samples$Allele, "002")
  expect_identical(added$workspace$other, data.frame(x = 1L))
  current$dialog_result <- data.frame(Height = 100)
  expect_identical(added$workspace$dialog_result, current$dialog_result)
})

test_that("adding to protected workspace bindings leaves the workspace intact", {
  current <- list2env(list(samples = data.frame(Allele = "001")))
  lockBinding("samples", current)
  incoming <- list2env(list(additional = data.frame(x = 1L), samples = data.frame(Allele = "002")))
  path <- tempfile(fileext = project_extension)
  expect_true(write_workspace_project(path, incoming, "", stop))
  expect_error(import_workspace_project(path, current, TRUE, stop, function(names) TRUE), "protected")
  expect_null(current$additional)
  expect_identical(current$samples$Allele, "001")
})

test_that("opening a project can be cancelled before replacing a populated workspace", {
  current <- list2env(list(unsaved = data.frame(Height = 100), .strvalidator_setting = TRUE))
  path <- tempfile(fileext = project_extension)
  expect_true(write_workspace_project(path, list2env(list(imported = data.frame(Height = 200))), "", stop))
  expect_null(import_workspace_project(path, current, FALSE, stop, stop, function(objects) {
    expect_identical(objects, "unsaved")
    FALSE
  }))
  expect_equal(current$unsaved$Height, 100)
  expect_null(current$imported)
  opened <- import_workspace_project(path, current, FALSE, stop, stop, function(objects) TRUE)
  expect_equal(opened$workspace$imported$Height, 200)
  expect_identical(opened$workspace$.strvalidator_setting, TRUE)
  expect_null(opened$workspace$unsaved)
})

test_that("Save preserves the prior file when omitted objects or invalid data are rejected", {
  path <- tempfile(fileext = project_extension)
  workspace <- list2env(list(samples = data.frame(Allele = "001")))
  expect_true(write_workspace_project(path, workspace, "Original", stop))
  original_md5 <- tools::md5sum(path)
  workspace$unsupported <- pi

  expect_false(write_workspace_project(path, workspace, "Replacement", function(names) {
    expect_identical(names, "unsupported")
    FALSE
  }))
  expect_error(write_workspace_project(path, workspace, strrep("x", 17L * 1024L), stop), "description")
  expect_identical(tools::md5sum(path), original_md5)
  expect_true(write_workspace_project(path, workspace, "Replacement", function(names) TRUE))
  expect_identical(read_project_description(path), "Replacement")
  expect_named(read_workspace_project(path)$objects, "samples")
})
