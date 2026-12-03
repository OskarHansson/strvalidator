# Capture the dialog's widgets without changing the installed functions.
capture_window <- function(fun, bindings = list()) {
  dependencies <- list2env(bindings, parent = environment(fun))
  dependencies$gmessage <- function(msg, ..., icon = "info") {
    if (!identical(icon, "info")) stop(msg, call. = FALSE)
  }
  environment(fun) <- dependencies
  body(fun) <- as.call(c(as.list(body(fun)), list(quote(environment()))))
  fun
}
dispose_window <- function(window) {
  widget <- gWidgets2::getToolkitWidget(window)
  if (as.logical(tcltk::tkwinfo("exists", widget))) gWidgets2::dispose(window)
}
click <- function(button) {
  tcltk::tcl(gWidgets2::getToolkitWidget(button), "invoke")
}
skip_without_windows_desktop <- function() {
  skip_on_cran()
  skip_if(.Platform$OS.type != "windows", "Windows desktop smoke test")
  skip_if_not(capabilities("tcltk"), "Tcl/Tk is unavailable")
}

test_that("the Windows desktop imports, analyses, saves and reopens a project", {
  skip_without_windows_desktop()
  old_options <- options(guiToolkit = "tcltk")
  on.exit(options(old_options), add = TRUE)

  strvalidator <- capture_window(strvalidator)
  main <- strvalidator()
  on.exit(dispose_window(main$w), add = TRUE)
  workspace <- main$.strvalidator_env

  source <- tempfile(fileext = ".txt")
  writeLines(c("Sample.Name\tMarker\tAllele\tHeight", "control\tTH01\t8\t100",
    "control\tTH01\t9\t110", "blank\tTH01\tNA\tNA"), source)
  import_gui <- capture_window(import_gui)
  importer <- import_gui(env = workspace, savegui = FALSE, parent = main$w)
  on.exit(dispose_window(importer$w), add = TRUE)
  importer$.batchImport <- FALSE
  importer$.selectedFile <- source
  gWidgets2::svalue(importer$opt_sep_drp, index = TRUE) <- 1L
  gWidgets2::svalue(importer$opt_trim_chk) <- FALSE
  gWidgets2::svalue(importer$opt_slim_chk) <- FALSE
  gWidgets2::svalue(importer$import_edt) <- "peaks"
  click(importer$import_btn)
  expect_identical(workspace$peaks$Sample.Name, c("control", "control", "blank"))

  calculate_result_type_gui <- capture_window(calculate_result_type_gui)
  analysis <- calculate_result_type_gui(env = workspace, savegui = FALSE, parent = main$w)
  on.exit(dispose_window(analysis$w), add = TRUE)
  gWidgets2::svalue(analysis$dataset_drp) <- "peaks"
  tcltk::tkevent.generate(gWidgets2::getToolkitWidget(analysis$dataset_drp), "<<ComboboxSelected>>")
  gWidgets2::svalue(analysis$f1_add_chk) <- FALSE
  click(analysis$calculate_btn)
  expect_identical(as.character(workspace$peaks_type$Type), c("Complete profile", "No result"))

  path <- tempfile(fileext = ".strv.json")
  main$.choose_project_destination <- function() path
  click(main$ws_saveas_btn)
  expect_true(file.exists(path))

  main$.choose_project_file <- function() path
  workspace$peaks_type <- NULL
  main$.confirm_project_action <- function(message, items) FALSE
  click(main$ws_open_btn)
  expect_null(main$.strvalidator_env$peaks_type)

  main$.confirm_project_action <- function(message, items) TRUE
  click(main$ws_open_btn)
  expect_identical(as.character(main$.strvalidator_env$peaks_type$Type), c("Complete profile", "No result"))
  expect_identical(main$.strvalidator_env$peaks, workspace$peaks)
})

test_that("the Windows dialogs remember valid import directories and initialize export", {
  skip_without_windows_desktop()
  old_options <- options(guiToolkit = "tcltk")
  on.exit(options(old_options), add = TRUE)
  original_dir <- getwd()
  on.exit(setwd(original_dir), add = TRUE)

  prefix <- if (l10n_info()[["UTF-8"]]) "Lab \u00c5 " else "Lab folder "
  directory <- tempfile(prefix)
  dir.create(directory)
  directory <- normalizePath(directory, winslash = "/", mustWork = TRUE)
  source <- file.path(directory, "input.txt")
  file.create(source)

  selections <- list(source, directory, character())
  initial_dirs <- character()
  choose_path <- function(..., initial.dir, type) {
    initial_dirs <<- c(initial_dirs, initial.dir)
    selections[[length(initial_dirs)]]
  }
  workspace <- list2env(list(peaks = data.frame(Height = 100)))
  import_gui <- capture_window(import_gui, list(gfile = choose_path))
  first <- import_gui(env = workspace, savegui = TRUE)
  on.exit(dispose_window(first$w), add = TRUE)
  click(first$select_file)
  click(first$select_folder)
  dispose_window(first$w)

  second <- import_gui(env = workspace, savegui = TRUE)
  on.exit(dispose_window(second$w), add = TRUE)
  expect_identical(second$.default_dir, directory)
  expect_identical(second$.default_file_dir, directory)
  expect_identical(second$.default_file_name, "input.txt")
  click(second$select_file)
  expect_identical(tail(initial_dirs, 1), directory)
  expect_identical(second$.default_file_dir, directory)

  setwd(directory)
  export_gui <- capture_window(export_gui)
  exporter <- export_gui(env = workspace, savegui = FALSE)
  on.exit(dispose_window(exporter$w), add = TRUE)
  expect_identical(gWidgets2::svalue(exporter$save_brw), getwd())
  gWidgets2::svalue(exporter$object_tbl, index = TRUE) <- 1L
  gWidgets2::svalue(exporter$name_chk) <- TRUE
  gWidgets2::svalue(exporter$ext_drp) <- "auto"
  click(exporter$export_btn)
  expect_equal(read.delim(file.path(directory, "peaks.txt"))$Height, 100)
})
