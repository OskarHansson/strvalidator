test_that("the Windows desktop imports, analyses, saves and reopens a project", {
  skip_on_cran()
  skip_if(.Platform$OS.type != "windows", "Windows desktop smoke test")
  skip_if_not(capabilities("tcltk"), "Tcl/Tk is unavailable")

  old_options <- options(guiToolkit = "tcltk")
  on.exit(options(old_options), add = TRUE)

  # Capture the dialog's widgets without changing the installed functions.
  capture_window <- function(fun) {
    dependencies <- new.env(parent = environment(fun))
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

  chosen_path <- tempfile("project results ")
  path <- paste0(chosen_path, project_extension)
  on.exit(unlink(path), add = TRUE)
  # Stub the native chooser while exercising the real Save As handler.
  tcltk::tcl("rename", "tk_getSaveFile", "strvalidator_test_getSaveFile")
  on.exit({
    tcltk::tcl("rename", "tk_getSaveFile", "")
    tcltk::tcl("rename", "strvalidator_test_getSaveFile", "tk_getSaveFile")
    tcltk::tcl("unset", "-nocomplain", "::strvalidator_test_save_path", "::strvalidator_test_save_args")
  }, add = TRUE)
  tcltk::tcl("proc", "tk_getSaveFile", "args", "
    set ::strvalidator_test_save_args $args
    return $::strvalidator_test_save_path
  ")
  save_option <- function(option) {
    args <- tcltk::tcl("set", "::strvalidator_test_save_args")
    tcltk::tclvalue(tcltk::tcl("dict", "get", args, option))
  }

  tcltk::tcl("set", "::strvalidator_test_save_path", "")
  click(main$ws_saveas_btn)
  expect_null(main$.workspace_project_path)
  expect_identical(save_option("-initialdir"), getwd())
  expect_identical(save_option("-initialfile"), "")
  expect_identical(save_option("-defaultextension"), project_extension)
  main$.workspace_project_path <- file.path(dirname(chosen_path), "legacy project.RData")
  click(main$ws_saveas_btn)
  expect_identical(save_option("-initialfile"), "legacy project.strv.json")
  main$.workspace_project_path <- NULL

  tcltk::tcl("set", "::strvalidator_test_save_path", chosen_path)
  click(main$ws_saveas_btn)
  expect_true(file.exists(path))

  overwrite_path <- NULL
  environment(strvalidator)$gconfirm <- function(msg, ...) {
    overwrite_path <<- msg
    FALSE
  }
  original_checksum <- tools::md5sum(path)
  original_peaks <- workspace$peaks
  workspace$peaks$Height[1L] <- 200
  click(main$ws_saveas_btn)
  expect_match(overwrite_path, basename(path), fixed = TRUE)
  expect_identical(tools::md5sum(path), original_checksum)
  expect_identical(save_option("-initialdir"), dirname(main$.workspace_project_path))
  expect_identical(save_option("-initialfile"), basename(path))
  workspace$peaks <- original_peaks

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

test_that("the dataset NA warning preference survives reopening a project", {
  skip_on_cran()
  skip_if(.Platform$OS.type != "windows", "Windows desktop smoke test")
  skip_if_not(capabilities("tcltk"), "Tcl/Tk is unavailable")

  old_options <- options(guiToolkit = "tcltk")
  on.exit(options(old_options), add = TRUE)

  warnings_shown <- 0L
  check_warning_box <- TRUE
  descendants <- function(widget) {
    children <- tcltk::tclvalue(tcltk::tcl("winfo", "children", widget))
    if (!nzchar(children)) return(character())
    children <- strsplit(children, " ", fixed = TRUE)[[1L]]
    c(children, unlist(lapply(children, descendants)))
  }
  # Confirm the real modal dialog once Tcl/Tk starts waiting for a response.
  bindings <- new.env(parent = environment(edit_data_gui))
  bindings$`visible<-` <- function(obj, ..., value) {
    if (isTRUE(value) && inherits(obj, "GBasicDialog")) {
      warnings_shown <<- warnings_shown + 1L
      window <- tcltk::tclvalue(tcltk::tkwinfo("toplevel", gWidgets2::getToolkitWidget(obj)))
      tcltk::tcl("after", "idle", function() {
        on.exit(if (as.logical(tcltk::tcl("winfo", "exists", window))) tcltk::tcl("destroy", window))
        widgets <- descendants(window)
        classes <- vapply(widgets, function(widget) tcltk::tclvalue(tcltk::tcl("winfo", "class", widget)), "")
        if (check_warning_box) tcltk::tcl(widgets[classes == "TCheckbutton"], "invoke")
        buttons <- widgets[classes == "TButton"]
        labels <- vapply(buttons, function(button) tcltk::tclvalue(tcltk::tcl(button, "cget", "-text")), "")
        tcltk::tcl(buttons[labels == "ok"], "invoke")
      })
    }
    gWidgets2::`visible<-`(obj, ..., value = value)
  }

  viewer <- edit_data_gui
  environment(viewer) <- bindings
  body(viewer) <- as.call(c(as.list(body(viewer)), list(quote(w))))

  workspace <- list2env(list(peaks = data.frame(Height = c(100, NA))))
  open_and_close <- function(env, savegui) {
    window <- suppressMessages(viewer(env = env, savegui = savegui, data = env$peaks, edit = FALSE))
    # The window manager's close action runs the GUI settings handler.
    widget <- gWidgets2::getToolkitWidget(window)
    toplevel <- tcltk::tclvalue(tcltk::tkwinfo("toplevel", widget))
    close <- tcltk::tcl("wm", "protocol", toplevel, "WM_DELETE_WINDOW")
    tcltk::tcl("eval", close)
  }

  open_and_close(workspace, TRUE)
  expect_identical(warnings_shown, 1L)
  expect_true(workspace$.strvalidator_editData_gui_hide)

  path <- tempfile(fileext = ".strv.json")
  on.exit(unlink(path), add = TRUE)
  expect_true(write_workspace_project(path, workspace, "", confirm_skip = stop))
  reopened <- import_workspace_project(path, workspace, add = FALSE)$workspace
  open_and_close(reopened, NULL)
  expect_identical(warnings_shown, 1L)

  check_warning_box <- FALSE
  open_and_close(reopened, FALSE)
  expect_identical(warnings_shown, 2L)
  expect_false(exists(".strvalidator_editData_gui_hide", envir = reopened, inherits = FALSE))
})

test_that("the Tcl/Tk dataset table fits headers and visible values in both modes", {
  skip_on_cran()
  skip_if(.Platform$OS.type != "windows", "Windows desktop smoke test")
  skip_if_not(capabilities("tcltk"), "Tcl/Tk is unavailable")

  old_options <- options(guiToolkit = "tcltk")
  on.exit(options(old_options), add = TRUE)

  viewer <- edit_data_gui
  body(viewer) <- as.call(c(as.list(body(viewer)), list(quote(environment()))))
  long_value <- strrep("W", 45)
  heading <- "Ratio.Very.Long.Percentile.Name"
  stats <- setNames(data.frame(ratio = c(1, 2), label = c("a", long_value)), c(heading, "Label"))
  workspace <- list2env(list(stats = stats))

  check_widths <- function(edit) {
    dialog <- viewer(env = workspace, savegui = FALSE, edit = edit)
    on.exit(gWidgets2::dispose(dialog$w))
    drop_down <- gWidgets2::getToolkitWidget(dialog$dataset_drp)
    tree <- gWidgets2::getToolkitWidget(dialog$data_tbl)
    width <- function(column) as.integer(tcltk::tcl(tree, "column", column, "-width"))
    measure <- function(font, text) as.integer(tcltk::tcl("font", "measure", font, text))

    gWidgets2::svalue(dialog$dataset_drp) <- "stats"
    tcltk::tkevent.generate(drop_down, "<<ComboboxSelected>>")
    expect_gte(width("#1"), measure("TkHeadingFont", heading))
    expect_gte(width("#2"), measure("TkDefaultFont", long_value))
    expect_lt(as.numeric(tcltk::tcl(tree, "xview"))[2], 1)

    full_width <- width("#2")
    gWidgets2::svalue(dialog$f1_max_edt) <- "1"
    tcltk::tcl(gWidgets2::getToolkitWidget(dialog$f1_limit_chk), "invoke")
    expect_gte(width("#1"), measure("TkHeadingFont", heading))
    expect_lt(width("#2"), full_width)
  }

  check_widths(edit = FALSE)
  check_widths(edit = TRUE)
})
