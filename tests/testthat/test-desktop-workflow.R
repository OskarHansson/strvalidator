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
