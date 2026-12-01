plot_dilution_heatmap_gui <- function(env, metric = c("phr", "threshold"), parent = NULL) {
  metric <- match.arg(metric)
  group_col <- if (metric == "phr") "Marker" else "Explanatory_variable"
  title <- if (metric == "phr") "Peak height ratio by dilution" else "Stochastic threshold by dilution"
  datasets <- list_objects(env = env, obj_class = "data.frame")
  datasets <- Filter(function(name) {
    columns <- names(get(name, envir = env, inherits = FALSE))
    group_col %in% columns && (metric == "threshold" || "Hb" %in% columns)
  }, datasets)
  if (!length(datasets)) {
    gmessage(paste("Import or calculate results with", group_col, "and dilution amounts first."),
             title = title, icon = "info", parent = parent)
    return(invisible(FALSE))
  }

  window <- gwindow(title = title, visible = FALSE)
  group <- ggroup(horizontal = FALSE, spacing = 5, container = window)
  instructions <- if (metric == "phr") {
    "Use balance results with a dilution amount for each sample."
  } else {
    "Combine threshold results by dilution and choose a point or conservative estimate."
  }
  glabel(instructions, container = group)
  grid <- glayout(container = group, spacing = 4)
  grid[1, 1] <- glabel("Results", container = grid)
  grid[1, 2] <- dataset <- gcombobox(datasets, selected = 1, container = grid)
  grid[2, 1] <- glabel("Dilution amount column", container = grid)
  grid[2, 2] <- amount <- gcombobox("", selected = 1, container = grid)
  if (metric == "threshold") {
    grid[3, 1] <- glabel("Threshold estimate column", container = grid)
    grid[3, 2] <- estimate <- gcombobox("", selected = 1, container = grid)
  }

  buttons <- ggroup(container = group)
  plot_button <- gbutton("Plot", container = buttons)
  save_button <- gbutton("Save as object", container = buttons)
  enabled(save_button) <- FALSE
  current_plot <- NULL

  invalidate_plot <- function(h = NULL, ...) {
    current_plot <<- NULL
    enabled(save_button) <- FALSE
  }

  update_columns <- function(h = NULL, ...) {
    data <- get0(svalue(dataset), envir = env, inherits = FALSE)
    columns <- setdiff(names(data), c(group_col, "Hb"))
    amount[] <- c("<Select column>", columns)
    svalue(amount, index = TRUE) <- match("Amount", c("", columns), nomatch = 1L)

    if (metric == "threshold") {
      numeric_columns <- setdiff(names(data)[vapply(data, is.numeric, logical(1))],
                                 c("Amount", group_col))
      estimate[] <- c("<Select column>", numeric_columns)
      point_estimates <- grep("^P\\(dropout\\)=.*@T$|^T$", numeric_columns)
      svalue(estimate, index = TRUE) <- if (length(point_estimates)) point_estimates[1L] + 1L else 1L
    }
    invalidate_plot()
  }
  addHandlerChanged(dataset, handler = update_columns)
  addHandlerChanged(amount, handler = invalidate_plot)
  if (metric == "threshold") addHandlerChanged(estimate, handler = invalidate_plot)
  update_columns()

  addHandlerChanged(plot_button, handler = function(h, ...) {
    data <- get0(svalue(dataset), envir = env, inherits = FALSE)
    value_col <- if (metric == "phr") "Hb" else svalue(estimate)
    plot <- tryCatch({
      result <- plot_dilution_heatmap(data, amount_col = svalue(amount),
                                     group_col = group_col, value_col = value_col) +
        ggplot2::labs(title = title)
      print(result)
      result
    }, error = function(error) {
      gmessage(conditionMessage(error), title = title, icon = "error", parent = window)
      NULL
    })
    current_plot <<- plot
    enabled(save_button) <- !is.null(plot)
  })
  addHandlerChanged(save_button, handler = function(h, ...) {
    if (!is.null(current_plot)) {
      save_object(object = current_plot, suggest = paste0(svalue(dataset), "_dilution_heatmap"),
                  parent = window, env = env)
    }
  })

  visible(window) <- TRUE
  invisible(TRUE)
}
