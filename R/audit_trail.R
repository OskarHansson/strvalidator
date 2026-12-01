# ---------------------------------------------------------------------------
#' @title Audit Trail Logging
#'
#' @description
#' Adds or updates an audit trail attribute on an R object.
#'
#' @details
#' An audit trail entry is appended each time the function is called,
#' logging timestamp, function label, optional function arguments,
#' package versions, and custom key-value pairs.
#' Call expressions are recorded without evaluating them. Embedded tables,
#' lists, and evaluated vectors with multiple values are summarised.
#'
#' The audit trail is stored in the object attribute \code{"audit trail"}.
#'
#' @param obj Object to modify.
#' @param f_call The function call (typically from \code{match.call()}).
#' @param key Character vector or list of additional metadata keys.
#' @param value Vector or list of values corresponding to \code{key}.
#'   Pass dataset names as strings and keep values to metadata.
#' @param label Optional label. If omitted, the function name is extracted
#'   from \code{f_call}.
#' @param arguments Logical. If TRUE, the function's formal arguments
#'   are logged.
#' @param exact Logical, passed to \code{attr(exact=)}.
#' @param remove Logical. If TRUE, the audit trail attribute is removed.
#' @param package Character string of a package name whose version will
#'   be logged.
#' @param r_version Logical. If TRUE, adds the current R version.
#' @param timestamp Logical. If TRUE, adds a timestamp attribute.
#' @param metadata Named list of additional values to log in list order.
#'   Use nonempty names and pass dataset names as strings. Entries are
#'   appended after any supplied \code{key} and \code{value} pairs.
#'
#' @return
#' The modified object with updated audit trail attributes.
#'
#' @seealso
#' \code{\link{auditTrail}} for the deprecated wrapper.
#'
#' @export
# ---------------------------------------------------------------------------

audit_trail <- function(
    obj,
    f_call    = NULL,
    key       = NULL,
    value     = NULL,
    label     = NULL,
    arguments = TRUE,
    exact     = TRUE,
    remove    = FALSE,
    package   = NULL,
    r_version = TRUE,
    timestamp = TRUE,
    metadata  = NULL
) {
  
  # Validate key/value lengths
  if (length(key) != length(value)) {
    stop("Arguments 'key' and 'value' must have equal length.", call. = FALSE)
  }

  if (!is.null(metadata)) {
    metadata_names <- names(metadata)
    if (!is.list(metadata) || is.data.frame(metadata) ||
        length(metadata_names) != length(metadata) ||
        anyNA(metadata_names) || any(!nzchar(metadata_names))) {
      stop("Argument 'metadata' must be a list with a nonempty name for each entry.",
           call. = FALSE)
    }
    key <- c(as.list(key), as.list(metadata_names))
    value <- c(as.list(value), as.list(metadata))
  }
  
  attribute_name <- "audit trail"
  
  # -------------------------------------------------------------------------
  # REMOVE MODE
  # -------------------------------------------------------------------------
  if (remove) {
    attr(obj, attribute_name) <- NULL
    return(obj)
  }
  
  # -------------------------------------------------------------------------
  # FUNCTION LABEL AND CALLER
  # -------------------------------------------------------------------------
  if (!is.null(f_call) && !is.call(f_call)) {
    stop("Argument 'f_call' must be a function call.", call. = FALSE)
  }
  if (is.null(label)) {
    label <- if (is.null(f_call)) "audit_trail" else audit_label(f_call[[1L]])
  }
  
  # -------------------------------------------------------------------------
  # PREFIX (timestamp + label)
  # -------------------------------------------------------------------------
  now <- Sys.time()
  prefix <- paste0(format(now), ", ", label, ", ")
  
  # Existing audit trail
  previous <- attr(obj, attribute_name, exact = exact)
  log_entries <- character(0)
  
  if (is.null(previous)) {
    log_entries <- c(log_entries, paste0(prefix, "audit trail created."))
  }
  
  # -------------------------------------------------------------------------
  # R version
  # -------------------------------------------------------------------------
  if (r_version) {
    log_entries <- c(log_entries, paste0(prefix, R.version.string))
  }
  
  # -------------------------------------------------------------------------
  # Package version
  # -------------------------------------------------------------------------
  if (!is.null(package)) {
    pkg_version <- as.character(utils::packageVersion(package))
    log_entries <- c(log_entries, paste0(prefix, package, "=", pkg_version))
  }
  
  # -------------------------------------------------------------------------
  # FUNCTION ARGUMENT LOGGING
  # -------------------------------------------------------------------------
  if (arguments && !is.null(f_call)) {
    caller <- sys.parent()
    fn <- audit_function(f_call[[1L]], sys.call(caller), sys.function(caller),
                         parent.frame())
    if (!is.null(fn)) {
      signature <- args(fn)
      if (!is.null(signature)) {
        formals(signature) <- as.pairlist(lapply(formals(signature), audit_expression))
        arg_info <- deparse1(signature)
        log_entries <- c(log_entries, paste0(prefix, "arguments=", arg_info))
      }
    } else {
      warning("audit_trail could not find function '", audit_label(f_call[[1L]]),
              "'", call. = FALSE)
    }
  }
  
  # -------------------------------------------------------------------------
  # FUNCTION CALL LOGGING
  # -------------------------------------------------------------------------
  if (!is.null(f_call)) {
    call_str <- deparse1(audit_expression(f_call))
    log_entries <- c(log_entries, paste0(prefix, "call=", call_str))
  }
  
  # -------------------------------------------------------------------------
  # CUSTOM KEY-VALUE ENTRIES
  # -------------------------------------------------------------------------
  if (length(key) > 0) {
    for (i in seq_along(key)) {
      name <- paste0(key[[i]], collapse = ",")
      value_text <- paste0(audit_value(value[[i]]), collapse = ",")
      entry <- gsub("[\r\n]+", " ", paste0(name, "=", value_text))
      log_entries <- c(log_entries, paste0(prefix, entry))
    }
  }
  
  # -------------------------------------------------------------------------
  # UPDATE ATTRIBUTE
  # -------------------------------------------------------------------------
  new_log <- paste(c(previous, log_entries), collapse = "\n")
  attr(obj, attribute_name) <- new_log
  
  # Timestamp attribute
  if (timestamp) {
    attr(obj, "timestamp") <- format(now)
  }
  
  obj
}

audit_label <- function(head) {
  if (is.symbol(head)) {
    return(as.character(head))
  }
  if (audit_namespaced(head)) {
    return(as.character(head[[3L]]))
  }
  "<function>"
}

audit_namespaced <- function(head) {
  is.call(head) && length(head) == 3L &&
    (identical(head[[1L]], quote(`::`)) || identical(head[[1L]], quote(`:::`))) &&
    all(vapply(as.list(head)[-1L], is.symbol, logical(1)))
}

audit_function <- function(head, caller_call, caller_function, envir) {
  if (is.function(head)) {
    return(head)
  }
  if (!is.null(caller_call) && identical(head, caller_call[[1L]])) {
    return(caller_function)
  }
  if (is.symbol(head)) {
    return(get0(as.character(head), envir = envir, mode = "function"))
  }
  if (audit_namespaced(head)) {
    pkg <- as.character(head[[2L]])
    name <- as.character(head[[3L]])
    fn <- tryCatch({
      if (identical(head[[1L]], quote(`::`))) {
        getExportedValue(pkg, name)
      } else {
        get(name, envir = asNamespace(pkg), inherits = FALSE)
      }
    }, error = function(e) NULL)
    if (is.function(fn)) return(fn)
  }
  NULL
}

audit_expression <- function(expr) {
  if (missing(expr) || identical(expr, quote(expr = )) || is.symbol(expr)) {
    return(expr)
  }
  if (is.call(expr)) {
    if (identical(expr[[1L]], quote(`function`))) {
      return("<function>")
    }
    parts <- as.list(expr)
    if (!is.symbol(parts[[1L]]) && !is.call(parts[[1L]])) {
      parts[[1L]] <- as.name("<function>")
    }
    return(as.call(lapply(parts, audit_expression)))
  }
  if (is.atomic(expr) && !is.array(expr)) {
    if (length(expr) > 1L) {
      return(paste0("<", typeof(expr), " [", length(expr), "]>"))
    }
    if (!is.null(attributes(expr))) {
      attributes(expr) <- NULL
    }
    return(expr)
  }
  audit_value(expr)
}

audit_value <- function(value) {
  if (is.function(value)) {
    return("<function>")
  }
  if (is.data.frame(value) || is.array(value)) {
    return(paste0("<", class(value)[1L], " [", paste(dim(value), collapse = " x "), "]>"))
  }
  if (is.null(value)) {
    return(NULL)
  }
  if (!is.atomic(value)) {
    return(paste0("<", typeof(value), " [", length(value), "]>"))
  }
  value
}

