project_extension <- ".strv.json"
project_file_pattern <- "[.](strv[.]json|rdata|rda)$"
project_file_limit <- 64L * 1024L^2
project_description_limit <- 16L * 1024L
project_value_limit <- 2000000L
project_metadata <- c("audit trail", "timestamp", "kit")
project_table_fields <- c("name", "rows", "row_names", "column_names", "columns", "metadata")
legacy_description_key <- ".strvalidator_project_description"

is_project_file <- function(path) {
  endsWith(tolower(path), project_extension)
}

is_legacy_project <- function(path) {
  grepl("[.](rdata|rda)$", path, ignore.case = TRUE)
}

is_project_text <- function(x) {
  is.character(x) && length(x) == 1L && !is.na(x) && validUTF8(enc2utf8(x))
}

is_project_description <- function(x) {
  is_project_text(x) && nchar(enc2utf8(x), type = "bytes") <= project_description_limit
}

is_project_object_name <- function(x) {
  is_project_text(x) && nzchar(x) && !startsWith(x, ".strvalidator_")
}

require_project_field <- function(valid, field) {
  if (!isTRUE(valid)) {
    stop("Invalid project field: ", field, ".", call. = FALSE)
  }
}

is_project_record <- function(x, fields) {
  is.list(x) && identical(sort(names(x)), sort(fields))
}

is_project_array <- function(x) {
  is.list(x) && is.null(names(x))
}

encode_project_column <- function(x) {
  type <- typeof(x)
  levels <- NULL
  timezone <- NULL
  if ((identical(class(x), "factor") || identical(class(x), c("ordered", "factor"))) &&
    !length(setdiff(names(attributes(x)), c("class", "levels")))) {
    levels <- levels(x)
    type <- if (is.ordered(x)) "ordered" else "factor"
    x <- as.integer(x)
  } else if (identical(class(x), "Date") && identical(names(attributes(x)), "class")) {
    type <- "Date"
    x <- as.double(x)
  } else if (identical(class(x), c("POSIXct", "POSIXt")) &&
    !length(setdiff(names(attributes(x)), c("class", "tzone")))) {
    timezone <- attr(x, "tzone", exact = TRUE)
    type <- "POSIXct"
    x <- as.double(x)
  } else if (!is.null(attributes(x)) ||
    !type %in% c("logical", "integer", "double", "character")) {
    return(NULL)
  }

  # jsonlite's JSON number formatting can round forensic measurements.
  # Use 17 significant digits and distinct encodings for NA, NaN, and infinities.
  if (is.double(x)) {
    missing <- is.na(x) & !is.nan(x)
    x <- sprintf("%.17g", x)
    x[missing] <- NA_character_
  }
  list(type = jsonlite::unbox(type), values = x, levels = levels, timezone = timezone)
}

decode_project_values <- function(values, prototype, field, nullable = TRUE) {
  require_project_field(is_project_array(values), field)
  vapply(values, function(value) {
    if (nullable && is.null(value)) {
      return(prototype[NA_integer_])
    }
    valid <- if (is.character(prototype)) {
      is_project_text(value)
    } else {
      typeof(value) == typeof(prototype) && length(value) == 1L && !is.na(value)
    }
    require_project_field(valid, field)
    value
  }, prototype, USE.NAMES = FALSE)
}

decode_project_column <- function(column, rows) {
  require_project_field(
    is_project_record(column, c("type", "values", "levels", "timezone")),
    "column"
  )
  type <- column$type
  prototypes <- list(
    logical = FALSE, integer = 0L, character = "", double = "",
    Date = "", POSIXct = "", factor = 0L, ordered = 0L
  )
  require_project_field(is_project_text(type) && type %in% names(prototypes), "column type")
  require_project_field(type %in% c("factor", "ordered") || is.null(column$levels), "factor levels")
  require_project_field(type == "POSIXct" || is.null(column$timezone), "time zone")
  require_project_field(length(column$values) == rows, "column length")
  values <- decode_project_values(column$values, prototypes[[type]], "column values")

  if (type %in% c("double", "Date", "POSIXct")) {
    # Only accept the decimal and special values that the writer emits.
    special <- values %in% c("NaN", "Inf", "-Inf")
    decimal <- grepl("^-?[0-9]+([.][0-9]+)?(e[+-][0-9]+)?$", values)
    require_project_field(all(is.na(values) | special | decimal), "double values")
    values <- suppressWarnings(as.double(values))
    require_project_field(all(!decimal | is.finite(values)), "double range")
  }
  if (type %in% c("factor", "ordered")) {
    levels <- decode_project_values(column$levels, "", "factor levels")
    require_project_field(!anyDuplicated(levels), "factor levels")
    require_project_field(all(is.na(values) | values %in% seq_along(levels)), "factor codes")
    factor_class <- if (type == "ordered") c("ordered", "factor") else "factor"
    return(structure(values, levels = levels, class = factor_class))
  }
  if (type == "Date") {
    return(structure(values, class = "Date"))
  }
  if (type == "POSIXct") {
    timezone <- column$timezone
    if (!is.null(timezone)) {
      timezone <- decode_project_values(timezone, "", "time zone", nullable = FALSE)
      require_project_field(length(timezone) == 1L, "time zone")
    }
    return(structure(values, class = c("POSIXct", "POSIXt"), tzone = timezone))
  }
  values
}

encode_project_table <- function(name, table, allow_kit_table = TRUE) {
  supported_class <- any(vapply(
    list("data.frame", c("tbl_df", "tbl", "data.frame"), c("data.table", "data.frame")),
    identical, logical(1), class(table)
  ))
  if (!supported_class) {
    return(NULL)
  }
  allowed_attributes <- c("class", "names", "row.names", project_metadata)
  if (inherits(table, "data.table")) {
    allowed_attributes <- c(allowed_attributes, ".internal.selfref", "sorted", "index")
  }
  if (length(setdiff(names(attributes(table)), allowed_attributes))) {
    return(NULL)
  }

  columns <- lapply(unclass(table), encode_project_column)
  if (any(vapply(columns, is.null, logical(1)))) {
    return(NULL)
  }
  metadata <- stats::setNames(lapply(project_metadata, function(key) {
    attr(table, key, exact = TRUE)
  }), project_metadata)
  encoded_metadata <- lapply(project_metadata, function(key) {
    value <- metadata[[key]]
    if (allow_kit_table && key == "kit" && is.data.frame(value)) {
      return(encode_project_table("kit", value, allow_kit_table = FALSE))
    }
    if (is_project_metadata(value)) {
      encode_project_column(value)
    }
  })
  if (any(!vapply(metadata, is.null, logical(1)) & vapply(encoded_metadata, is.null, logical(1)))) {
    return(NULL)
  }
  names(encoded_metadata) <- project_metadata
  rows <- nrow(table)
  explicit_rows <- is.character(.row_names_info(table, type = 0L)) ||
    .row_names_info(table) > 0L || (ncol(table) == 0L && rows > 0L)
  list(
    name = jsonlite::unbox(name), rows = jsonlite::unbox(rows),
    row_names = if (explicit_rows) attr(table, "row.names", exact = TRUE),
    column_names = as.character(names(table)), columns = unname(columns),
    metadata = encoded_metadata
  )
}

is_project_metadata <- function(x) {
  is.null(x) || (is.null(attributes(x)) && length(x) == 1L &&
    typeof(x) %in% c("character", "integer", "double"))
}

decode_project_table <- function(table, allow_kit_table = TRUE) {
  require_project_field(is_project_record(table, project_table_fields), "table")
  require_project_field(is_project_object_name(table$name), "table name")
  rows <- table$rows
  require_project_field(is.integer(rows) && length(rows) == 1L && rows >= 0L, "row count")
  require_project_field(is_project_array(table$columns), "columns")
  column_names <- decode_project_values(table$column_names, "", "column names", nullable = FALSE)
  require_project_field(length(column_names) == length(table$columns), "column names")
  row_names <- table$row_names
  if (is.null(row_names)) {
    # An implicit row count must not construct a large table from a tiny file.
    require_project_field(length(column_names) > 0L || rows == 0L, "row count")
    row_names <- if (rows == 0L) integer() else c(NA_integer_, -rows)
  } else {
    require_project_field(is_project_array(row_names), "row names")
    prototype <- if (length(row_names) && is.integer(row_names[[1L]])) 0L else ""
    row_names <- decode_project_values(row_names, prototype, "row names", nullable = FALSE)
    require_project_field(length(row_names) == rows && !anyDuplicated(row_names), "row names")
  }

  columns <- lapply(table$columns, decode_project_column, rows = rows)
  result <- structure(columns, names = column_names, row.names = row_names, class = "data.frame")
  require_project_field(is_project_record(table$metadata, project_metadata), "table metadata")
  for (key in project_metadata) {
    value <- table$metadata[[key]]
    if (!is.null(value)) {
      if (allow_kit_table && key == "kit" && is_project_record(value, project_table_fields)) {
        require_project_field(identical(value$name, "kit"), "kit table name")
        value <- decode_project_table(value, allow_kit_table = FALSE)
      } else {
        value <- decode_project_column(value, rows = 1L)
        require_project_field(is_project_metadata(value), "table metadata")
      }
      attr(result, key) <- value
    }
  }
  result
}

read_project_document <- function(path) {
  info <- file.info(path)
  require_project_field(!is.na(info$size) && !info$isdir &&
    info$size > 0 && info$size <= project_file_limit, "file size")
  connection <- file(path, "rb")
  on.exit(close(connection))
  bytes <- readBin(connection, "raw", n = info$size + 1L)
  require_project_field(length(bytes) == info$size && !any(bytes == as.raw(0L)), "file bytes")

  json <- rawToChar(bytes)
  Encoding(json) <- "UTF-8"
  require_project_field(validUTF8(json), "UTF-8 encoding")
  # R strings cannot represent embedded NULs, including escaped JSON NULs.
  require_project_field(!grepl(R"((?<!\\)(?:\\\\)*\\u0000)", json, perl = TRUE, useBytes = TRUE), "text")
  # Bound parser nesting and the number of containers before parsing the JSON.
  without_strings <- gsub(R"("(?:[^"\\]++|\\.)*+")", "", json, perl = TRUE, useBytes = TRUE)
  tokens <- gsub("[^][{},]", "", without_strings, perl = TRUE, useBytes = TRUE)
  if (nchar(tokens, type = "bytes") > project_value_limit) {
    stop("Project exceeds the JSON value limit. Split large tables across projects.", call. = FALSE)
  }
  containers <- gsub(",", "", tokens, fixed = TRUE, useBytes = TRUE)
  require_project_field(nchar(containers, type = "bytes") <= 100000L, "JSON structure")
  depth <- cumsum(ifelse(utf8ToInt(containers) %in% c(91L, 123L), 1L, -1L))
  require_project_field(all(depth >= 0L & depth <= 8L), "JSON nesting")

  document <- tryCatch(
    jsonlite::parse_json(json),
    error = function(e) stop("Invalid project JSON.", call. = FALSE)
  )
  require_project_field(is_project_record(document, c("format", "version", "description", "tables")), "document")
  require_project_field(identical(document$format, "strvalidator"), "format")
  require_project_field(identical(document$version, 1L), "version")
  require_project_field(is_project_description(document$description), "description")
  require_project_field(is_project_array(document$tables), "tables")
  document
}

read_project_description <- function(path) {
  if (is_project_file(path)) {
    read_project_document(path)$description
  }
}

decode_project_tables <- function(document) {
  objects <- lapply(document$tables, decode_project_table)
  table_names <- vapply(document$tables, `[[`, "", "name")
  require_project_field(!anyDuplicated(table_names), "duplicate table names")
  names(objects) <- table_names
  objects
}

write_workspace_project <- function(path, workspace, description, confirm_skip) {
  require_project_field(is_project_file(path), "file extension")
  require_project_field(is_project_description(description), "description")
  object_names <- ls(workspace, all.names = TRUE)
  object_names <- object_names[!startsWith(object_names, ".strvalidator_")]
  tables <- lapply(object_names, function(name) {
    encode_project_table(name, workspace[[name]])
  })
  supported <- !vapply(tables, is.null, logical(1))
  if (any(!supported) && !isTRUE(confirm_skip(object_names[!supported]))) {
    return(FALSE)
  }

  document <- list(
    format = jsonlite::unbox("strvalidator"), version = jsonlite::unbox(1L),
    description = jsonlite::unbox(description), tables = tables[supported]
  )
  temporary <- tempfile(tmpdir = dirname(path))
  on.exit(unlink(temporary))
  jsonlite::write_json(document, temporary, na = "null", null = "null")
  # Verify the staged file with the same validator used for incoming projects.
  # The temporary file has no project suffix and is hidden from the project list.
  staged <- read_project_document(temporary)
  decode_project_tables(staged)
  if (!file.rename(temporary, path)) {
    stop("Could not replace the project file.", call. = FALSE)
  }
  TRUE
}

read_workspace_project <- function(path, confirm_legacy = function(path) FALSE) {
  if (is_project_file(path)) {
    document <- read_project_document(path)
    return(list(objects = decode_project_tables(document), description = document$description))
  }
  require_project_field(is_legacy_project(path), "file extension")
  if (!isTRUE(confirm_legacy(path))) {
    return(NULL)
  }

  # This environment stages a trusted import. It is not a sandbox.
  incoming <- new.env(parent = emptyenv())
  load(path, envir = incoming)
  keys <- ls(incoming, all.names = TRUE)
  keys <- keys[!startsWith(keys, ".strvalidator_")]
  description <- incoming[[legacy_description_key]]
  if (!is_project_description(description)) {
    description <- ""
  }
  list(objects = mget(keys, incoming, inherits = FALSE), description = description)
}

import_workspace_project <- function(path, workspace, add, confirm_legacy, confirm_replace,
                                     confirm_discard = function(objects) TRUE) {
  current_names <- ls(workspace, all.names = TRUE)
  local_settings <- startsWith(current_names, ".strvalidator_")
  if (!add && any(!local_settings) && !isTRUE(confirm_discard(current_names[!local_settings]))) {
    return(NULL)
  }
  incoming <- read_workspace_project(path, confirm_legacy)
  if (is.null(incoming)) {
    return(NULL)
  }

  if (add) {
    collisions <- intersect(names(incoming$objects), current_names)
    if (length(collisions) && !isTRUE(confirm_replace(collisions))) {
      return(NULL)
    }
    if ((environmentIsLocked(workspace) && length(setdiff(names(incoming$objects), current_names))) ||
      any(vapply(collisions, function(name) {
        bindingIsLocked(name, workspace) || bindingIsActive(name, workspace)
      }, logical(1)))) {
      stop("Cannot add the project to this workspace because its bindings are protected.", call. = FALSE)
    }
    # Keep the workspace shared with any dialogs that are already open.
    list2env(incoming$objects, envir = workspace)
    return(list(workspace = workspace, description = incoming$description))
  }
  current_names <- current_names[local_settings]
  staged <- list2env(mget(current_names, workspace, inherits = FALSE), parent = emptyenv())
  list2env(incoming$objects, envir = staged)
  list(workspace = staged, description = incoming$description)
}
