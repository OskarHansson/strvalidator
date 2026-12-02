#' @title Get Settings.
#'
#' @description
#' Accepts a key string and returns the corresponding value.
#'
#' @details
#' Accepts a key string and returns the corresponding value from the settings.txt
#' file located within the package folders exdata sub folder.
#'
#' @param key character key for value to return.
#'
#' @export
#'
#' @importFrom data.table fread setkey
#'
#' @return character the retrieved value or NA if not found.
#'

get_setting <- function(key) {
  filePath <- system.file("extdata", "settings.txt", package = "strvalidator")

  # If file exist.
  if (nzchar(filePath)) {
    # Read settings file.
    dtable <- fread(
      file = filePath, sep = "=",
      quote = "\"", header = FALSE,
      col.names = c("key", "value")
    )

    # Set key column.
    setkey(dtable, key = "key")

    # Get value.
    value <- dtable[key]$value
  } else { # If file don't exist.

    # Show file not found message.
    message("Package settings.txt not found. Returning NA.")

    # Set NA as return value.
    value <- NA
  }

  return(value)
}
