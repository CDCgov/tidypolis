#' Normalize GUID formatting
#'
#' @param x A vector of GUID values.
#' @returns A character vector of the same length, with uppercase GUIDs wrapped
#'   in one pair of braces. Missing values, blank strings, and the text `"NA"`
#'   become `NA_character_`.
#' @details Existing braces and whitespace are removed before formatting.
#'   This helper standardizes representation; it does not validate UUID syntax
#'   or determine which administrative area a GUID identifies.
#' @md
#' @keywords internal
normalize_guid <- function(x) {
  x <- toupper(gsub("[{}[:space:]]", "", as.character(x)))
  x[x %in% c("", "NA")] <- NA_character_
  result <- rep(NA_character_, length(x))
  present <- !is.na(x)
  if (any(present)) result[present] <- paste0("{", x[present], "}")
  result
}
