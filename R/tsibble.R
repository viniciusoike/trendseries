# Tsibble input and output ----

#' @noRd
.tsibble_arguments <- function(
  data,
  date_col,
  group_cols,
  frequency,
  date_missing,
  group_missing,
  frequency_missing
) {
  if (!requireNamespace("tsibble", quietly = TRUE)) {
    cli::cli_abort("The {.pkg tsibble} package is required for tsibble input.")
  }

  index_col <- tsibble::index_var(data)
  key_cols <- tsibble::key_vars(data)
  index <- data[[index_col]]

  if (inherits(index, "yearmonth")) {
    index_frequency <- 12
  } else if (inherits(index, "yearquarter")) {
    index_frequency <- 4
  } else if (inherits(index, "Date")) {
    index_frequency <- NULL
  } else {
    cli::cli_abort(
      "Unsupported tsibble index class {.cls {class(index)[1]}}. Use a Date, yearmonth, or yearquarter index."
    )
  }

  if (!date_missing && !identical(date_col, index_col)) {
    cli::cli_abort(
      "{.arg date_col} must name the tsibble index {.val {index_col}}."
    )
  }
  if (date_missing) {
    date_col <- index_col
  }

  default_groups <- if (length(key_cols) == 0) NULL else key_cols
  same_groups <- is.character(group_cols) &&
    length(group_cols) == length(key_cols) &&
    setequal(group_cols, key_cols)
  if (
    !group_missing && !same_groups && !identical(group_cols, default_groups)
  ) {
    cli::cli_abort(
      "{.arg group_cols} must match the tsibble key {.val {key_cols}}."
    )
  }
  if (group_missing) {
    group_cols <- default_groups
  }
  if (length(group_cols) == 0) {
    group_cols <- NULL
  }
  # Only an omitted frequency comes from the index. An explicit NULL keeps the
  # documented meaning of auto-detect, matching the data-frame path.
  if (frequency_missing) {
    frequency <- index_frequency
  }

  return(list(
    date_col = date_col,
    group_cols = group_cols,
    frequency = frequency
  ))
}

#' @noRd
.via_tsibble <- function(data, function_, ...) {
  index_col <- tsibble::index_var(data)
  key_cols <- tsibble::key_vars(data)
  plain <- .as_plain_tibble(data)
  if (!inherits(plain[[index_col]], "Date")) {
    plain[[index_col]] <- as.Date(plain[[index_col]])
  }

  result <- function_(plain, ...)
  if (
    nrow(result) != nrow(plain) ||
      !identical(result[[index_col]], plain[[index_col]]) ||
      !all(vapply(
        key_cols,
        function(key) identical(result[[key]], plain[[key]]),
        logical(1)
      ))
  ) {
    cli::cli_abort("The tsibble index or key changed during computation.")
  }

  new_cols <- setdiff(names(result), names(data))
  for (column in new_cols) {
    data[[column]] <- result[[column]]
  }
  return(data)
}

#' Abort on a non-Date date column, pointing tsibbles to the supported paths
#' @noRd
.abort_not_date <- function(data, date_col, call = rlang::caller_env()) {
  hint <- if (inherits(data, "tbl_ts")) {
    # A bare number, such as a year, is not a day count that as.Date() can read.
    # It reads a date-time in UTC, which can move the time to another day.
    index <- data[[date_col]]
    convert <- if (inherits(index, "POSIXct")) {
      timezone <- lubridate::tz(index)
      "Convert it first, e.g. {.code data[[\"{date_col}\"]] <- as.Date(data[[\"{date_col}\"]], tz = \"{timezone}\")}."
    } else if (is.object(index)) {
      "Convert it first, e.g. {.code data[[\"{date_col}\"]] <- as.Date(data[[\"{date_col}\"]])}."
    } else {
      "Convert it first, e.g. for years {.code data[[\"{date_col}\"]] <- as.Date(paste0(data[[\"{date_col}\"]], \"-01-01\"))}."
    }
    c(
      "i" = "Only {.fn augment_trends} and {.fn detrend_series} accept a tsibble index of another class.",
      "i" = convert
    )
  }
  cli::cli_abort(
    c("Column {.val {date_col}} must be of class Date", hint),
    call = call
  )
}
