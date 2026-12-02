#' Index one or more series
#'
#' @description
#' Rescale numeric series relative to their earliest observed value or to the
#' arithmetic mean over a selected base period.
#'
#' @param data A non-empty `data.frame`, `tibble`, or `data.table`.
#' @param date_col Name of the `Date` column. Defaults to `"date"`.
#' @param value_col Non-empty character vector naming numeric value columns.
#' @param group_cols Optional character vector naming grouping columns. Each
#'   group receives its own reference value.
#' @param base_period `NULL` to use the earliest non-missing observation; one
#'   or two four-digit integer years; one or two `Date` values; or the name of
#'   a `Date` column holding one base date per group. Two values define an
#'   inclusive range and may be supplied in either order. A single date selects
#'   the calendar period containing it at the detected frequency.
#' @param base_value Finite positive number assigned to the reference. Defaults
#'   to 100.
#' @param na_rm Whether to remove missing values when averaging an explicit
#'   base period. With the default `FALSE`, a missing base observation raises
#'   an error instead of blanking the entire indexed series. This argument has
#'   no effect when `base_period = NULL`.
#' @param suffix Optional non-missing character suffix for generated names.
#' @param .quiet If `TRUE`, suppress frequency-detection messages. Warnings
#'   about incomplete base periods are never suppressed.
#'
#' @return A tibble containing the original columns, in their original order,
#'   followed by `index_{value_col}` columns (and `_{suffix}` when supplied).
#'
#' @details
#' When `base_period` is supplied, dates are matched at the detected calendar
#' frequency of each group. Thus, for monthly data, `as.Date("2019-01-01")` also matches an
#' observation dated at month end. Weekly and daily series use exact interval
#' containment. A partly observed base interval produces a warning.
#' With `base_period = NULL`, a warning identifies any series whose first dated
#' value is missing and whose reference moves to a later date.
#'
#' @seealso [augment_trends()] for trend estimation and [augment_rolling()] for
#'   rolling and year-to-date aggregations.
#'
#' @examples
#' vehicles |>
#'   index_series(value_col = "production")
#'
#' retail_volume |>
#'   index_series(group_cols = "name_series", base_period = 2019)
#'
#' @export
index_series <- function(
  data,
  date_col = "date",
  value_col = "value",
  group_cols = NULL,
  base_period = NULL,
  base_value = 100,
  na_rm = FALSE,
  suffix = NULL,
  .quiet = FALSE
) {
  group_indices <- .validate_index_args(
    data,
    date_col,
    value_col,
    group_cols,
    base_period,
    base_value,
    na_rm,
    suffix,
    .quiet
  )

  data <- .as_plain_tibble(data)
  periods <- lapply(group_indices, function(indices) {
    if (is.null(base_period)) {
      return(NULL)
    }
    group_data <- data[indices, , drop = FALSE]
    group_base_period <- if (is.character(base_period)) {
      base_dates <- unique(group_data[[base_period]])
      label <- .index_group_label(group_data, group_cols)
      if (anyNA(base_dates) || length(base_dates) != 1) {
        cli::cli_abort(
          "Column {.val {base_period}} must contain one non-missing base date for {label}."
        )
      }
      base_dates
    } else {
      base_period
    }
    if (length(unique(group_data[[date_col]])) < 2) {
      label <- .index_group_label(group_data, group_cols)
      cli::cli_abort(
        "Need at least two dated observations to detect frequency for {label}."
      )
    }
    frequency <- .detect_frequency(
      group_data[[date_col]],
      .quiet = .quiet,
      hint = "Add observations so the spacing between dates shows the frequency."
    )
    period <- .resolve_base_period(group_base_period, frequency)
    .check_index_period_coverage(
      data,
      date_col,
      group_cols,
      list(indices),
      period
    )
    return(period)
  })

  for (value in value_col) {
    result <- rep(NA_real_, nrow(data))
    for (group_id in seq_along(group_indices)) {
      indices <- group_indices[[group_id]]
      group_data <- data[indices, , drop = FALSE]
      label <- .index_group_label(group_data, group_cols)
      result[indices] <- .index_one_series(
        dates = group_data[[date_col]],
        values = group_data[[value]],
        period = periods[[group_id]],
        base_value = base_value,
        na_rm = na_rm,
        label = label,
        value_col = value
      )
    }

    proposed <- paste0(
      "index_",
      value,
      if (is.null(suffix)) "" else paste0("_", suffix)
    )
    output_name <- .unique_column_name(proposed, names(data), "indexed")
    data[[output_name]] <- result
  }

  return(data)
}

.validate_index_args <- function(
  data,
  date_col,
  value_col,
  group_cols,
  base_period,
  base_value,
  na_rm,
  suffix,
  .quiet,
  call = rlang::caller_env()
) {
  if (!is.data.frame(data)) {
    cli::cli_abort(
      "{.arg data} must be a data.frame, tibble, or data.table",
      call = call
    )
  }
  # Keep the original for the tsibble hint; check and group a plain tibble
  original <- data
  data <- .as_plain_tibble(data)
  .check_non_empty(data, call = call)
  if (!is.character(date_col) || length(date_col) != 1 || is.na(date_col)) {
    cli::cli_abort(
      "{.arg date_col} must be one non-missing character value",
      call = call
    )
  }
  if (!date_col %in% names(data)) {
    cli::cli_abort("Column {.val {date_col}} not found in data", call = call)
  }
  if (!inherits(data[[date_col]], "Date")) {
    .abort_not_date(original, date_col, call = call)
  }
  if (anyNA(data[[date_col]])) {
    cli::cli_abort(
      "Column {.val {date_col}} must not contain missing dates",
      call = call
    )
  }
  if (!is.character(value_col) || length(value_col) == 0 || anyNA(value_col)) {
    cli::cli_abort(
      "{.arg value_col} must be a non-empty character vector",
      call = call
    )
  }
  missing_values <- setdiff(value_col, names(data))
  if (length(missing_values) > 0) {
    cli::cli_abort(
      "Column{?s} not found in data: {.val {missing_values}}",
      call = call
    )
  }
  non_numeric <- value_col[!vapply(data[value_col], .is_numeric_vector, logical(1))]
  if (length(non_numeric) > 0) {
    cli::cli_abort(
      "Column{?s} must be a numeric vector: {.val {non_numeric}}",
      call = call
    )
  }
  if (!is.null(group_cols)) {
    if (
      !is.character(group_cols) || length(group_cols) == 0 || anyNA(group_cols)
    ) {
      cli::cli_abort(
        "{.arg group_cols} must be a non-empty character vector or NULL",
        call = call
      )
    }
    missing_groups <- setdiff(group_cols, names(data))
    if (length(missing_groups) > 0) {
      cli::cli_abort(
        "Group variables not found in data: {.val {missing_groups}}",
        call = call
      )
    }
  }
  if (!is.null(base_period)) {
    valid_date <- inherits(base_period, "Date") && length(base_period) %in% 1:2
    valid_column <- is.character(base_period) &&
      length(base_period) == 1 &&
      !is.na(base_period)
    valid_year <- is.numeric(base_period) &&
      length(base_period) %in% 1:2 &&
      !anyNA(base_period) &&
      all(is.finite(base_period)) &&
      all(base_period == floor(base_period)) &&
      all(base_period >= 1000L & base_period <= 9999L)
    if (!valid_date && !valid_year && !valid_column) {
      cli::cli_abort(
        "{.arg base_period} must be NULL, one or two four-digit integers, one or two Date values, or a Date column name",
        call = call
      )
    }
    if (valid_column) {
      if (!base_period %in% names(data)) {
        cli::cli_abort(
          "Column {.val {base_period}} not found in data",
          call = call
        )
      }
      if (!inherits(data[[base_period]], "Date")) {
        cli::cli_abort(
          "Column {.val {base_period}} must be of class Date",
          call = call
        )
      }
    }
    if (valid_date && anyNA(base_period)) {
      cli::cli_abort(
        "{.arg base_period} must not contain missing dates",
        call = call
      )
    }
  }
  if (
    !is.numeric(base_value) ||
      length(base_value) != 1 ||
      is.na(base_value) ||
      !is.finite(base_value) ||
      base_value <= 0
  ) {
    cli::cli_abort(
      "{.arg base_value} must be one finite, positive number",
      call = call
    )
  }
  if (!is.logical(na_rm) || length(na_rm) != 1 || is.na(na_rm)) {
    cli::cli_abort(
      "{.arg na_rm} must be one non-missing logical value",
      call = call
    )
  }
  if (
    !is.null(suffix) &&
      (!is.character(suffix) || length(suffix) != 1 || is.na(suffix))
  ) {
    cli::cli_abort(
      "{.arg suffix} must be one non-missing character value or NULL",
      call = call
    )
  }
  if (!is.logical(.quiet) || length(.quiet) != 1 || is.na(.quiet)) {
    cli::cli_abort(
      "{.arg .quiet} must be one non-missing logical value",
      call = call
    )
  }

  if (!is.null(base_period) && nrow(data) < 2) {
    cli::cli_abort(
      c(
        "{.arg data} must have at least two dated observations when {.arg base_period} is supplied.",
        "i" = "At least two dates are needed to detect the series frequency."
      ),
      call = call
    )
  }

  group_indices <- if (is.null(group_cols)) {
    list(seq_len(nrow(data)))
  } else {
    .index_group_indices(data, group_cols)
  }
  has_duplicates <- vapply(
    group_indices,
    function(i) anyDuplicated(data[[date_col]][i]) > 0,
    logical(1)
  )
  if (any(has_duplicates)) {
    cli::cli_abort(
      c(
        "Dates must not be duplicated within a series or group.",
        "i" = "If the data contains stacked series, identify them with {.arg group_cols}."
      ),
      call = call
    )
  }
  return(group_indices)
}

# Split row positions by group, keeping labels separate from group identity.
.index_group_indices <- function(data, group_cols) {
  groups <- vctrs::vec_group_loc(data[group_cols])
  # Keep the existing processing order: frequency detection uses the first group.
  groups <- groups[do.call(order, unname(groups$key)), , drop = FALSE]
  labels <- do.call(
    paste,
    c(unname(lapply(groups$key, as.character)), sep = ".")
  )
  if (anyDuplicated(labels)) {
    quoted <- lapply(groups$key, \(x) {
      encodeString(as.character(x), quote = '"')
    })
    labels <- do.call(paste, c(unname(quoted), sep = ", "))
  }
  return(stats::setNames(groups$loc, labels))
}

.resolve_base_period <- function(base_period, frequency) {
  if (is.numeric(base_period) && !inherits(base_period, "Date")) {
    years <- sort(base_period)
    bounds <- as.Date(c(
      paste0(years[1], "-01-01"),
      paste0(years[length(years)], "-12-31")
    ))
  } else {
    bounds <- sort(base_period)
    if (length(bounds) == 1) bounds <- rep(bounds, 2)
  }

  unit <- .frequency_unit(frequency)
  if (!is.null(unit)) {
    bounds <- lubridate::floor_date(bounds, unit = unit)
  }
  return(list(start = bounds[1], end = bounds[2], unit = unit))
}

.index_one_series <- function(
  dates,
  values,
  period,
  base_value,
  na_rm,
  label,
  value_col
) {
  if (is.null(period)) {
    ordered_rows <- order(dates)
    ordered <- values[ordered_rows]
    reference_row <- which(!is.na(ordered))[1]
    if (is.na(reference_row)) {
      cli::cli_abort(
        "Series {.val {value_col}} in {label} has no observed reference value"
      )
    }
    if (reference_row > 1) {
      first_date <- dates[ordered_rows[1]]
      reference_date <- dates[ordered_rows[reference_row]]
      cli::cli_warn(
        "Series {.val {value_col}} in {label} starts with a missing value on {first_date}; its base moves to {reference_date}."
      )
    }
    reference <- ordered[reference_row]
  } else {
    comparison_dates <- if (is.null(period$unit)) {
      dates
    } else {
      lubridate::floor_date(dates, unit = period$unit)
    }
    selected <- comparison_dates >= period$start &
      comparison_dates <= period$end
    if (!any(selected)) {
      cli::cli_abort(
        "Series {.val {value_col}} in {label} has no observations in the requested base period"
      )
    }
    base_values <- values[selected]
    if (all(is.na(base_values))) {
      cli::cli_abort(
        "Series {.val {value_col}} in {label} has only missing values in the base period"
      )
    }
    if (!na_rm && anyNA(base_values)) {
      cli::cli_abort(c(
        "Series {.val {value_col}} in {label} has missing values in the base period.",
        "i" = "Use {.code na_rm = TRUE} to average the available observations."
      ))
    }
    reference <- mean(base_values, na.rm = na_rm)
  }

  if (!is.finite(reference) || reference == 0) {
    cli::cli_abort(
      "Reference for series {.val {value_col}} in {label} must be finite and non-zero"
    )
  }
  return(values / reference * base_value)
}

.check_index_period_coverage <- function(
  data,
  date_col,
  group_cols,
  group_indices,
  period
) {
  for (indices in group_indices) {
    group_data <- data[indices, , drop = FALSE]
    comparison_dates <- if (is.null(period$unit)) {
      group_data[[date_col]]
    } else {
      lubridate::floor_date(group_data[[date_col]], unit = period$unit)
    }
    selected <- comparison_dates >= period$start &
      comparison_dates <= period$end
    if (any(selected)) {
      .warn_incomplete_index_period(
        comparison_dates[selected],
        period,
        .index_group_label(group_data, group_cols)
      )
    }
  }
  return(invisible(NULL))
}

.warn_incomplete_index_period <- function(dates, period, label) {
  if (is.null(period$unit)) {
    return(invisible(NULL))
  }
  expected <- seq.Date(period$start, period$end, by = period$unit)
  observed <- unique(dates)
  missing <- setdiff(expected, observed)
  if (length(missing) > 0) {
    cli::cli_warn(
      "Base period is incomplete for {label}: {length(missing)} expected observation{?s} {?is/are} missing."
    )
  }
  return(invisible(NULL))
}

.index_group_label <- function(data, group_cols) {
  if (is.null(group_cols)) {
    return("the ungrouped series")
  }
  values <- vapply(
    data[group_cols],
    function(x) as.character(x[1]),
    character(1)
  )
  return(paste0(
    "group ",
    paste0(group_cols, " = ", values, collapse = ", ")
  ))
}
