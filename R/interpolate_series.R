#' Complete and interpolate a time series
#'
#' @description
#' Completes the calendar grid of one or more series and interpolates missing
#' values inside the observed span. Missing periods that are absent from the
#' input are made explicit before interpolation, so later observations remain
#' attached to the correct dates.
#'
#' Leading and trailing missing values are not extrapolated. By default, a
#' Kalman smoother is attempted first and linear interpolation is used if the
#' state-space model cannot be estimated or has no level or slope noise.
#'
#' @param data A `data.frame`, `tibble`, or `data.table`.
#' @param date_col Name of the date column. It must have class `Date`, so
#'   convert a tsibble index of another class first.
#' @param value_col Name of one or more numeric value columns.
#' @param group_cols Optional character vector identifying separate series.
#'   Rows are treated as one series when it is `NULL`, so name the grouping
#'   variables of a grouped tibble or the keys of a tsibble here.
#' @param frequency Observations per year. Supported values are 1, 2, 4, 12,
#'   52, and 365. When `NULL`, the frequency is inferred from the dates. Supply
#'   it when many periods are missing, because the spacing of the remaining
#'   dates can then suggest a lower frequency or none.
#' @param method Interpolation method. One of `"auto"`, `"kalman"`,
#'   `"linear"`, or `"spline"`. `"auto"` tries a structural time-series
#'   Kalman smoother and falls back to linear interpolation, with a message,
#'   when the model cannot be estimated or, for a nonseasonal model, its level
#'   and slope variances are both zero. `"kalman"` errors in the first case and
#'   warns in the second.
#'   Both keep the Kalman estimates, with a warning, when the model fit does
#'   not converge.
#' @param max_gap Maximum consecutive missing periods to interpolate. `NULL`
#'   uses `floor(0.75 * n)`, where `n` is the span from the first through the
#'   last observed value, so a gap can cover up to three quarters of the span.
#'   A longer gap in any series stops the whole call with an error instead of
#'   staying `NA`. Use `Inf` to remove the limit.
#' @param imputed_col If `TRUE`, add one logical column per value column named
#'   `imputed_{value_col}`. A flag is true only where a value was filled.
#' @param .quiet If `TRUE`, suppress fallback, non-convergence,
#'   date-normalization, and high missingness warnings and messages.
#'
#' @return A tibble on a complete date grid. Value columns are interpolated in
#'   place; leading and trailing missing values remain `NA`. A value column
#'   with fewer than two observed values in a group is returned on the grid
#'   without filling, and a warning names it. Rows are ordered by group and
#'   date.
#'
#'   On rows inserted for absent periods, every input column other than the
#'   date, group, and value columns is missing, even when it is constant within
#'   the group, such as a unit label. List such a column in `group_cols` to
#'   repeat it on inserted rows. Integer value columns can come back as double,
#'   since interpolated values are not whole numbers in general.
#'
#' @details
#' The Kalman method estimates a basic structural model with [stats::StructTS()]
#' when there are at least two observed seasonal cycles. Annual, weekly, and
#' daily series, and seasonal series with fewer observations, use a local
#' linear trend model. Only
#' missing observations are replaced; observed values are never smoothed.
#'
#' Linear and cubic spline interpolation use [stats::approx()] and
#' [stats::spline()], respectively. Cubic splines can overshoot around sharp
#' changes, so linear interpolation is the fallback used by `method = "auto"`.
#'
#' Calendar conventions are detected separately within each group. Consistent
#' period starts, period ends, weekdays, and within-period calendar positions
#' are preserved. Inconsistent conventions are normalized to period starts.
#'
#' @examples
#' monthly <- data.frame(
#'   date = as.Date(c("2020-01-01", "2020-02-01", "2020-04-01")),
#'   value = c(1, 2, 4)
#' )
#'
#' interpolate_series(monthly, frequency = 12, method = "linear")
#' interpolate_series(
#'   monthly,
#'   frequency = 12,
#'   method = "linear",
#'   imputed_col = TRUE
#' )
#'
#' @export
interpolate_series <- function(
  data,
  date_col = "date",
  value_col = "value",
  group_cols = NULL,
  frequency = NULL,
  method = "auto",
  max_gap = NULL,
  imputed_col = FALSE,
  .quiet = FALSE
) {
  .validate_interpolation_input(
    data = data,
    date_col = date_col,
    value_col = value_col,
    group_cols = group_cols,
    frequency = frequency,
    method = method,
    max_gap = max_gap,
    imputed_col = imputed_col,
    .quiet = .quiet
  )

  data <- .as_plain_tibble(data)
  method <- match.arg(method, c("auto", "kalman", "linear", "spline"))

  if (is.null(group_cols)) {
    data_split <- list(data)
  } else {
    data_split <- .split_interpolation_groups(data, group_cols)
  }

  error_call <- rlang::current_env()
  detected <- is.null(frequency)
  if (detected) {
    # Repeated dates distort frequency detection, so they are reported first.
    for (group_data in data_split) {
      .check_duplicated_periods(
        group_data[[date_col]],
        noun = "date",
        call = error_call
      )
    }
    frequency <- .detect_interpolation_frequency(data_split, date_col)
    if (frequency == 252) {
      frequency <- 365
      if (!.quiet) {
        cli::cli_warn(c(
          "Daily observations were interpreted as calendar-daily data.",
          "i" = "Business-day calendars are not supported by {.fn interpolate_series}."
        ))
      }
    } else if (!.quiet) {
      unit <- .interpolation_unit(frequency)
      cli::cli_inform("Auto-detected frequency {frequency} ({.val {unit}}).")
    }
  }

  unfilled <- character()
  results <- lapply(data_split, function(group_data) {
    result <- .complete_interpolation_grid(
      data = group_data,
      date_col = date_col,
      group_cols = group_cols,
      frequency = frequency,
      detected = detected,
      .quiet = .quiet,
      call = error_call
    )

    group_label <- .interpolation_group_label(group_data, group_cols)

    for (column in value_col) {
      filled <- .interpolate_vector(
        x = result[[column]],
        frequency = frequency,
        method = method,
        max_gap = max_gap,
        value_col = column,
        group_label = group_label,
        .quiet = .quiet
      )
      result[[column]] <- filled$value
      if (filled$unfilled) {
        unfilled <<- c(unfilled, paste0(column, group_label))
      }

      if (imputed_col) {
        result[[paste0("imputed_", column)]] <- filled$imputed
      }
    }

    result
  })

  .warn_unfilled_series(unfilled)

  result <- do.call(rbind, results)
  rownames(result) <- NULL
  tibble::as_tibble(result)
}

# One warning for every value column, per group, too sparse to interpolate.
.warn_unfilled_series <- function(unfilled, call = rlang::caller_env()) {
  if (length(unfilled) == 0) {
    return(invisible(NULL))
  }
  shown <- .format_periods(unfilled)
  more <- .more_periods(unfilled)
  cli::cli_warn(
    c(
      "Left {length(unfilled)} series unfilled because {?it has/they have} fewer than two observed values.",
      "x" = "Unfilled: {shown}{more}."
    ),
    call = call
  )
  return(invisible(NULL))
}

.split_interpolation_groups <- function(data, group_cols) {
  keys <- unique(data[group_cols])
  key_order <- do.call(order, unname(keys))
  keys <- keys[key_order, , drop = FALSE]

  lapply(seq_len(nrow(keys)), function(index) {
    keep <- rep(TRUE, nrow(data))
    for (column in group_cols) {
      keep <- keep & data[[column]] == keys[[column]][index]
    }
    data[keep, , drop = FALSE]
  })
}

.validate_interpolation_input <- function(
  data,
  date_col,
  value_col,
  group_cols,
  frequency,
  method,
  max_gap,
  imputed_col,
  .quiet,
  call = rlang::caller_env()
) {
  if (!is.data.frame(data)) {
    cli::cli_abort("{.arg data} must be a data.frame, tibble, or data.table.")
  }
  .check_non_empty(data)

  if (!is.character(date_col) || length(date_col) != 1 || is.na(date_col)) {
    cli::cli_abort("{.arg date_col} must be a single column name.")
  }
  if (!is.character(value_col) || length(value_col) < 1 || anyNA(value_col)) {
    cli::cli_abort("{.arg value_col} must contain at least one column name.")
  }
  if (anyDuplicated(value_col)) {
    cli::cli_abort("{.arg value_col} must not contain duplicate names.")
  }

  required <- unique(c(date_col, value_col, group_cols))
  missing_columns <- setdiff(required, names(data))
  if (length(missing_columns) > 0) {
    cli::cli_abort("Column{?s} not found in data: {.val {missing_columns}}.")
  }

  if (!inherits(data[[date_col]], "Date")) {
    .abort_not_date(data, date_col, call = call)
  }
  if (anyNA(data[[date_col]])) {
    cli::cli_abort("Column {.val {date_col}} must not contain missing values.")
  }

  non_numeric <- value_col[!vapply(data[value_col], .is_numeric_vector, logical(1))]
  if (length(non_numeric) > 0) {
    cli::cli_abort("Column{?s} must be a numeric vector: {.val {non_numeric}}.")
  }

  if (!is.null(group_cols)) {
    if (
      !is.character(group_cols) || length(group_cols) < 1 || anyNA(group_cols)
    ) {
      cli::cli_abort(
        "{.arg group_cols} must be a character vector of column names."
      )
    }
    if (anyDuplicated(group_cols)) {
      cli::cli_abort("{.arg group_cols} must not contain duplicate names.")
    }
    if (any(group_cols %in% c(date_col, value_col))) {
      cli::cli_abort(
        "{.arg group_cols} must be separate from date and value columns."
      )
    }
    if (anyNA(data[group_cols])) {
      cli::cli_abort("Grouping columns must not contain missing values.")
    }
  }

  if (
    !is.character(method) ||
      length(method) != 1 ||
      is.na(method) ||
      !method %in% c("auto", "kalman", "linear", "spline")
  ) {
    cli::cli_abort(
      "{.arg method} must be one of {.val auto}, {.val kalman}, {.val linear}, or {.val spline}."
    )
  }

  if (!is.null(frequency)) {
    .validate_interpolation_frequency(frequency)
  }

  if (!is.null(max_gap)) {
    valid_max_gap <- is.numeric(max_gap) &&
      length(max_gap) == 1 &&
      !is.na(max_gap) &&
      max_gap >= 0 &&
      (is.infinite(max_gap) || max_gap == floor(max_gap))
    if (!valid_max_gap) {
      cli::cli_abort(
        "{.arg max_gap} must be a non-negative integer, {.code Inf}, or {.code NULL}."
      )
    }
  }

  for (argument in c("imputed_col", ".quiet")) {
    value <- get(argument)
    if (!is.logical(value) || length(value) != 1 || is.na(value)) {
      cli::cli_abort(
        "{.arg {argument}} must be a single {.code TRUE} or {.code FALSE}."
      )
    }
  }

  if (imputed_col) {
    flag_columns <- paste0("imputed_", value_col)
    conflicts <- intersect(flag_columns, names(data))
    if (length(conflicts) > 0) {
      cli::cli_abort(
        "Imputation column name{?s} already present: {.val {conflicts}}."
      )
    }
  }

  invisible(NULL)
}

.interpolation_frequencies <- c(1, 2, 4, 12, 52, 365)

.validate_interpolation_frequency <- function(frequency) {
  supported <- .interpolation_frequencies
  if (
    !is.numeric(frequency) ||
      length(frequency) != 1 ||
      is.na(frequency) ||
      !frequency %in% supported
  ) {
    cli::cli_abort(c(
      "{.arg frequency} must be one of {.val {supported}}.",
      "i" = "Business-day frequency 252 is not supported."
    ))
  }
  invisible(NULL)
}

.interpolation_unit <- function(frequency) {
  switch(
    as.character(frequency),
    "1" = "year",
    "2" = "6 months",
    "4" = "quarter",
    "12" = "month",
    "52" = "week",
    "365" = "day"
  )
}

.interpolation_periods <- function(dates, frequency) {
  unit <- .interpolation_unit(frequency)
  if (frequency == 365) {
    return(dates)
  }
  if (frequency == 52) {
    return(lubridate::floor_date(dates, unit = unit, week_start = 1))
  }
  lubridate::floor_date(dates, unit = unit)
}

.period_ends <- function(periods, unit) {
  lubridate::ceiling_date(periods, unit = unit) - lubridate::days(1)
}

.detect_date_convention <- function(dates, periods, frequency) {
  unit <- .interpolation_unit(frequency)

  if (all(dates == periods)) {
    return(list(type = "start"))
  }
  if (all(dates == .period_ends(periods, unit))) {
    return(list(type = "end"))
  }

  if (frequency == 52) {
    offsets <- as.integer(dates - periods)
    if (length(unique(offsets)) == 1) {
      return(list(type = "offset", days = offsets[1]))
    }
  } else if (frequency != 365) {
    month_offset <- lubridate::month(dates) - lubridate::month(periods)
    day <- lubridate::day(dates)
    if (length(unique(month_offset)) == 1 && length(unique(day)) == 1) {
      return(list(
        type = "calendar",
        months = month_offset[1],
        day = day[1]
      ))
    }
  }

  list(type = "start", normalized = TRUE)
}

.apply_date_convention <- function(periods, convention, frequency) {
  unit <- .interpolation_unit(frequency)
  switch(
    convention$type,
    start = periods,
    end = .period_ends(periods, unit),
    offset = periods + lubridate::days(convention$days),
    calendar = {
      months <- periods + lubridate::period(convention$months, units = "month")
      pmin(
        months + lubridate::days(convention$day - 1),
        .period_ends(months, "month")
      )
    }
  )
}

.detect_interpolation_frequency <- function(
  data_split,
  date_col,
  call = rlang::caller_env()
) {
  dates <- lapply(data_split, `[[`, date_col)
  dates <- dates[lengths(dates) >= 2]
  if (length(dates) == 0) {
    cli::cli_abort(
      "Cannot detect the frequency from single observations; supply {.arg frequency}.",
      call = call
    )
  }

  detected <- vapply(
    dates,
    .detect_frequency,
    numeric(1),
    .quiet = TRUE,
    call = call
  )
  # Business-day (252) and calendar-day (365) detections count as daily.
  daily <- detected %in% c(252, 365)
  normalized <- unique(replace(detected, daily, 365))
  supported <- .interpolation_frequencies
  if (!all(normalized %in% supported)) {
    cli::cli_abort(
      c(
        "Cannot detect the frequency from the spacing of the dates.",
        "i" = "Supply {.arg frequency}, one of {.val {supported}}."
      ),
      call = call
    )
  }
  if (length(normalized) > 1) {
    cli::cli_abort(
      c(
        "Groups have different detected frequencies: {sort(normalized)}.",
        "i" = "Supply {.arg frequency} or interpolate the groups separately."
      ),
      call = call
    )
  }

  skips_weekends <- vapply(dates[daily], .skips_weekends, logical(1))
  if (any(skips_weekends)) 252 else normalized
}

# Whether dates span at least one weekend day and observe none of them. Dates
# inside a single working week span none, so they give no sign of a calendar.
.skips_weekends <- function(dates) {
  span <- seq(min(dates), max(dates), by = "day")
  weekends <- span[lubridate::wday(span, week_start = 1) > 5]
  length(weekends) > 0 && !any(weekends %in% dates)
}

# `detected` is the unsupplied frequency that grouped the dates into periods.
.check_duplicated_periods <- function(
  periods,
  noun = "period",
  detected = NULL,
  call = rlang::caller_env()
) {
  duplicated_periods <- sort(unique(periods[duplicated(periods)]))
  if (length(duplicated_periods) == 0) {
    return(invisible(NULL))
  }

  n <- length(duplicated_periods)
  shown <- .format_periods(duplicated_periods)
  more <- .more_periods(duplicated_periods)
  duplicated <- c("x" = "Duplicated: {.val {shown}}{more}")
  if (is.null(detected)) {
    message <- c(
      "Found {n} duplicated {noun}{cli::qty(n)}{?s} in the data.",
      duplicated
    )
  } else {
    unit <- .interpolation_unit(detected)
    message <- c(
      "Auto-detected frequency {detected} ({.val {unit}}) puts different dates in the same period.",
      duplicated,
      "i" = "Supply {.arg frequency} if the series is observed more often."
    )
  }
  cli::cli_abort(
    c(
      message,
      "i" = "If the data contains stacked series, identify them with {.arg group_cols}."
    ),
    call = call
  )
}

.complete_interpolation_grid <- function(
  data,
  date_col,
  group_cols,
  frequency,
  detected,
  .quiet,
  call = rlang::caller_env()
) {
  periods <- .interpolation_periods(data[[date_col]], frequency)
  .check_duplicated_periods(
    periods,
    detected = if (detected) frequency,
    call = call
  )

  convention <- .detect_date_convention(data[[date_col]], periods, frequency)
  if (isTRUE(convention$normalized) && !.quiet) {
    cli::cli_warn(
      "Inconsistent date conventions were normalized to period starts."
    )
  }

  unit <- .interpolation_unit(frequency)
  expected <- seq(min(periods), max(periods), by = unit)
  positions <- match(expected, periods)
  result <- data[positions, , drop = FALSE]
  inserted <- is.na(positions)

  result[[date_col]] <- .apply_date_convention(expected, convention, frequency)
  if (!is.null(group_cols) && any(inserted)) {
    for (column in group_cols) {
      result[[column]][inserted] <- data[[column]][1]
    }
  }

  rownames(result) <- NULL
  tibble::as_tibble(result)
}

.interpolation_group_label <- function(data, group_cols) {
  if (is.null(group_cols)) {
    return("")
  }

  values <- vapply(
    group_cols,
    function(column) {
      paste0(column, "=", as.character(data[[column]][1]))
    },
    character(1)
  )
  paste0(" in group ", paste(values, collapse = ", "))
}

.longest_missing_run <- function(x) {
  runs <- rle(is.na(x))
  if (!any(runs$values)) {
    return(0L)
  }
  max(runs$lengths[runs$values])
}

.interpolate_vector <- function(
  x,
  frequency,
  method,
  max_gap,
  value_col,
  group_label,
  .quiet
) {
  observed <- which(!is.na(x))
  imputed <- rep(FALSE, length(x))
  if (length(observed) < 2) {
    return(list(value = x, imputed = imputed, unfilled = TRUE))
  }

  span <- seq.int(observed[1], observed[length(observed)])
  missing <- span[is.na(x[span])]

  if (length(missing) == 0) {
    return(list(value = x, imputed = imputed, unfilled = FALSE))
  }

  gap_limit <- if (is.null(max_gap)) floor(0.75 * length(span)) else max_gap
  longest_gap <- .longest_missing_run(x[span])
  if (longest_gap > gap_limit) {
    cli::cli_abort(c(
      "Missing gap is too long to interpolate in column {.val {value_col}}{group_label}.",
      "x" = "Longest gap: {longest_gap} periods; maximum allowed: {gap_limit}."
    ))
  }

  missing_share <- length(missing) / length(span)
  if (missing_share > 0.5 && !.quiet) {
    cli::cli_warn(
      "Interpolating {round(100 * missing_share)}% of the observed span in column {.val {value_col}}{group_label}."
    )
  }

  observed_in_span <- which(!is.na(x[span]))
  missing_in_span <- which(is.na(x[span]))
  y <- x[span]

  if (length(unique(y[observed_in_span])) == 1) {
    y[missing_in_span] <- y[observed_in_span[1]]
  } else if (method == "linear") {
    y <- .linear_interpolation(y)
  } else if (method == "spline") {
    y <- .spline_interpolation(y)
  } else {
    # KalmanSmooth() rejects integer input.
    kalman <- tryCatch(
      .kalman_interpolation(as.double(y), frequency),
      error = function(error) error
    )

    if (inherits(kalman, "error")) {
      if (method == "kalman") {
        cli::cli_abort(c(
          "Kalman interpolation failed for column {.val {value_col}}{group_label}.",
          "x" = conditionMessage(kalman)
        ))
      }
      if (!.quiet) {
        cli::cli_warn(c(
          "Kalman interpolation failed for column {.val {value_col}}{group_label}; used linear interpolation.",
          "i" = conditionMessage(kalman)
        ))
      }
      y <- .linear_interpolation(y)
    } else if (isTRUE(attr(kalman, "degenerate")) && method == "auto") {
      if (!.quiet) {
        cli::cli_inform(
          "Kalman level and slope variances are zero for column {.val {value_col}}{group_label}; used linear interpolation."
        )
      }
      y <- .linear_interpolation(y)
    } else {
      if (isTRUE(attr(kalman, "degenerate")) && !.quiet) {
        cli::cli_warn(c(
          "Kalman level and slope variances are zero for column {.val {value_col}}{group_label}.",
          "i" = "The fill follows one fixed trend line and can fall far from neighbouring values.",
          "i" = "Consider {.code method = \"linear\"}."
        ))
      }
      if (!isTRUE(attr(kalman, "converged")) && !.quiet) {
        cli::cli_warn(
          "Kalman model did not converge for column {.val {value_col}}{group_label}; estimates may be unreliable."
        )
      }
      y[missing_in_span] <- kalman[missing_in_span]
    }
  }

  x[span] <- y
  imputed[missing] <- !is.na(x[missing])
  list(value = x, imputed = imputed, unfilled = FALSE)
}

.linear_interpolation <- function(x) {
  observed <- which(!is.na(x))
  missing <- which(is.na(x))
  x[missing] <- stats::approx(
    x = observed,
    y = x[observed],
    xout = missing,
    rule = 1,
    ties = "ordered"
  )$y
  x
}

.spline_interpolation <- function(x) {
  observed <- which(!is.na(x))
  missing <- which(is.na(x))
  x[missing] <- stats::spline(
    x = observed,
    y = x[observed],
    xout = missing,
    method = "fmm",
    ties = "ordered"
  )$y
  x
}

.kalman_interpolation <- function(x, frequency) {
  ts_data <- stats::ts(x, frequency = frequency)
  n_observed <- sum(!is.na(x))
  seasonal <- frequency > 1 && frequency <= 12
  type <- if (seasonal && n_observed >= 2 * frequency) "BSM" else "trend"

  fit <- .fit_structts(ts_data, type)

  smooth <- stats::KalmanSmooth(ts_data, fit$model0, nit = -1L)$smooth
  estimates <- drop(smooth %*% fit$model$Z)
  missing <- is.na(x)

  if (length(estimates) != length(x) || any(!is.finite(estimates[missing]))) {
    stop("KalmanSmooth returned invalid estimates.", call. = FALSE)
  }

  # With no level or slope noise, a trend model fits one global trend line, so
  # fills ignore the observations around each gap. A seasonal model still
  # tracks the season, so its fills stay informative.
  state_variances <- fit$coef[c("level", "slope")]
  degenerate <- type == "trend" &&
    all(state_variances <= 1e-8 * stats::var(x, na.rm = TRUE))

  x[missing] <- estimates[missing]
  attr(x, "converged") <- fit$code == 0
  attr(x, "degenerate") <- degenerate
  x
}

.fit_structts <- function(ts_data, type) {
  suppressWarnings(stats::StructTS(ts_data, type = type))
}
