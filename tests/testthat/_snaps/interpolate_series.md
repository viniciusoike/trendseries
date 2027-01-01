# inconsistent dates are normalized to period starts

    Code
      result <- interpolate_series(data, frequency = 12, method = "linear")
    Condition
      Warning:
      Inconsistent date conventions were normalized to period starts.

# Kalman non-convergence warns and keeps the Kalman estimates

    Code
      result <- interpolate_series(data, frequency = 12, method = method)
    Condition
      Warning:
      Kalman model did not converge for column "value"; estimates may be unreliable.

---

    Code
      result <- interpolate_series(data, frequency = 12, method = method)
    Condition
      Warning:
      Kalman model did not converge for column "value"; estimates may be unreliable.

# auto falls back to linear when Kalman interpolation fails

    Code
      result <- interpolate_series(data, frequency = 12, method = "auto")
    Condition
      Warning:
      Kalman interpolation failed for column "value"; used linear interpolation.
      i forced Kalman failure

---

    Code
      interpolate_series(data, frequency = 12, method = "kalman")
    Condition
      Error in `.interpolate_vector()`:
      ! Kalman interpolation failed for column "value".
      x forced Kalman failure

# the automatic maximum gap is enforced

    Code
      interpolate_series(data, frequency = 12, method = "linear")
    Condition
      Error in `.interpolate_vector()`:
      ! Missing gap is too long to interpolate in column "value".
      x Longest gap: 8 periods; maximum allowed: 7.

---

    Code
      result <- interpolate_series(data, frequency = 12, method = "linear", max_gap = Inf)
    Condition
      Warning:
      Interpolating 80% of the observed span in column "value".

# duplicate periods are rejected and sparse series are left unfilled

    Code
      interpolate_series(duplicates, frequency = 12, method = "linear")
    Condition
      Error in `interpolate_series()`:
      ! Found 1 duplicated period in the data.
      x Duplicated: "2020-01-01"
      i If the data contains stacked series, identify them with `group_cols`.

---

    Code
      result <- interpolate_series(sparse, frequency = 12, method = "linear")
    Condition
      Warning in `interpolate_series()`:
      Left 1 series unfilled because it has fewer than two observed values.
      x Unfilled: value.

# imputation flag conflicts are rejected

    Code
      interpolate_series(data, frequency = 12, method = "linear", imputed_col = TRUE)
    Condition
      Error in `.validate_interpolation_input()`:
      ! Imputation column name already present: "imputed_value".

# frequency detection requires groups to agree

    Code
      interpolate_series(data, group_cols = "id", method = "linear")
    Condition
      Error in `interpolate_series()`:
      ! Groups have different detected frequencies: 4 and 12.
      i Supply `frequency` or interpolate the groups separately.

# daily dates that skip weekends get the business-day warning

    Code
      result <- interpolate_series(business, method = "linear")
    Condition
      Warning:
      Daily observations were interpreted as calendar-daily data.
      i Business-day calendars are not supported by `interpolate_series()`.

# a failed frequency detection says so and asks for frequency

    Code
      interpolate_series(every_other_month, method = "linear")
    Condition
      Error in `interpolate_series()`:
      ! Cannot detect the frequency from the spacing of the dates.
      i Supply `frequency`, one of 1, 2, 4, 12, 52, and 365.

# a detected frequency that merges different dates asks for frequency

    Code
      interpolate_series(sparse_monthly, method = "linear", .quiet = TRUE)
    Condition
      Error in `interpolate_series()`:
      ! Auto-detected frequency 4 ("quarter") puts different dates in the same period.
      x Duplicated: "2020-01-01" and "2021-04-01"
      i Supply `frequency` if the series is observed more often.
      i If the data contains stacked series, identify them with `group_cols`.

# stacked series without group_cols get a group_cols hint

    Code
      interpolate_series(stacked, frequency = 12)
    Condition
      Error in `interpolate_series()`:
      ! Found 4 duplicated periods in the data.
      x Duplicated: "2020-01-01", "2020-03-01", "2020-05-01", and "2020-07-01"
      i If the data contains stacked series, identify them with `group_cols`.

# tsibbles without a Date index get a conversion hint

    Code
      interpolate_series(annual, date_col = "year")
    Condition
      Error in `interpolate_series()`:
      ! Column "year" must be of class Date
      i Only `augment_trends()` and `detrend_series()` accept a tsibble index of another class.
      i Convert it first, e.g. for years `data[["year"]] <- as.Date(paste0(data[["year"]], "-01-01"))`.

