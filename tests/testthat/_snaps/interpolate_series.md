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
      Error in `.complete_interpolation_grid()`:
      ! Found 1 duplicated period in the data.
      x Duplicated: "2020-01-01"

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

