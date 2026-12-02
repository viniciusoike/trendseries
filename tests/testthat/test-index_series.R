test_that("default indexing uses the earliest observed value and preserves rows", {
  data <- data.frame(
    id = c("c", "a", "b"),
    date = as.Date(c("2020-03-31", "2020-01-31", "2020-02-29")),
    value = c(30, NA, 20)
  )

  result <- suppressWarnings(index_series(data))

  expect_s3_class(result, "tbl_df")
  expect_identical(result$id, data$id)
  expect_identical(names(result), c(names(data), "index_value"))
  expect_equal(result$index_value, c(150, NA, 100))
})

test_that("explicit years and date ranges use period means", {
  data <- data.frame(
    date = seq.Date(as.Date("2019-01-01"), as.Date("2020-12-01"), by = "month"),
    value = 1:24
  )

  by_year <- index_series(data, base_period = 2019L)
  by_dates <- index_series(
    data,
    base_period = as.Date(c("2019-01-31", "2019-12-31"))
  )
  two_years <- index_series(data, base_period = c(2020L, 2019L))

  expect_equal(by_year$index_value, by_dates$index_value)
  expect_equal(mean(by_year$index_value[1:12]), 100)
  expect_equal(mean(two_years$index_value), 100)
})

test_that("date matching uses calendar-period resolution and inclusive bounds", {
  data <- data.frame(
    date = as.Date(c("2020-01-31", "2020-02-29", "2020-03-31")),
    value = c(10, 20, 30)
  )

  one_month <- index_series(data, base_period = as.Date("2020-02-01"))
  interval <- index_series(
    data,
    base_period = as.Date(c("2020-03-15", "2020-02-15")),
    base_value = 50
  )

  expect_equal(one_month$index_value, c(50, 100, 150))
  expect_equal(interval$index_value, c(20, 40, 60))
})

test_that("a Date column supplies a separate base period for each group", {
  data <- data.frame(
    date = rep(as.Date(c("2020-01-31", "2020-02-29", "2020-03-31")), 2),
    group = rep(c("a", "b"), each = 3),
    value = c(10, 20, 30, 5, 10, 15),
    base_date = rep(as.Date(c("2020-02-01", "2020-03-01")), each = 3)
  )
  data <- data[c(4, 1, 5, 2, 6, 3), ]

  result <- index_series(
    data,
    group_cols = "group",
    base_period = "base_date",
    .quiet = TRUE
  )

  expect_identical(result$date, data$date)
  expect_identical(result$base_date, data$base_date)
  expect_equal(result$index_value, c(100 / 3, 50, 200 / 3, 100, 100, 150))
})

test_that("a base-date column must be valid and constant within each group", {
  data <- data.frame(
    date = rep(as.Date(c("2020-01-01", "2020-02-01")), 2),
    group = rep(c("a", "b"), each = 2),
    value = c(10, 20, 30, 40),
    base_date = rep(as.Date("2020-01-01"), 4)
  )

  expect_error(
    index_series(data, group_cols = "group", base_period = "absent"),
    "not found"
  )
  expect_error(
    index_series(
      transform(data, base_date = 1:4),
      group_cols = "group",
      base_period = "base_date"
    ),
    "Date"
  )
  data$base_date[2] <- as.Date("2020-02-01")
  expect_error(
    index_series(data, group_cols = "group", base_period = "base_date"),
    "group = a"
  )
  data$base_date[2] <- NA
  expect_error(
    index_series(data, group_cols = "group", base_period = "base_date"),
    "missing"
  )
})

test_that("default indexing warns when a leading missing value moves the base", {
  data <- data.frame(
    date = rep(as.Date(c("2020-01-01", "2020-02-01")), 2),
    group = rep(c("a", "b"), each = 2),
    value = c(NA, 100, 50, 60)
  )
  warnings <- character()

  result <- withCallingHandlers(
    index_series(data, group_cols = "group", .quiet = TRUE),
    warning = function(cnd) {
      warnings <<- c(warnings, conditionMessage(cnd))
      invokeRestart("muffleWarning")
    }
  )

  expect_equal(result$index_value, c(NA, 100, 100, 120))
  expect_length(warnings, 1)
  expect_match(warnings, "group = a")
  expect_match(warnings, "2020-01-01")
  expect_match(warnings, "2020-02-01")
})

test_that("base-shift warnings identify the affected value column", {
  data <- data.frame(
    date = as.Date(c("2020-02-01", "2020-01-01", "2020-03-01")),
    sales = c(20, NA, 30),
    stock = c(2, 1, NA)
  )
  warnings <- character()

  result <- withCallingHandlers(
    index_series(data, value_col = c("sales", "stock"), .quiet = TRUE),
    warning = function(cnd) {
      warnings <<- c(warnings, conditionMessage(cnd))
      invokeRestart("muffleWarning")
    }
  )

  expect_length(warnings, 1)
  expect_match(warnings, "sales")
  expect_equal(result$index_sales, c(100, NA, 150))
  expect_equal(result$index_stock, c(200, 100, NA))
})

test_that("groups and multiple values receive independent references", {
  data <- data.frame(
    group = rep(c("a", "b"), each = 2),
    date = rep(as.Date(c("2020-01-01", "2020-02-01")), 2),
    sales = c(10, 20, 100, 300),
    stock = c(5, 10, 20, 10)
  )

  result <- index_series(
    data,
    value_col = c("sales", "stock"),
    group_cols = "group",
    suffix = "base"
  )

  expect_equal(result$index_sales_base, c(100, 200, 100, 300))
  expect_equal(result$index_stock_base, c(100, 200, 100, 50))
})

test_that("missing group values receive their own reference", {
  data <- data.frame(
    group = c("a", "a", NA, NA),
    date = rep(as.Date(c("2020-01-01", "2020-02-01")), 2),
    value = c(10, 20, 5, 15)
  )

  result <- index_series(data, group_cols = "group")

  expect_equal(result$index_value, c(100, 200, 100, 300))
})

test_that("missing base observations follow na_rm", {
  data <- data.frame(
    date = seq.Date(as.Date("2019-01-01"), as.Date("2020-12-01"), by = "month"),
    value = c(1:5, NA, 7:24)
  )
  data$value[20] <- NA

  expect_error(index_series(data, base_period = 2019L), "missing values")
  result <- index_series(data, base_period = 2019L, na_rm = TRUE)

  expect_equal(mean(result$index_value[1:12], na.rm = TRUE), 100)
  expect_equal(result$index_value[18], 18 / mean(c(1:5, 7:12)) * 100)
  expect_identical(result$index_value[20], NA_real_)
})

test_that("quiet controls frequency-detection messages", {
  data <- data.frame(
    date = seq.Date(as.Date("2019-01-01"), as.Date("2019-12-01"), by = "month"),
    value = seq_len(12)
  )

  expect_message(index_series(data, base_period = 2019), "Auto-detected")
  expect_no_message(index_series(data, base_period = 2019, .quiet = TRUE))
})

test_that("coverage warnings are issued once per group, not per value", {
  data <- data.frame(
    group = rep(c("a", "b"), each = 6),
    date = rep(
      seq.Date(as.Date("2019-07-01"), by = "month", length.out = 6),
      2
    ),
    value = seq_len(12),
    other = seq_len(12) * 2
  )
  warnings <- character()

  withCallingHandlers(
    index_series(
      data,
      value_col = c("value", "other"),
      group_cols = "group",
      base_period = 2019,
      .quiet = TRUE
    ),
    warning = function(cnd) {
      warnings <<- c(warnings, conditionMessage(cnd))
      invokeRestart("muffleWarning")
    }
  )

  expect_length(warnings, 2)
})

test_that("default references must be observed and non-zero", {
  dates <- as.Date(c("2020-01-01", "2020-02-01"))

  expect_error(
    index_series(data.frame(date = dates, value = c(NA_real_, NA_real_))),
    "no observed reference"
  )
  expect_error(
    index_series(data.frame(date = dates, value = c(0, 1))),
    "finite and non-zero"
  )
})

test_that("incomplete and unusable bases are reported", {
  partial <- data.frame(
    date = seq.Date(as.Date("2019-07-01"), as.Date("2020-06-01"), by = "month"),
    value = seq_len(12)
  )
  empty <- transform(partial, value = NA_real_)
  zero <- transform(partial, value = c(rep(0, 6), 1:6))

  expect_warning(index_series(partial, base_period = 2019L), "incomplete")
  expect_error(index_series(partial, base_period = 2018L), "no observations")
  expect_error(
    suppressWarnings(index_series(empty, base_period = 2019L)),
    "only missing"
  )
  expect_error(
    suppressWarnings(index_series(zero, base_period = 2019L)),
    "finite and non-zero"
  )
})

test_that("duplicate dates suggest grouping and names are not overwritten", {
  duplicated <- data.frame(
    date = as.Date(c("2020-01-01", "2020-01-01")),
    value = 1:2
  )
  conflict <- data.frame(
    date = as.Date(c("2020-01-01", "2020-02-01")),
    value = 1:2,
    index_value = 3:4
  )

  expect_error(index_series(duplicated), "group_cols")
  expect_warning(result <- index_series(conflict), "already exists")
  expect_identical(result$index_value, conflict$index_value)
  expect_equal(result$index_value_1, c(100, 200))
})

test_that("invalid arguments are rejected", {
  data <- data.frame(date = as.Date(c("2020-01-01", "2020-02-01")), value = 1:2)

  expect_error(index_series(data, date_col = "missing"), "not found")
  expect_error(index_series(data, value_col = character()), "non-empty")
  expect_error(index_series(data, group_cols = "missing"), "not found")
  expect_error(index_series(data, base_period = 2020.5), "four-digit integers")
  expect_error(index_series(data, base_value = 0), "positive")
  expect_error(index_series(data, na_rm = NA), "non-missing logical")
  expect_error(
    index_series(data, suffix = NA_character_),
    "non-missing character"
  )
  expect_error(
    index_series(data[1, ], base_period = 2020),
    "at least two dated observations"
  )
})

test_that("grouped bases use each series calendar", {
  monthly <- data.frame(
    date = seq(as.Date("2020-01-01"), by = "month", length.out = 12),
    value = 1:12,
    group = "a"
  )
  shifted <- transform(monthly, date = date + 1, group = "b")
  quarterly <- data.frame(
    date = seq(as.Date("2020-01-01"), by = "quarter", length.out = 4),
    value = 10:13,
    group = "c"
  )
  data <- rbind(monthly, shifted, quarterly)
  result <- index_series(
    data,
    group_cols = "group",
    base_period = as.Date("2020-02-15"),
    .quiet = TRUE
  )
  expect_identical(result$date, data$date)
  expect_equal(
    result$index_value,
    c((1:12) / 2 * 100, (1:12) / 2 * 100, (10:13) / 10 * 100)
  )
  expect_snapshot(
    error = TRUE,
    index_series(
      rbind(monthly, quarterly[1, ]),
      group_cols = "group",
      base_period = 2020,
      .quiet = TRUE
    )
  )
})


test_that("group labels cannot merge distinct series", {
  data <- data.frame(
    date = as.Date(c("2020-02-01", "2020-01-01", "2020-02-01", "2020-01-01")),
    value = c(200, 10, 20, 100),
    region = c("a", "a.b", "a.b", "a"),
    sector = c("b.c", "c", "c", "b.c")
  )
  result <- index_series(data, group_cols = c("region", "sector"))
  expect_identical(result$date, data$date)
  expect_equal(result$index_value, c(200, 100, 200, 100))

  renamed <- data
  names(renamed)[3:4] <- c("decreasing", "sep")
  result <- index_series(renamed, group_cols = c("decreasing", "sep"))
  expect_equal(result$index_value, c(200, 100, 200, 100))

  data$region <- factor(c(NA, "NA", "NA", NA), levels = c("unused", "NA"))
  result <- index_series(data, group_cols = "region")
  expect_identical(result$region, data$region)
  expect_equal(result$index_value, c(200, 100, 200, 100))
  expect_equal(anyDuplicated(names(.index_group_indices(data, "region"))), 0L)
})

test_that("group processing retains factor-level order and missing groups", {
  data <- data.frame(
    group = factor(c("a", NA, "z", "a"), levels = c("z", "unused", "a"))
  )
  expect_identical(
    unname(.index_group_indices(data, "group")),
    list(3L, c(1L, 4L), 2L)
  )
})

test_that("a grouped tibble is indexed like a plain data frame", {
  skip_if_not_installed("dplyr")
  data <- data.frame(
    date = rep(as.Date(c("2020-01-01", "2020-02-01")), 2),
    group = rep(c("a", "b"), each = 2),
    value = c(10, 20, 5, 10)
  )

  expected <- index_series(data, group_cols = "group")
  grouped <- index_series(dplyr::group_by(data, group), group_cols = "group")

  expect_identical(grouped, expected)
  expect_snapshot(error = TRUE, index_series(data, value_col = "price"))
})

test_that("an unidentifiable frequency gives advice index_series() can follow", {
  data <- data.frame(
    date = as.Date(c("2020-01-01", "2020-03-01")),
    value = c(100, 110)
  )

  error <- expect_error(
    index_series(data, base_period = as.Date("2020-01-01")),
    "frequency"
  )
  expect_no_match(conditionMessage(error), "Supply")
})

test_that("index_series() rejects matrix value columns", {
  data <- data.frame(
    date = seq(as.Date("2020-01-01"), by = "month", length.out = 3)
  )
  data$value <- cbind(1:3, 10:12)

  expect_error(index_series(data), "must be a numeric vector")
})
