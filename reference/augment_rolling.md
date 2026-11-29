# Add rolling aggregation columns to a data frame

Pipe-friendly companion to
[`augment_trends()`](https://viniciusoike.github.io/trendseries/reference/augment_trends.md)
for rolling and year-to-date aggregations: 12-month accumulated totals,
compounded rates of change, rolling volatility, and so on. Columns are
prefixed `roll_` rather than `trend_`, because these are aggregations of
the series and not estimates of its trend.

## Usage

``` r
augment_rolling(
  data,
  date_col = "date",
  value_col = "value",
  group_cols = NULL,
  stats = "sum",
  window = NULL,
  frequency = NULL,
  align = "right",
  percent = FALSE,
  na_rm = FALSE,
  change = c("ratio", "log", "difference"),
  suffix = NULL,
  .quiet = FALSE
)
```

## Arguments

- data:

  A `data.frame`, `tibble`, or `data.table` containing the time series
  data.

- date_col:

  Name of the date column. Defaults to `"date"`. Must be of class
  `Date`.

- value_col:

  Name of the value column(s). Defaults to `"value"`. Must be `numeric`.
  A character vector of length \> 1 is accepted; aggregations are
  computed for each column and named `roll_{stat}_{window}_{col}`.

- group_cols:

  Optional grouping variables for multiple time series. Can be a
  character vector of column names.

- stats:

  Character vector of rolling statistics. Options: `"sum"` (rolling
  total of flows), `"chain"` (compound accumulation of rates,
  `prod(1 + r) - 1`), `"change"` (change of a level over `window`
  periods, `x[t] / x[t - window] - 1` by default; see `change`),
  `"mean"`, `"sd"`, `"min"`, `"max"`. Default is `"sum"`.

- window:

  Window length in periods, or the lag for `"change"`. If `NULL`,
  defaults to the detected frequency (12 for monthly, 4 for quarterly).
  A numeric vector adds one column per window value. Alternatively, the
  string `"ytd"` computes an expanding year-to-date accumulation that
  resets each January (or Q1), and `"all"` an expanding accumulation
  from the first observation. Numeric and character windows cannot be
  mixed in one call, and `"change"` needs a numeric window.

- frequency:

  The frequency of the series. Supports values from 1 (annual) to 365
  (daily). Auto-detected if not specified.

- align:

  Alignment of the window relative to the output position: `"right"`
  (default), `"center"`, or `"left"`. Ignored by `"change"` and by the
  expanding windows `"ytd"` and `"all"`. An even window has no exact
  centre; see
  [`roll_series()`](https://viniciusoike.github.io/trendseries/reference/roll_series.md)
  for how each statistic handles that.

- percent:

  Only used by `stats = "chain"` and `stats = "change"`. For `"chain"`,
  if `FALSE` (default), rates are assumed to be decimals (0.005 for
  0.5%). If `TRUE`, rates are assumed to be percentages (0.5 for 0.5%)
  and the result is returned in percent. For `"change"`, `TRUE` returns
  the change in percent instead of as a decimal, except for
  `change = "difference"`.

- na_rm:

  If `TRUE`, missing values are ignored within each window. The default
  `FALSE` propagates `NA`, so an incomplete window yields `NA`. A window
  holding no observed values yields `NA` either way, as does a window
  holding one value for `"sd"`. For even centered means, observed
  weights are renormalized under `na_rm = TRUE`; boundary padding is
  kept. `"change"` ignores it: a missing value at either end yields
  `NA`.

- change:

  How `"change"` compares each value with the one `window` periods
  earlier. `"ratio"` (default) gives the relative change,
  `x[t] / x[t - window] - 1`. `"log"` gives the log change,
  `log(x[t]) - log(x[t - window])`, which adds up over consecutive
  periods; zero and negative values yield `NA` with a warning.
  `"difference"` gives `x[t] - x[t - window]` in the units of the
  series, the usual choice for a series already in percent, such as an
  interest rate or an unemployment rate; `percent` is ignored. Only read
  by `stats = "change"`.

- suffix:

  Optional suffix appended to the generated column names.

- .quiet:

  If `TRUE`, suppress informational messages.

## Value

A tibble with the original data plus rolling columns named
`roll_{stat}_{window}` (e.g. `roll_sum_12`, `roll_chain_ytd`,
`roll_change_12`), with `_{suffix}` appended when `suffix` is supplied.
Rows come back in the order they were supplied in.

## Details

Use `"sum"` for flows measured in levels and `"chain"` for series that
are already rates of change. Summing monthly inflation rates
approximates the 12-month accumulation but is not equal to it; `"chain"`
compounds them correctly. `"change"` turns a level into its rate of
change, matching each date with the one `window` periods earlier rather
than the row `window` positions above. See
[`roll_series()`](https://viniciusoike.github.io/trendseries/reference/roll_series.md)
for the underlying computation.

`"mean"` overlaps with the simple moving average available through
`augment_trends(methods = "ma")`. The two differ in defaults rather than
in substance: rolling aggregations default to right alignment, while the
moving average trend defaults to centred alignment. Given the same
window and alignment they agree, including the 2xN correction for even
centred windows.

Rows whose value is `NA` are kept in place, so window positions stay
aligned with the calendar; `na_rm` then decides whether such a window
yields `NA` or is computed from the observations that are present.
Unlike
[`augment_trends()`](https://viniciusoike.github.io/trendseries/reference/augment_trends.md),
which rejects gaps inside the observed range, a rolling window has
well-defined local behaviour for a gap, so these functions accept one. A
period that is absent from the data altogether cannot be positioned, so
it raises an error rather than shifting later observations — add the
missing rows with an `NA` value first.

## See also

[`roll_series()`](https://viniciusoike.github.io/trendseries/reference/roll_series.md)
for the time series interface,
[`augment_trends()`](https://viniciusoike.github.io/trendseries/reference/augment_trends.md)
for trend estimation.

## Examples

``` r
# 12-month accumulated vehicle production
vehicles |> augment_rolling(value_col = "production", window = 12)
#> Auto-detected monthly (12 obs/year)
#> Computing 12-period rolling sum with right alignment
#> # A tibble: 539 × 3
#>    date       production roll_sum_12
#>    <date>          <dbl>       <dbl>
#>  1 1981-02-01      65251          NA
#>  2 1981-03-01      64065          NA
#>  3 1981-04-01      69042          NA
#>  4 1981-05-01      62966          NA
#>  5 1981-06-01      61271          NA
#>  6 1981-07-01      60824          NA
#>  7 1981-08-01      63871          NA
#>  8 1981-09-01      64828          NA
#>  9 1981-10-01      63211          NA
#> 10 1981-11-01      61129          NA
#> # ℹ 529 more rows

# Several windows at once
vehicles |>
  tail(60) |>
  augment_rolling(value_col = "production", window = c(3, 6, 12))
#> Auto-detected monthly (12 obs/year)
#> Computing 3-period rolling sum with right alignment
#> Computing 6-period rolling sum with right alignment
#> Computing 12-period rolling sum with right alignment
#> # A tibble: 60 × 5
#>    date       production roll_sum_3 roll_sum_6 roll_sum_12
#>    <date>          <dbl>      <dbl>      <dbl>       <dbl>
#>  1 2021-01-01     180904         NA         NA          NA
#>  2 2021-02-01     186718         NA         NA          NA
#>  3 2021-03-01     208801     576423         NA          NA
#>  4 2021-04-01     191853     587372         NA          NA
#>  5 2021-05-01     206221     606875         NA          NA
#>  6 2021-06-01     191571     589645    1166068          NA
#>  7 2021-07-01     174739     572531    1159903          NA
#>  8 2021-08-01     178900     545210    1152085          NA
#>  9 2021-09-01     156803     510442    1100087          NA
#> 10 2021-10-01     170178     505881    1078412          NA
#> # ℹ 50 more rows

# Rolling mean and volatility side by side
ibcbr |>
  augment_rolling(value_col = "index", stats = c("mean", "sd"), window = 12)
#> Auto-detected monthly (12 obs/year)
#> Computing 12-period rolling mean with right alignment
#> Computing 12-period rolling sd with right alignment
#> # A tibble: 276 × 4
#>    date       index roll_mean_12 roll_sd_12
#>    <date>     <dbl>        <dbl>      <dbl>
#>  1 2003-01-01  67.1           NA         NA
#>  2 2003-02-01  68.8           NA         NA
#>  3 2003-03-01  72.2           NA         NA
#>  4 2003-04-01  71.3           NA         NA
#>  5 2003-05-01  70.0           NA         NA
#>  6 2003-06-01  68.8           NA         NA
#>  7 2003-07-01  71.9           NA         NA
#>  8 2003-08-01  70.8           NA         NA
#>  9 2003-09-01  71.8           NA         NA
#> 10 2003-10-01  73.3           NA         NA
#> # ℹ 266 more rows

# Year-to-date accumulation, resetting each January
vehicles |> augment_rolling(value_col = "production", window = "ytd")
#> Auto-detected monthly (12 obs/year)
#> Warning: Series starts at month 2, so the first year is incomplete.
#> ℹ Its year-to-date values accumulate from month 2 onwards, not from the start
#>   of the year.
#> ℹ They are not comparable with later years.
#> Computing year-to-date sum
#> # A tibble: 539 × 3
#>    date       production roll_sum_ytd
#>    <date>          <dbl>        <dbl>
#>  1 1981-02-01      65251        65251
#>  2 1981-03-01      64065       129316
#>  3 1981-04-01      69042       198358
#>  4 1981-05-01      62966       261324
#>  5 1981-06-01      61271       322595
#>  6 1981-07-01      60824       383419
#>  7 1981-08-01      63871       447290
#>  8 1981-09-01      64828       512118
#>  9 1981-10-01      63211       575329
#> 10 1981-11-01      61129       636458
#> # ℹ 529 more rows

# 12-month change of an index, in percent
ibcbr |>
  augment_rolling(value_col = "index", stats = "change", percent = TRUE)
#> Auto-detected monthly (12 obs/year)
#> Computing 12-period change
#> # A tibble: 276 × 3
#>    date       index roll_change_12
#>    <date>     <dbl>          <dbl>
#>  1 2003-01-01  67.1             NA
#>  2 2003-02-01  68.8             NA
#>  3 2003-03-01  72.2             NA
#>  4 2003-04-01  71.3             NA
#>  5 2003-05-01  70.0             NA
#>  6 2003-06-01  68.8             NA
#>  7 2003-07-01  71.9             NA
#>  8 2003-08-01  70.8             NA
#>  9 2003-09-01  71.8             NA
#> 10 2003-10-01  73.3             NA
#> # ℹ 266 more rows

# Grouped series
retail_volume |>
  augment_rolling(group_cols = "name_series", window = 12)
#> Auto-detected monthly (12 obs/year)
#> Computing 1 statistic for 9 groups:
#> ℹ Statistics: "sum"
#> ℹ Groups: "alcoholic-drinks-other-beverages-and-tobacco",
#>   "all-retailing-excluding-automotive-fuel",
#>   "all-retailing-including-automotive-fuel",
#>   "books-newspapers-and-periodicals", "clothing",
#>   "computers-and-telecomms-equipment", "electrical-household-appliances",
#>   "household-goods-stores", and
#>   "pharmaceutical-medical-cosmetic-and-toilet-goods"
#> # A tibble: 4,113 × 4
#>    date       name_series                                      value roll_sum_12
#>    <date>     <chr>                                            <dbl>       <dbl>
#>  1 1988-01-01 household-goods-stores                            69            NA
#>  2 1988-01-01 computers-and-telecomms-equipment                 25.9          NA
#>  3 1988-01-01 electrical-household-appliances                   43.6          NA
#>  4 1988-01-01 pharmaceutical-medical-cosmetic-and-toilet-goods  43.4          NA
#>  5 1988-01-01 books-newspapers-and-periodicals                 270.           NA
#>  6 1988-01-01 alcoholic-drinks-other-beverages-and-tobacco     400.           NA
#>  7 1988-01-01 all-retailing-including-automotive-fuel           NA            NA
#>  8 1988-01-01 all-retailing-excluding-automotive-fuel           49            NA
#>  9 1988-01-01 clothing                                          31.7          NA
#> 10 1988-02-01 all-retailing-including-automotive-fuel           NA            NA
#> # ℹ 4,103 more rows
```
