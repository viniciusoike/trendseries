# trendseries 1.8.0

This submission updates the CRAN version, 1.7.0, and addresses its ERROR on
r-release-windows-x86_64.

## CRAN check ERROR in 1.7.0

One test failed on r-release-windows-x86_64 while running the X-13ARIMA-SEATS
program. The log shows a segmentation fault, which we attribute to X-13.
`trendseries` has no compiled code and calls X-13 through the suggested package
`seasonal`, which runs the `x13binary` executable as a separate process. The R
session survived the fault and completed the remaining tests.

We could not reproduce the crash. The same call succeeded in 480 runs on
GitHub Actions Windows runners with R 4.6.2 and `trendseries` 1.7.0, and the
other CRAN flavors report OK. We have not identified the cause inside X-13.

In this version, no test, example, or vignette loads `seasonal` or runs X-13 on
CRAN. The tests that need it are skipped there and still run in our continuous
integration. The examples of `decompose_series()` and `deseason_series()` that
need it run only in interactive sessions. The error message for a failed X-13
run no longer suggests that the series is too short when the program itself
crashed.

## Changes

- Added `interpolate_series()`, which completes omitted periods and fills
  interior missing values with Kalman, linear, or spline interpolation.
- Added `aggregate_series()`, which summarises series into calendar months,
  quarters, or years.
- Added a `change` argument to `augment_rolling()` and `roll_series()` for log
  changes and plain differences.
- Fixed data-frame functions failing on grouped tibbles once `tsibble` is
  loaded. Frequency detection now asks for `frequency` when two dates have a
  spacing that matches no supported frequency, instead of failing with an
  internal error.

## Test environments

- Local macOS, R 4.5.1
- GitHub Actions: Windows (R release), Ubuntu (R release and devel)
- win-builder: Windows, R 4.6.2 and R-devel (2026-12-23 r91149 ucrt)

## R CMD check results

0 errors | 0 warnings | 1 note

The note comes from the local check. Both win-builder checks returned Status: OK
with no notes.

The note flags URLs hosted on `tfl.gov.uk`, `cepea.org.br`, `bcb.gov.br`,
and `r-universe.dev` as "(possibly) invalid" because these sites return
HTTP 403 to automated clients or drop their connections. The `tfl.gov.uk` and `cepea.org.br` URLs
were noted in the 1.7.0 submission. The `bcb.gov.br` URLs point to the
Central Bank of Brazil's time-series system (SGS) metadata pages and series
search, which cite the sources of several bundled datasets. The
`r-universe.dev` link in the README points to the package's development
builds.

## Reverse dependencies

We checked the one reverse dependency, `realestatebr`, against this version.
It showed no new problems.
