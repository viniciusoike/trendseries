# trendseries 1.8.0

This submission updates the CRAN version, 1.7.0.

## Changes

- Added `interpolate_series()`, which completes omitted periods and fills
  interior missing values with Kalman, linear, or spline interpolation.
- Added `aggregate_series()`, which summarises series into calendar months,
  quarters, or years.
- Added a `change` argument to `augment_rolling()` and `roll_series()` for log
  changes and plain differences.
- Fixed data-frame functions failing on grouped tibbles once `tsibble` is
  loaded, and frequency detection failing on two observations.

## Test environments

- Local macOS, R 4.5.1
- GitHub Actions: Windows (R release), Ubuntu (R release and devel)

## R CMD check results

0 errors | 0 warnings | 1 note

The note flags URLs hosted on `tfl.gov.uk`, `cepea.org.br`, `bcb.gov.br`,
and `r-universe.dev` as "(possibly) invalid" because these sites return
HTTP 403 to automated clients. The URLs are valid and resolve in a browser.
Most cite the original sources of bundled datasets (`transit_london_*`,
`coffee_*`, `vehicles`, `oil_derivatives`), and no alternative canonical URL
exists for them. The `r-universe.dev` link in the README points to the
package's development builds.

## Reverse dependencies

We checked the one reverse dependency, `realestatebr`, against this version.
It showed no new problems.
