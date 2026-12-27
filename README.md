# cronexpr

A pure-R, zero-dependency toolkit for parsing, validating, explaining, matching,
comparing, and evaluating standard five-field cron expressions and `@`
shorthands (`@yearly`, `@annually`, `@monthly`, `@weekly`, `@daily`,
`@midnight`, `@hourly`).

## Features

- **Parse & validate:** `cron_parse()`, `cron_valid()`, with `print()`,
  `format()`, and `as.character()` methods for `cronexpr` objects.
- **Explain:** `cron_explain()` turns cron strings into plain-English
  descriptions.
- **Evaluate & schedule:** `cron_matches()`, `cron_next()`, `cron_prev()`, and
  `cron_seq()` using a calendar-jumping search across years, months, days,
  hours, and minutes.
- **Compare:** `cron_compare()` compares two schedules over a time window,
  reporting run counts, overlaps, differences, and equivalence.
- **Semantics & safety:** Supports both standard Vixie OR mode and strict AND
  mode for restricted day-of-month/day-of-week fields, leap years, and DST
  spring-forward transitions.

## Installation

Once on CRAN:

```r
install.packages("cronexpr")
```

Or install the development version from GitHub:

```r
# install.packages("remotes")
remotes::install_github("jay-5456/cronexpr")
```

## Quick Example

```r
library(cronexpr)

expr <- cron_parse("*/15 9-17 * * MON-FRI")
cron_explain(expr)

start <- as.POSIXct("2026-01-01 00:00:00", tz = "UTC")
cron_next(expr, from = start, n = 5)
cron_prev(expr, from = as.POSIXct("2026-01-05 12:00:00", tz = "UTC"), n = 3)

# Strict AND mode (Friday the 13th)
cron_next("0 9 13 * FRI", from = start, n = 3, match_mode = "and")

# Compare two schedules over January 2026
cron_compare(
  "0 9 * * MON-FRI",
  "0 9 * * 1,3,5",
  from = start,
  to = as.POSIXct("2026-01-31 23:59:59", tz = "UTC")
)
```
