## R CMD check results

Local check (`R CMD check --as-cran --no-manual cronexpr_0.1.0.tar.gz`,
R 4.6.1 on Windows 11 x64):

0 errors | 0 warnings | 1 note

* Offline check note: unable to verify system clock without network access.
* Re-run with Win-Builder (R-release and R-devel) and online `--as-cran`
  before uploading to CRAN; the only expected note for a first submission is
  `New submission`.

## Submission notes

* This is a new submission.
* Pure R package with no compiled code and only `stats` in `Imports` (no
  external package dependencies).
* Provides parsing, validation, plain-English explanation, timestamp matching,
  forward/backward calendar-jumping schedule calculation, window enumeration,
  and schedule comparison for standard five-field cron expressions and `@`
  shorthands.
* Verified with `tests/test-cronexpr.R` covering operators, named
  months/weekdays, Vixie OR vs strict AND modes, leap years (including
  skipping 2100), DST spring-forward transitions, and invalid inputs.
