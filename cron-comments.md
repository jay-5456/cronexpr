## Test environments

* Local Windows 11 x64 (build 26300), R 4.6.1 (2026-06-24 ucrt)
* win-builder R-devel (2026-12-26 r91163 ucrt), Windows Server 2022 x64
* win-builder R-release (R 4.6.2, 2026-10-29 ucrt), Windows Server 2022 x64
* win-builder R-oldrelease (R 4.5.3, 2026-03-11 ucrt), Windows Server 2022 x64

## R CMD check results

```
0 errors | 0 warnings | 1 note
```

* `checking CRAN incoming feasibility ... NOTE`
  * `New submission` — This is the first submission of `cronexpr` to CRAN.
* Win-builder (R-devel, R-release, and R-oldrelease) flagged only
  `Possibly misspelled words in DESCRIPTION: Cron, shorthands`, which have been
  resolved in this tarball by single-quoting `'Cron'` in `Title` and using
  `shorthand expressions` in `Description`.
* Local check also reported `Files 'README.md' or 'NEWS.md' cannot be checked
  without 'pandoc' being installed`, which passed cleanly (`OK`) on all three
  win-builder platforms. PDF and HTML manuals, examples, and tests all passed
  (`OK`) on all three win-builder platforms.

## Submission notes

* Pure R package with no compiled code and only `stats` in `Imports` (no
  external package dependencies).
* Provides parsing, validation, plain-English explanation, timestamp matching,
  forward/backward calendar-jumping schedule calculation, window enumeration,
  and schedule comparison for standard five-field cron expressions and `@`
  shorthand expressions.
* Verified with `tests/test-cronexpr.R` covering operators, named
  months/weekdays, Vixie OR vs strict AND modes, leap years (including
  skipping 2100), DST spring-forward transitions, and invalid inputs.
