# cronexpr 0.1.0

* Initial release with pure-R parsing, validation, plain-English explanation,
  timestamp matching, forward/backward calendar-jumping schedule calculation,
  window enumeration, and schedule comparison for standard five-field cron
  expressions and `@` shorthands.
* Supports both standard Vixie OR semantics and strict AND semantics when
  day-of-month and day-of-week are both restricted.
* Handles leap years and time zone aware DST spring-forward transitions.
