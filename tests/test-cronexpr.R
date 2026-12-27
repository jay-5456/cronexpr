library(cronexpr)

expect_error <- function(expr, pattern = NULL) {
  err <- tryCatch(
    {
      force(expr)
      NULL
    },
    error = function(e) e
  )
  if (is.null(err)) {
    stop("Expected an error, but none was raised.", call. = FALSE)
  }
  if (!is.null(pattern) && !grepl(pattern, conditionMessage(err), ignore.case = TRUE)) {
    stop(
      sprintf("Error message '%s' did not match pattern '%s'.", conditionMessage(err), pattern),
      call. = FALSE
    )
  }
  invisible(TRUE)
}

expect_warning <- function(expr, pattern = NULL) {
  warned <- FALSE
  msg <- ""
  withCallingHandlers(
    force(expr),
    warning = function(w) {
      warned <<- TRUE
      msg <<- conditionMessage(w)
      invokeRestart("muffleWarning")
    }
  )
  if (!warned) {
    stop("Expected a warning, but none was raised.", call. = FALSE)
  }
  if (!is.null(pattern) && !grepl(pattern, msg, ignore.case = TRUE)) {
    stop(sprintf("Warning '%s' did not match pattern '%s'.", msg, pattern), call. = FALSE)
  }
  invisible(TRUE)
}

# --- Parsing & canonicalization ---
p <- cron_parse("*/15 9-17 * jan-mar mon-fri")
stopifnot(inherits(p, "cronexpr"))
stopifnot(identical(p$minute, c(0L, 15L, 30L, 45L)))
stopifnot(identical(p$hour, 9L:17L))
stopifnot(identical(p$dom, 1L:31L))
stopifnot(identical(p$month, 1L:3L))
stopifnot(identical(p$dow, 1L:5L))
stopifnot(isTRUE(p$dom_star))
stopifnot(isFALSE(p$dow_star))
stopifnot(identical(format(p), "0,15,30,45 9-17 * 1-3 1-5"))
stopifnot(identical(as.character(p), format(p)))

# Capture print output
printed <- paste(capture.output(print(p)), collapse = "\n")
stopifnot(grepl("<cronexpr>", printed))
stopifnot(grepl("match_mode: vixie", printed))

# Idempotent parsing & mode override
p2 <- cron_parse(p)
stopifnot(identical(p2$match_mode, "vixie"))
p3 <- cron_parse(p, match_mode = "and")
stopifnot(identical(p3$match_mode, "and"))

# Sunday 0 and 7 equivalence
stopifnot(identical(cron_parse("0 0 * * 7")$dow, 0L))
stopifnot(identical(cron_parse("0 0 * * SUN")$dow, 0L))
stopifnot(identical(cron_parse("0 0 * * 5-7")$dow, c(0L, 5L, 6L)))
stopifnot(identical(cron_parse("0 0 * * 7/2")$dow, c(0L, 2L, 4L, 6L)))

# n/s step syntax (POSIX/Vixie)
stopifnot(identical(cron_parse("5/15 * * * *")$minute, c(5L, 20L, 35L, 50L)))
stopifnot(identical(cron_parse("0-10/3 * * * *")$minute, c(0L, 3L, 6L, 9L)))

# Shorthands
stopifnot(identical(format(cron_parse("@yearly")), "0 0 1 1 *"))
stopifnot(identical(format(cron_parse("@annually")), "0 0 1 1 *"))
stopifnot(identical(format(cron_parse("@monthly")), "0 0 1 * *"))
stopifnot(identical(format(cron_parse("@weekly")), "0 0 * * 0"))
stopifnot(identical(format(cron_parse("@daily")), "0 0 * * *"))
stopifnot(identical(format(cron_parse("@midnight")), "0 0 * * *"))
stopifnot(identical(format(cron_parse("@hourly")), "0 * * * *"))
stopifnot(identical(format(cron_parse("  @DAILY  ")), "0 0 * * *"))

# --- Validation ---
vals <- cron_valid(c(
  "0 9 * * 1-5",
  "@weekly",
  "*/5 0-23 1,15 JAN-DEC MON,WED,FRI",
  "60 * * * *",
  "* 24 * * *",
  "* * 0 * *",
  "* * 32 * *",
  "* * * 13 *",
  "* * * * 8",
  "5-2 * * * *",
  "*/0 * * * *",
  "*/abc * * * *",
  "0 9 * *",
  "0 9 * * * *",
  "",
  "1,,2 * * * *",
  "1/2/3 * * * *",
  NA_character_
))
stopifnot(identical(
  vals,
  c(TRUE, TRUE, TRUE, rep(FALSE, 15L))
))
stopifnot(identical(cron_valid(character(0L)), logical(0L)))
stopifnot(identical(cron_valid(c(1, 2)), c(FALSE, FALSE)))

expect_error(cron_parse(NA_character_), "character string")
expect_error(cron_parse(c("0 0 * * *", "0 1 * * *")), "single")
expect_error(cron_parse(""), "empty")
expect_error(cron_parse("0 0 * *"), "5 space-separated")
expect_error(cron_parse("10-5 * * * *"), "exceeds end")
expect_error(cron_next(cron_parse("0 0 30 2 *"), as.POSIXct("2026-01-01 00:00:00", tz = "UTC")), "never match")

# --- Matching ---
ts <- as.POSIXct(
  c(
    "2026-01-05 09:00:00",  # Monday
    "2026-01-05 09:15:30",  # Monday, non-zero seconds
    "2026-01-05 18:00:00",  # Monday, hour 18
    "2026-01-04 09:00:00",  # Sunday
    NA
  ),
  tz = "UTC"
)
stopifnot(identical(
  cron_matches("*/15 9-17 * * MON-FRI", ts),
  c(TRUE, TRUE, FALSE, FALSE, NA)
))
stopifnot(identical(
  cron_matches("*/15 9-17 * * MON-FRI", ts, exact_second = TRUE),
  c(TRUE, FALSE, FALSE, FALSE, NA)
))
stopifnot(identical(cron_matches("* * * * *", as.POSIXct(numeric(0L), origin = "1970-01-01", tz = "UTC")), logical(0L)))

# Vixie OR vs AND semantics on Friday the 13th (2026-02-13 is a Friday)
d_check <- as.POSIXct(
  c("2026-02-13 09:00:00", "2026-02-06 09:00:00", "2026-01-13 09:00:00", "2026-01-14 09:00:00"),
  tz = "UTC"
)
stopifnot(identical(
  cron_matches("0 9 13 * FRI", d_check, match_mode = "vixie"),
  c(TRUE, TRUE, TRUE, FALSE)
))
stopifnot(identical(
  cron_matches("0 9 13 * FRI", d_check, match_mode = "and"),
  c(TRUE, FALSE, FALSE, FALSE)
))

# --- cron_next ---
start <- as.POSIXct("2026-01-01 00:00:00", tz = "UTC") # Thursday
nx <- cron_next("0 9 * * MON-FRI", from = start, n = 4)
stopifnot(identical(
  format(nx, "%Y-%m-%d %H:%M:%S", tz = "UTC"),
  c(
    "2026-01-01 09:00:00",
    "2026-01-02 09:00:00",
    "2026-01-05 09:00:00",
    "2026-01-06 09:00:00"
  )
))

# Inclusive vs exclusive
exact_t <- as.POSIXct("2026-01-01 09:00:00", tz = "UTC")
stopifnot(identical(
  format(cron_next("0 9 * * *", from = exact_t, inclusive = FALSE), "%Y-%m-%d %H:%M", tz = "UTC"),
  "2026-01-02 09:00"
))
stopifnot(identical(
  format(cron_next("0 9 * * *", from = exact_t, inclusive = TRUE), "%Y-%m-%d %H:%M", tz = "UTC"),
  "2026-01-01 09:00"
))
exact_s <- as.POSIXct("2026-01-01 09:00:01", tz = "UTC")
stopifnot(identical(
  format(cron_next("0 9 * * *", from = exact_s, inclusive = TRUE), "%Y-%m-%d %H:%M", tz = "UTC"),
  "2026-01-02 09:00"
))

# Friday the 13th in AND mode (in 2026: Feb 13, Mar 13, Nov 13)
f13 <- cron_next("0 9 13 * FRI", from = start, n = 3, match_mode = "and")
stopifnot(identical(
  format(f13, "%Y-%m-%d %H:%M", tz = "UTC"),
  c("2026-02-13 09:00", "2026-03-13 09:00", "2026-11-13 09:00")
))

# Leap year handling including non-leap century year 2100
lp <- cron_next("0 0 29 2 *", from = as.POSIXct("2096-03-01 00:00:00", tz = "UTC"), n = 1)
stopifnot(identical(format(lp, "%Y-%m-%d %H:%M", tz = "UTC"), "2104-02-29 00:00"))

# Year rollover
yr <- cron_next("0 0 1 1 *", from = as.POSIXct("2026-12-31 23:59:00", tz = "UTC"), n = 1)
stopifnot(identical(format(yr, "%Y-%m-%d %H:%M", tz = "UTC"), "2027-01-01 00:00"))

# DST spring-forward in America/New_York (2026-03-08 skips 02:00-02:59)
ny_before <- as.POSIXct("2026-03-08 01:30:00", tz = "America/New_York")
ny_next <- cron_next("30 * * * *", from = ny_before, n = 2, tz = "America/New_York")
stopifnot(!any(is.na(ny_next)))
stopifnot(identical(
  format(ny_next, "%Y-%m-%d %H:%M", tz = "America/New_York"),
  c("2026-03-08 03:30", "2026-03-08 04:30")
))

# --- cron_prev ---
ref <- as.POSIXct("2026-01-05 12:00:00", tz = "UTC") # Monday
pv <- cron_prev("0 9 * * MON-FRI", from = ref, n = 3)
stopifnot(identical(
  format(pv, "%Y-%m-%d %H:%M", tz = "UTC"),
  c("2026-01-05 09:00", "2026-01-02 09:00", "2026-01-01 09:00")
))

pv_inc <- cron_prev("0 9 * * *", from = as.POSIXct("2026-01-05 09:00:00", tz = "UTC"), inclusive = TRUE)
stopifnot(identical(format(pv_inc, "%Y-%m-%d %H:%M", tz = "UTC"), "2026-01-05 09:00"))

pv_exc <- cron_prev("0 9 * * *", from = as.POSIXct("2026-01-05 09:00:00", tz = "UTC"), inclusive = FALSE)
stopifnot(identical(format(pv_exc, "%Y-%m-%d %H:%M", tz = "UTC"), "2026-01-04 09:00"))

# Leap year backward across 2100
lp_prev <- cron_prev("0 0 29 2 *", from = as.POSIXct("2104-02-28 00:00:00", tz = "UTC"), n = 1)
stopifnot(identical(format(lp_prev, "%Y-%m-%d %H:%M", tz = "UTC"), "2096-02-29 00:00"))

# --- cron_seq ---
w_start <- as.POSIXct("2026-01-01 09:00:00", tz = "UTC")
w_end <- as.POSIXct("2026-01-05 09:00:00", tz = "UTC")
s_inc <- cron_seq("0 9 * * MON-FRI", from = w_start, to = w_end, inclusive = TRUE)
stopifnot(length(s_inc) == 3L) # Jan 1 (Thu), Jan 2 (Fri), Jan 5 (Mon)
s_exc <- cron_seq("0 9 * * MON-FRI", from = w_start, to = w_end, inclusive = FALSE)
stopifnot(length(s_exc) == 1L) # Jan 2 (Fri)

expect_error(cron_seq("0 9 * * *", from = w_end, to = w_start), "greater than or equal")
expect_warning(cron_seq("* * * * *", from = w_start, to = w_end, max_n = 5L), "max_n")

# --- cron_compare ---
cmp_eq <- cron_compare("0 0 * * *", "@daily", start, as.POSIXct("2026-01-31 23:59:59", tz = "UTC"))
stopifnot(inherits(cmp_eq, "cron_comparison"))
stopifnot(isTRUE(cmp_eq$equivalent))
stopifnot(cmp_eq$n_runs1 == 31L && cmp_eq$n_runs2 == 31L && cmp_eq$n_overlap == 31L)
cmp_printed <- paste(capture.output(print(cmp_eq)), collapse = "\n")
stopifnot(grepl("equivalent: TRUE", cmp_printed))

cmp_diff <- cron_compare(
  "0 9 * * MON-FRI",
  "0 9 * * 1,3,5",
  as.POSIXct("2026-01-05 00:00:00", tz = "UTC"),
  as.POSIXct("2026-01-11 23:59:59", tz = "UTC")
)
stopifnot(isFALSE(cmp_diff$equivalent))
stopifnot(cmp_diff$n_runs1 == 5L && cmp_diff$n_runs2 == 3L && cmp_diff$n_overlap == 3L)
stopifnot(length(cmp_diff$only_in_1) == 2L && length(cmp_diff$only_in_2) == 0L)

# --- cron_explain ---
ex <- cron_explain(c("* * * * *", "@daily", "*/15 * * * *", "0 * * * *", "0 9 13 * FRI"))
stopifnot(length(ex) == 5L)
stopifnot(identical(ex[[1L]], "Every minute"))
stopifnot(identical(ex[[2L]], "At 00:00"))
stopifnot(identical(ex[[3L]], "Every 15 minutes"))
stopifnot(identical(ex[[4L]], "Every hour, on the hour"))
stopifnot(grepl(" or ", ex[[5L]], fixed = TRUE))
stopifnot(grepl(" and ", cron_explain("0 9 13 * FRI", match_mode = "and"), fixed = TRUE))
stopifnot(grepl("Monday through Friday", cron_explain("*/15 9-17 * * MON-FRI")))
stopifnot(identical(cron_explain(cron_parse("@hourly")), "Every hour, on the hour"))
stopifnot(identical(cron_explain(character(0L)), character(0L)))
