# Internal calendar and timezone helpers.

.days_in_month <- function(year, month) {
  if (month == 2L) {
    is_leap <- (year %% 4L == 0L & year %% 100L != 0L) | (year %% 400L == 0L)
    return(if (is_leap) 29L else 28L)
  }
  c(31L, 28L, 31L, 30L, 31L, 30L, 31L, 31L, 30L, 31L, 30L, 31L)[[month]]
}

#' Compute day of week (0 = Sunday .. 6 = Saturday) via Sakamoto's algorithm.
#' @noRd
.weekday_ymd <- function(year, month, day) {
  t_tbl <- c(0L, 3L, 2L, 5L, 0L, 3L, 5L, 1L, 4L, 6L, 2L, 4L)
  y <- year - as.integer(month < 3L)
  as.integer((y + y %/% 4L - y %/% 100L + y %/% 400L + t_tbl[[month]] + day) %% 7L)
}

#' Check whether a calendar date matches dom/dow constraints under match_mode.
#' @noRd
.date_matches_cron <- function(year, month, day, parsed) {
  dom_ok <- day %in% parsed$dom
  dow_ok <- .weekday_ymd(year, month, day) %in% parsed$dow

  if (parsed$dom_star && parsed$dow_star) {
    return(TRUE)
  }
  if (parsed$dom_star) {
    return(dow_ok)
  }
  if (parsed$dow_star) {
    return(dom_ok)
  }
  if (identical(parsed$match_mode, "and")) {
    return(dom_ok && dow_ok)
  }
  dom_ok || dow_ok
}

#' Resolve timezone string from explicit `tz` or input `POSIXt` object.
#' @noRd
.resolve_tz <- function(x, tz) {
  if (!is.null(tz)) {
    if (!is.character(tz) || length(tz) != 1L || is.na(tz)) {
      stop("`tz` must be NULL or a single non-NA character string.", call. = FALSE)
    }
    return(tz)
  }
  tzone <- attr(x, "tzone")
  if (!is.null(tzone) && length(tzone) >= 1L && nzchar(tzone[[1L]])) {
    return(tzone[[1L]])
  }
  "UTC"
}

#' Check that a cron expression can ever match a real calendar day.
#' @noRd
.assert_satisfiable <- function(parsed) {
  # If dow is unrestricted OR mode is "and", dom must exist in at least one month.
  require_dom <- parsed$dow_star || identical(parsed$match_mode, "and")
  if (require_dom && !parsed$dom_star) {
    max_days <- c(31L, 29L, 31L, 30L, 31L, 30L, 31L, 31L, 30L, 31L, 30L, 31L)
    possible <- any(vapply(parsed$month, function(m) any(parsed$dom <= max_days[[m]]), logical(1L)))
    if (!possible) {
      stop(
        sprintf(
          "Cron expression '%s' can never match a valid calendar date.",
          parsed$expr
        ),
        call. = FALSE
      )
    }
  }
  invisible(TRUE)
}

#' Build a POSIXct timestamp from local calendar components, returning NA for
#' nonexistent DST spring-forward wall-clock times.
#' @noRd
.make_local_posixct <- function(y, m, d, h, min, tz) {
  stamp <- sprintf("%04d-%02d-%02d %02d:%02d:00", y, m, d, h, min)
  res <- suppressWarnings(
    as.POSIXct(stamp, format = "%Y-%m-%d %H:%M:%S", tz = tz)
  )
  if (is.na(res)) {
    return(as.POSIXct(NA_real_, origin = "1970-01-01", tz = tz))
  }
  # Guard against platforms that silently shift nonexistent DST times instead
  # of returning NA.
  lt <- as.POSIXlt(res, tz = tz)
  if (
    (lt$year + 1900L) != y ||
    (lt$mon + 1L) != m ||
    lt$mday != d ||
    lt$hour != h ||
    lt$min != min
  ) {
    return(as.POSIXct(NA_real_, origin = "1970-01-01", tz = tz))
  }
  res
}

#' Find the single next matching timestamp strictly or inclusively after (y,m,d,h,min).
#' @noRd
.find_next_one <- function(parsed, y, m, d, h, min, tz, max_year, min_epoch = -Inf) {
  # Helper to locate first valid element >= target in sorted integer vector.
  first_ge <- function(vec, target) {
    idx <- which(vec >= target)
    if (length(idx) == 0L) NA_integer_ else vec[[idx[[1L]]]]
  }

  while (y <= max_year) {
    m_next <- first_ge(parsed$month, m)
    if (is.na(m_next)) {
      y <- y + 1L
      m <- parsed$month[[1L]]
      d <- 1L
      h <- parsed$hour[[1L]]
      min <- parsed$minute[[1L]]
      next
    }
    if (m_next > m) {
      m <- m_next
      d <- 1L
      h <- parsed$hour[[1L]]
      min <- parsed$minute[[1L]]
    }

    dim <- .days_in_month(y, m)
    day_found <- FALSE
    while (d <= dim) {
      if (.date_matches_cron(y, m, d, parsed)) {
        day_found <- TRUE
        break
      }
      d <- d + 1L
      h <- parsed$hour[[1L]]
      min <- parsed$minute[[1L]]
    }

    if (!day_found) {
      m <- m + 1L
      if (m > 12L) {
        y <- y + 1L
        m <- 1L
      }
      d <- 1L
      h <- parsed$hour[[1L]]
      min <- parsed$minute[[1L]]
      next
    }

    while (TRUE) {
      h_next <- first_ge(parsed$hour, h)
      if (is.na(h_next)) {
        d <- d + 1L
        h <- parsed$hour[[1L]]
        min <- parsed$minute[[1L]]
        break
      }
      if (h_next > h) {
        h <- h_next
        min <- parsed$minute[[1L]]
      }

      min_next <- first_ge(parsed$minute, min)
      if (is.na(min_next)) {
        h <- h + 1L
        min <- parsed$minute[[1L]]
        next
      }
      min <- min_next

      cand <- .make_local_posixct(y, m, d, h, min, tz)
      if (!is.na(cand) && as.numeric(cand) >= min_epoch) {
        return(cand)
      }

      # Advance one minute (skips nonexistent DST spring-forward times).
      min <- min + 1L
      if (min > 59L) {
        h <- h + 1L
        min <- parsed$minute[[1L]]
        if (h > 23L) {
          d <- d + 1L
          h <- parsed$hour[[1L]]
          break
        }
      }
    }
  }

  stop(
    sprintf(
      "No matching timestamp found for '%s' before year %d.",
      parsed$expr, max_year + 1L
    ),
    call. = FALSE
  )
}

#' Find the single previous matching timestamp at or before (y,m,d,h,min).
#' @noRd
.find_prev_one <- function(parsed, y, m, d, h, min, tz, min_year, max_epoch = Inf) {
  last_le <- function(vec, target) {
    idx <- which(vec <= target)
    if (length(idx) == 0L) NA_integer_ else vec[[idx[[length(idx)]]]]
  }

  max_min <- parsed$minute[[length(parsed$minute)]]
  max_hour <- parsed$hour[[length(parsed$hour)]]
  max_month <- parsed$month[[length(parsed$month)]]

  while (y >= min_year) {
    m_prev <- last_le(parsed$month, m)
    if (is.na(m_prev)) {
      y <- y - 1L
      m <- max_month
      d <- .days_in_month(y, m)
      h <- max_hour
      min <- max_min
      next
    }
    if (m_prev < m) {
      m <- m_prev
      d <- .days_in_month(y, m)
      h <- max_hour
      min <- max_min
    }

    day_found <- FALSE
    while (d >= 1L) {
      if (.date_matches_cron(y, m, d, parsed)) {
        day_found <- TRUE
        break
      }
      d <- d - 1L
      h <- max_hour
      min <- max_min
    }

    if (!day_found) {
      m <- m - 1L
      if (m < 1L) {
        y <- y - 1L
        m <- 12L
      }
      d <- .days_in_month(y, m)
      h <- max_hour
      min <- max_min
      next
    }

    while (TRUE) {
      h_prev <- last_le(parsed$hour, h)
      if (is.na(h_prev)) {
        d <- d - 1L
        h <- max_hour
        min <- max_min
        break
      }
      if (h_prev < h) {
        h <- h_prev
        min <- max_min
      }

      min_prev <- last_le(parsed$minute, min)
      if (is.na(min_prev)) {
        h <- h - 1L
        min <- max_min
        next
      }
      min <- min_prev

      cand <- .make_local_posixct(y, m, d, h, min, tz)
      if (!is.na(cand) && as.numeric(cand) <= max_epoch) {
        return(cand)
      }

      min <- min - 1L
      if (min < 0L) {
        h <- h - 1L
        min <- max_min
        if (h < 0L) {
          d <- d - 1L
          h <- max_hour
          break
        }
      }
    }
  }

  stop(
    sprintf(
      "No matching timestamp found for '%s' after year %d.",
      parsed$expr, min_year - 1L
    ),
    call. = FALSE
  )
}

#' Increment local wall-clock (y, m, d, h, min) by one minute.
#' @noRd
.inc_minute <- function(y, m, d, h, min) {
  min <- min + 1L
  if (min > 59L) {
    min <- 0L
    h <- h + 1L
    if (h > 23L) {
      h <- 0L
      d <- d + 1L
      if (d > .days_in_month(y, m)) {
        d <- 1L
        m <- m + 1L
        if (m > 12L) {
          m <- 1L
          y <- y + 1L
        }
      }
    }
  }
  list(y = y, m = m, d = d, h = h, min = min)
}

#' Decrement local wall-clock (y, m, d, h, min) by one minute.
#' @noRd
.dec_minute <- function(y, m, d, h, min) {
  min <- min - 1L
  if (min < 0L) {
    min <- 59L
    h <- h - 1L
    if (h < 0L) {
      h <- 23L
      d <- d - 1L
      if (d < 1L) {
        m <- m - 1L
        if (m < 1L) {
          m <- 12L
          y <- y - 1L
        }
        d <- .days_in_month(y, m)
      }
    }
  }
  list(y = y, m = m, d = d, h = h, min = min)
}

#' Test Whether Timestamps Match a Cron Schedule
#'
#' Checks each timestamp in `x` against a parsed or string cron expression in
#' the specified time zone.
#'
#' @param expr A cron expression string or `"cronexpr"` object.
#' @param x A `POSIXt` vector of timestamps.
#' @param tz Optional time zone string. Defaults to the time zone attribute of
#'   `x`, or `"UTC"` if absent.
#' @param match_mode Either `"vixie"` (default) or `"and"`. Ignored only if
#'   `expr` is already a `"cronexpr"` object and `match_mode` is omitted.
#' @param exact_second Logical; if `TRUE`, requires the second component to be
#'   `0` for a match. Defaults to `FALSE`.
#'
#' @return A logical vector of the same length as `x`. `NA` timestamps produce
#'   `NA`.
#'
#' @examples
#' ts <- as.POSIXct(
#'   c("2026-01-05 09:00:00", "2026-01-05 09:15:00", "2026-01-05 18:00:00"),
#'   tz = "UTC"
#' )
#' cron_matches("*/15 9-17 * * MON-FRI", ts)
#'
#' @export
cron_matches <- function(expr, x, tz = NULL, match_mode = c("vixie", "and"), exact_second = FALSE) {
  mode_missing <- missing(match_mode)
  parsed <- if (inherits(expr, "cronexpr") && mode_missing) {
    expr
  } else {
    cron_parse(expr, match_mode = match.arg(match_mode))
  }

  if (!inherits(x, "POSIXt")) {
    stop("`x` must be a POSIXct or POSIXlt vector.", call. = FALSE)
  }
  if (length(x) == 0L) {
    return(logical(0L))
  }

  tz <- .resolve_tz(x, tz)
  lt <- as.POSIXlt(x, tz = tz)

  vapply(
    seq_along(x),
    function(i) {
      if (is.na(x[[i]])) {
        return(NA)
      }
      if (isTRUE(exact_second) && abs(lt$sec[[i]]) > 1e-6) {
        return(FALSE)
      }
      yr <- lt$year[[i]] + 1900L
      mo <- lt$mon[[i]] + 1L
      dy <- lt$mday[[i]]
      hr <- lt$hour[[i]]
      mn <- lt$min[[i]]

      if (!(mn %in% parsed$minute) || !(hr %in% parsed$hour) || !(mo %in% parsed$month)) {
        return(FALSE)
      }
      .date_matches_cron(yr, mo, dy, parsed)
    },
    logical(1L)
  )
}

#' Compute Upcoming Cron Run Times
#'
#' Finds the next `n` timestamps matching `expr` starting from `from`. Uses a
#' calendar-jumping search over years, months, days, hours, and minutes, and
#' safely skips nonexistent local times during DST spring-forward transitions.
#'
#' @param expr A cron expression string or `"cronexpr"` object.
#' @param from A single non-`NA` `POSIXt` reference timestamp.
#' @param n A positive integer giving the number of upcoming timestamps to
#'   return.
#' @param inclusive Logical; if `TRUE` and `from` matches (at zero seconds),
#'   `from` itself is included as the first result. Defaults to `FALSE`.
#' @param tz Optional time zone string. Defaults to the time zone attribute of
#'   `from`, or `"UTC"` if absent.
#' @param match_mode Either `"vixie"` (default) or `"and"`.
#' @param max_years Maximum number of years to search ahead before raising an
#'   error. Defaults to `100L`.
#'
#' @return A `POSIXct` vector of length `n` in time zone `tz`.
#'
#' @examples
#' start <- as.POSIXct("2026-01-01 00:00:00", tz = "UTC")
#' cron_next("0 9 * * MON-FRI", from = start, n = 5)
#'
#' @export
cron_next <- function(
    expr,
    from = Sys.time(),
    n = 1L,
    inclusive = FALSE,
    tz = NULL,
    match_mode = c("vixie", "and"),
    max_years = 100L
) {
  mode_missing <- missing(match_mode)
  parsed <- if (inherits(expr, "cronexpr") && mode_missing) {
    expr
  } else {
    cron_parse(expr, match_mode = match.arg(match_mode))
  }
  .assert_satisfiable(parsed)

  if (!inherits(from, "POSIXt") || length(from) != 1L || is.na(from)) {
    stop("`from` must be a single non-NA POSIXt timestamp.", call. = FALSE)
  }
  n <- as.integer(n)
  if (length(n) != 1L || is.na(n) || n < 1L) {
    stop("`n` must be a single positive integer.", call. = FALSE)
  }
  max_years <- as.integer(max_years)
  if (length(max_years) != 1L || is.na(max_years) || max_years < 1L) {
    stop("`max_years` must be a single positive integer.", call. = FALSE)
  }

  tz <- .resolve_tz(from, tz)
  lt <- as.POSIXlt(from, tz = tz)
  y <- lt$year + 1900L
  m <- lt$mon + 1L
  d <- lt$mday
  h <- lt$hour
  min <- lt$min
  sec <- lt$sec

  if (!isTRUE(inclusive) || sec > 0) {
    cur <- .inc_minute(y, m, d, h, min)
    y <- cur$y; m <- cur$m; d <- cur$d; h <- cur$h; min <- cur$min
  }

  max_year <- y + max_years
  out <- numeric(n)
  min_epoch <- if (isTRUE(inclusive)) as.numeric(from) else as.numeric(from) + 1e-6

  for (i in seq_len(n)) {
    cand <- .find_next_one(parsed, y, m, d, h, min, tz, max_year, min_epoch = min_epoch)
    out[[i]] <- as.numeric(cand)
    clt <- as.POSIXlt(cand, tz = tz)
    nxt <- .inc_minute(clt$year + 1900L, clt$mon + 1L, clt$mday, clt$hour, clt$min)
    y <- nxt$y; m <- nxt$m; d <- nxt$d; h <- nxt$h; min <- nxt$min
    min_epoch <- out[[i]] + 1
  }

  as.POSIXct(out, origin = "1970-01-01", tz = tz)
}

#' Compute Previous Cron Run Times
#'
#' Finds the previous `n` timestamps matching `expr` going backward from `from`.
#' Results are returned in reverse chronological order (most recent first).
#'
#' @param expr A cron expression string or `"cronexpr"` object.
#' @param from A single non-`NA` `POSIXt` reference timestamp.
#' @param n A positive integer giving the number of previous timestamps to
#'   return.
#' @param inclusive Logical; if `TRUE` and `from` matches, `from` (truncated to
#'   the minute) is included as the first result. Defaults to `FALSE`.
#' @param tz Optional time zone string. Defaults to the time zone attribute of
#'   `from`, or `"UTC"` if absent.
#' @param match_mode Either `"vixie"` (default) or `"and"`.
#' @param max_years Maximum number of years to search backward before raising
#'   an error. Defaults to `100L`.
#'
#' @return A `POSIXct` vector of length `n` in time zone `tz`, ordered from most
#'   recent to oldest.
#'
#' @examples
#' ref <- as.POSIXct("2026-01-05 12:00:00", tz = "UTC")
#' cron_prev("0 9 * * MON-FRI", from = ref, n = 3)
#'
#' @export
cron_prev <- function(
    expr,
    from = Sys.time(),
    n = 1L,
    inclusive = FALSE,
    tz = NULL,
    match_mode = c("vixie", "and"),
    max_years = 100L
) {
  mode_missing <- missing(match_mode)
  parsed <- if (inherits(expr, "cronexpr") && mode_missing) {
    expr
  } else {
    cron_parse(expr, match_mode = match.arg(match_mode))
  }
  .assert_satisfiable(parsed)

  if (!inherits(from, "POSIXt") || length(from) != 1L || is.na(from)) {
    stop("`from` must be a single non-NA POSIXt timestamp.", call. = FALSE)
  }
  n <- as.integer(n)
  if (length(n) != 1L || is.na(n) || n < 1L) {
    stop("`n` must be a single positive integer.", call. = FALSE)
  }
  max_years <- as.integer(max_years)
  if (length(max_years) != 1L || is.na(max_years) || max_years < 1L) {
    stop("`max_years` must be a single positive integer.", call. = FALSE)
  }

  tz <- .resolve_tz(from, tz)
  lt <- as.POSIXlt(from, tz = tz)
  y <- lt$year + 1900L
  m <- lt$mon + 1L
  d <- lt$mday
  h <- lt$hour
  min <- lt$min

  if (!isTRUE(inclusive)) {
    cur <- .dec_minute(y, m, d, h, min)
    y <- cur$y; m <- cur$m; d <- cur$d; h <- cur$h; min <- cur$min
  }

  min_year <- max(1L, y - max_years)
  out <- numeric(n)
  max_epoch <- if (isTRUE(inclusive)) as.numeric(from) else as.numeric(from) - 1e-6

  for (i in seq_len(n)) {
    cand <- .find_prev_one(parsed, y, m, d, h, min, tz, min_year, max_epoch = max_epoch)
    out[[i]] <- as.numeric(cand)
    clt <- as.POSIXlt(cand, tz = tz)
    prv <- .dec_minute(clt$year + 1900L, clt$mon + 1L, clt$mday, clt$hour, clt$min)
    y <- prv$y; m <- prv$m; d <- prv$d; h <- prv$h; min <- prv$min
    max_epoch <- out[[i]] - 1
  }

  as.POSIXct(out, origin = "1970-01-01", tz = tz)
}

#' Generate All Cron Run Times in a Window
#'
#' Returns all timestamps matching `expr` between `from` and `to`.
#'
#' @param expr A cron expression string or `"cronexpr"` object.
#' @param from,to Single non-`NA` `POSIXt` timestamps defining the window.
#' @param inclusive Logical; if `TRUE` (default), both endpoints are eligible.
#'   If `FALSE`, the open interval `(from, to)` is used.
#' @param tz Optional time zone string. Defaults to the time zone attribute of
#'   `from`, or `"UTC"` if absent.
#' @param match_mode Either `"vixie"` (default) or `"and"`.
#' @param max_n Safety cap on the maximum number of returned timestamps.
#'   Defaults to `10000L`.
#'
#' @return A `POSIXct` vector in chronological order (possibly length `0`).
#'
#' @examples
#' start <- as.POSIXct("2026-01-01 00:00:00", tz = "UTC")
#' end   <- as.POSIXct("2026-01-07 23:59:59", tz = "UTC")
#' cron_seq("0 9 * * MON-FRI", from = start, to = end)
#'
#' @export
cron_seq <- function(
    expr,
    from,
    to,
    inclusive = TRUE,
    tz = NULL,
    match_mode = c("vixie", "and"),
    max_n = 10000L
) {
  mode_missing <- missing(match_mode)
  parsed <- if (inherits(expr, "cronexpr") && mode_missing) {
    expr
  } else {
    cron_parse(expr, match_mode = match.arg(match_mode))
  }
  .assert_satisfiable(parsed)

  if (!inherits(from, "POSIXt") || length(from) != 1L || is.na(from)) {
    stop("`from` must be a single non-NA POSIXt timestamp.", call. = FALSE)
  }
  if (!inherits(to, "POSIXt") || length(to) != 1L || is.na(to)) {
    stop("`to` must be a single non-NA POSIXt timestamp.", call. = FALSE)
  }
  if (as.numeric(to) < as.numeric(from)) {
    stop("`to` must be greater than or equal to `from`.", call. = FALSE)
  }
  max_n <- as.integer(max_n)
  if (length(max_n) != 1L || is.na(max_n) || max_n < 1L) {
    stop("`max_n` must be a single positive integer.", call. = FALSE)
  }

  tz <- .resolve_tz(from, tz)
  to_epoch <- as.numeric(to)
  lt <- as.POSIXlt(from, tz = tz)
  y <- lt$year + 1900L
  m <- lt$mon + 1L
  d <- lt$mday
  h <- lt$hour
  min <- lt$min
  sec <- lt$sec

  if (!isTRUE(inclusive) || sec > 0) {
    cur <- .inc_minute(y, m, d, h, min)
    y <- cur$y; m <- cur$m; d <- cur$d; h <- cur$h; min <- cur$min
  }

  to_lt <- as.POSIXlt(to, tz = tz)
  max_year <- to_lt$year + 1900L
  min_epoch <- if (isTRUE(inclusive)) as.numeric(from) else as.numeric(from) + 1e-6

  out <- numeric(0L)
  while (length(out) < max_n) {
    cand <- tryCatch(
      .find_next_one(parsed, y, m, d, h, min, tz, max_year, min_epoch = min_epoch),
      error = function(e) NULL
    )
    if (is.null(cand)) {
      break
    }
    cand_epoch <- as.numeric(cand)
    if (if (isTRUE(inclusive)) cand_epoch > to_epoch else cand_epoch >= to_epoch) {
      break
    }
    out <- c(out, cand_epoch)
    clt <- as.POSIXlt(cand, tz = tz)
    nxt <- .inc_minute(clt$year + 1900L, clt$mon + 1L, clt$mday, clt$hour, clt$min)
    y <- nxt$y; m <- nxt$m; d <- nxt$d; h <- nxt$h; min <- nxt$min
    min_epoch <- cand_epoch + 1
  }

  if (length(out) == max_n) {
    nxt_check <- tryCatch(
      .find_next_one(parsed, y, m, d, h, min, tz, max_year, min_epoch = min_epoch),
      error = function(e) NULL
    )
    if (!is.null(nxt_check)) {
      nc <- as.numeric(nxt_check)
      if (if (isTRUE(inclusive)) nc <= to_epoch else nc < to_epoch) {
        warning(
          sprintf("Reached `max_n` (%d) before `to`; result is truncated.", max_n),
          call. = FALSE
        )
      }
    }
  }

  as.POSIXct(out, origin = "1970-01-01", tz = tz)
}

#' Compare Two Cron Schedules Over a Time Window
#'
#' Evaluates two cron expressions over `[from, to]` and reports run counts,
#' exact overlapping run times, times unique to each schedule, and whether the
#' two schedules produce identical runs in the window.
#'
#' @param expr1,expr2 Cron expression strings or `"cronexpr"` objects.
#' @param from,to Single non-`NA` `POSIXt` timestamps defining the comparison
#'   window.
#' @param tz Optional time zone string. Defaults to the time zone attribute of
#'   `from`, or `"UTC"` if absent.
#' @param match_mode Either `"vixie"` (default) or `"and"`.
#' @param max_n Safety cap passed to [cron_seq()]. Defaults to `10000L`.
#'
#' @return An S3 object of class `"cron_comparison"` containing `expr1`,
#'   `expr2`, `tz`, `from`, `to`, `equivalent`, `n_runs1`, `n_runs2`,
#'   `n_overlap`, `overlap`, `only_in_1`, and `only_in_2`.
#'
#' @examples
#' start <- as.POSIXct("2026-01-01 00:00:00", tz = "UTC")
#' end   <- as.POSIXct("2026-01-31 23:59:59", tz = "UTC")
#' cron_compare("0 0 * * *", "@daily", start, end)
#' cron_compare("0 9 * * MON-FRI", "0 9 * * 1,3,5", start, end)
#'
#' @export
cron_compare <- function(expr1, expr2, from, to, tz = NULL, match_mode = c("vixie", "and"), max_n = 10000L) {
  mode_missing <- missing(match_mode)
  mm <- match.arg(match_mode)
  p1 <- if (inherits(expr1, "cronexpr") && mode_missing) expr1 else cron_parse(expr1, match_mode = mm)
  p2 <- if (inherits(expr2, "cronexpr") && mode_missing) expr2 else cron_parse(expr2, match_mode = mm)

  tz <- .resolve_tz(from, tz)
  r1 <- cron_seq(p1, from = from, to = to, inclusive = TRUE, tz = tz, max_n = max_n)
  r2 <- cron_seq(p2, from = from, to = to, inclusive = TRUE, tz = tz, max_n = max_n)

  n1 <- as.numeric(r1)
  n2 <- as.numeric(r2)

  ov <- as.POSIXct(intersect(n1, n2), origin = "1970-01-01", tz = tz)
  o1 <- as.POSIXct(setdiff(n1, n2), origin = "1970-01-01", tz = tz)
  o2 <- as.POSIXct(setdiff(n2, n1), origin = "1970-01-01", tz = tz)

  structure(
    list(
      expr1 = p1$canonical,
      expr2 = p2$canonical,
      tz = tz,
      from = as.POSIXct(from, tz = tz),
      to = as.POSIXct(to, tz = tz),
      equivalent = (length(o1) == 0L && length(o2) == 0L),
      n_runs1 = length(r1),
      n_runs2 = length(r2),
      n_overlap = length(ov),
      overlap = ov,
      only_in_1 = o1,
      only_in_2 = o2
    ),
    class = "cron_comparison"
  )
}

#' @export
print.cron_comparison <- function(x, ...) {
  cat("<cron_comparison>\n")
  cat("  expr1     : ", x$expr1, " (", x$n_runs1, " runs)\n", sep = "")
  cat("  expr2     : ", x$expr2, " (", x$n_runs2, " runs)\n", sep = "")
  cat("  window    : ", format(x$from, usetz = TRUE), " to ", format(x$to, usetz = TRUE), "\n", sep = "")
  cat("  equivalent: ", x$equivalent, "\n", sep = "")
  cat("  overlap   : ", x$n_overlap, "\n", sep = "")
  cat("  only_in_1 : ", length(x$only_in_1), "\n", sep = "")
  cat("  only_in_2 : ", length(x$only_in_2), "\n", sep = "")
  invisible(x)
}
