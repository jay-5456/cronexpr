.cron_month_full <- c(
  "January", "February", "March", "April", "May", "June",
  "July", "August", "September", "October", "November", "December"
)

.cron_dow_full <- c(
  "Sunday", "Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday"
)

.ordinal <- function(n) {
  n <- as.integer(n)
  mod100 <- n %% 100L
  if (mod100 %in% c(11L, 12L, 13L)) {
    return(paste0(n, "th"))
  }
  suffix <- switch(
    as.character(n %% 10L),
    "1" = "st",
    "2" = "nd",
    "3" = "rd",
    "th"
  )
  paste0(n, suffix)
}

.join_english <- function(items, conj = "and") {
  n <- length(items)
  if (n == 0L) return("")
  if (n == 1L) return(items[[1L]])
  if (n == 2L) return(paste(items[[1L]], conj, items[[2L]]))
  paste0(paste(items[-n], collapse = ", "), ", ", conj, " ", items[[n]])
}

#' Detect whether a sorted integer vector is a uniform step over [min_v, max_v].
#' @noRd
.detect_step <- function(vals, min_v, max_v) {
  if (length(vals) < 3L) {
    return(NULL)
  }
  diffs <- unique(diff(vals))
  if (length(diffs) != 1L || diffs[[1L]] <= 1L) {
    return(NULL)
  }
  step <- diffs[[1L]]
  if (vals[[1L]] == min_v && vals[[length(vals)]] >= max_v - step + 1L) {
    return(step)
  }
  NULL
}

#' Describe a sorted integer vector with optional labels as English runs.
#' @noRd
.describe_runs <- function(vals, labels = NULL) {
  runs <- list()
  s <- vals[[1L]]
  p <- vals[[1L]]

  fmt <- function(v) {
    if (is.null(labels)) as.character(v) else labels[[v]]
  }

  flush_run <- function(a, b) {
    if (a == b) {
      fmt(a)
    } else if (b == a + 1L) {
      paste(fmt(a), "and", fmt(b))
    } else {
      paste(fmt(a), "through", fmt(b))
    }
  }

  if (length(vals) > 1L) {
    for (v in vals[-1L]) {
      if (v == p + 1L) {
        p <- v
      } else {
        runs[[length(runs) + 1L]] <- flush_run(s, p)
        s <- v
        p <- v
      }
    }
  }
  runs[[length(runs) + 1L]] <- flush_run(s, p)
  .join_english(unlist(runs, use.names = FALSE))
}

.explain_one <- function(parsed) {
  mins <- parsed$minute
  hrs <- parsed$hour
  doms <- parsed$dom
  mons <- parsed$month
  dows <- parsed$dow

  # Time clause
  all_mins <- length(mins) == 60L
  all_hrs <- length(hrs) == 24L
  min_step <- .detect_step(mins, 0L, 59L)
  hr_step <- .detect_step(hrs, 0L, 23L)

  if (length(mins) == 1L && length(hrs) == 1L) {
    time_clause <- sprintf("At %02d:%02d", hrs[[1L]], mins[[1L]])
  } else if (all_mins && all_hrs) {
    time_clause <- "Every minute"
  } else if (!is.null(min_step) && all_hrs) {
    time_clause <- sprintf("Every %d minutes", min_step)
  } else if (length(mins) == 1L && all_hrs) {
    if (mins[[1L]] == 0L) {
      time_clause <- "Every hour, on the hour"
    } else {
      time_clause <- sprintf("At minute %d past every hour", mins[[1L]])
    }
  } else if (length(mins) == 1L && !is.null(hr_step)) {
    time_clause <- sprintf(
      "At minute %d past every %s hour",
      mins[[1L]], .ordinal(hr_step)
    )
  } else {
    m_part <- if (all_mins) {
      "Every minute"
    } else if (!is.null(min_step)) {
      sprintf("Every %d minutes", min_step)
    } else if (length(mins) == 1L) {
      sprintf("At minute %d", mins[[1L]])
    } else {
      paste("At minute", .describe_runs(mins))
    }

    if (all_hrs) {
      time_clause <- m_part
    } else if (!is.null(hr_step)) {
      time_clause <- sprintf("%s, every %d hours", m_part, hr_step)
    } else if (length(hrs) == 1L) {
      time_clause <- sprintf("%s past hour %02d", m_part, hrs[[1L]])
    } else {
      hr_labels <- sprintf("%02d:00", 0L:23L)
      time_clause <- sprintf("%s, during hours %s", m_part, .describe_runs(hrs + 1L, hr_labels))
    }
  }

  parts <- time_clause

  # Day clause
  dom_clause <- NULL
  if (!parsed$dom_star) {
    dom_labels <- vapply(1L:31L, .ordinal, character(1L))
    dom_clause <- paste("on the", .describe_runs(doms, dom_labels))
  }

  dow_clause <- NULL
  if (!parsed$dow_star) {
    dow_clause <- paste("on", .describe_runs(dows + 1L, .cron_dow_full))
  }

  if (!is.null(dom_clause) && !is.null(dow_clause)) {
    connector <- if (identical(parsed$match_mode, "and")) "and" else "or"
    parts <- c(parts, sprintf("%s %s %s", dom_clause, connector, dow_clause))
  } else if (!is.null(dom_clause)) {
    parts <- c(parts, dom_clause)
  } else if (!is.null(dow_clause)) {
    parts <- c(parts, dow_clause)
  }

  # Month clause
  if (length(mons) < 12L) {
    parts <- c(parts, paste("in", .describe_runs(mons, .cron_month_full)))
  }

  paste(parts, collapse = ", ")
}

#' Explain Cron Expressions in Plain English
#'
#' Translates one or more cron expressions (or `"cronexpr"` objects) into
#' concise, human-readable English descriptions.
#'
#' @param expr A character vector of cron expressions, or a single `"cronexpr"`
#'   object.
#' @param match_mode Either `"vixie"` (default) or `"and"`. Controls whether
#'   restricted day-of-month and day-of-week clauses are joined with `"or"` or
#'   `"and"`.
#'
#' @return A character vector of the same length as `expr` (length `1` for a
#'   `"cronexpr"` object).
#'
#' @examples
#' cron_explain("*/15 9-17 * * MON-FRI")
#' cron_explain(c("@daily", "0 9 13 * FRI"))
#' cron_explain("0 9 13 * FRI", match_mode = "and")
#'
#' @export
cron_explain <- function(expr, match_mode = c("vixie", "and")) {
  mode_missing <- missing(match_mode)
  mm <- match.arg(match_mode)

  if (inherits(expr, "cronexpr")) {
    p <- if (mode_missing) expr else cron_parse(expr, match_mode = mm)
    return(.explain_one(p))
  }

  if (!is.character(expr)) {
    stop("`expr` must be a character vector or a 'cronexpr' object.", call. = FALSE)
  }
  if (length(expr) == 0L) {
    return(character(0L))
  }

  vapply(
    expr,
    function(e) .explain_one(cron_parse(e, match_mode = mm)),
    character(1L),
    USE.NAMES = FALSE
  )
}
