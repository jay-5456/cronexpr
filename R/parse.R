# Internal lookup tables for cron field names and bounds.
.cron_month_names <- c(
  JAN = 1L, FEB = 2L, MAR = 3L, APR = 4L, MAY = 5L, JUN = 6L,
  JUL = 7L, AUG = 8L, SEP = 9L, OCT = 10L, NOV = 11L, DEC = 12L
)

.cron_dow_names <- c(
  SUN = 0L, MON = 1L, TUE = 2L, WED = 3L, THU = 4L, FRI = 5L, SAT = 6L
)

.cron_shorthands <- c(
  "@yearly"   = "0 0 1 1 *",
  "@annually" = "0 0 1 1 *",
  "@monthly"  = "0 0 1 * *",
  "@weekly"   = "0 0 * * 0",
  "@daily"    = "0 0 * * *",
  "@midnight" = "0 0 * * *",
  "@hourly"   = "0 * * * *"
)

.cron_field_spec <- list(
  minute = list(min = 0L, max = 59L, names = NULL, normalize_7 = FALSE),
  hour   = list(min = 0L, max = 23L, names = NULL, normalize_7 = FALSE),
  dom    = list(min = 1L, max = 31L, names = NULL, normalize_7 = FALSE),
  month  = list(min = 1L, max = 12L, names = .cron_month_names, normalize_7 = FALSE),
  dow    = list(min = 0L, max = 7L,  names = .cron_dow_names, normalize_7 = TRUE)
)

#' Parse a single atomic cron value (integer or named month/weekday).
#' @noRd
.parse_cron_value <- function(token, field_name, spec) {
  tok <- toupper(trimws(token))
  if (!nzchar(tok)) {
    stop(sprintf("Empty value in '%s' field.", field_name), call. = FALSE)
  }

  if (!is.null(spec$names) && tok %in% names(spec$names)) {
    val <- unname(spec$names[[tok]])
  } else if (grepl("^[0-9]+$", tok)) {
    val <- suppressWarnings(as.integer(tok))
    if (is.na(val)) {
      stop(
        sprintf("Invalid integer '%s' in '%s' field.", token, field_name),
        call. = FALSE
      )
    }
  } else {
    stop(
      sprintf("Invalid value '%s' in '%s' field.", token, field_name),
      call. = FALSE
    )
  }

  if (val < spec$min || val > spec$max) {
    stop(
      sprintf(
        "Value %d out of range [%d, %d] in '%s' field.",
        val, spec$min, spec$max, field_name
      ),
      call. = FALSE
    )
  }

  val
}

#' Parse a single cron field string into sorted unique integers and star flag.
#' @noRd
.parse_cron_field <- function(raw_field, field_name) {
  spec <- .cron_field_spec[[field_name]]
  field <- trimws(raw_field)
  if (!nzchar(field)) {
    stop(sprintf("Empty '%s' field.", field_name), call. = FALSE)
  }

  is_star <- identical(field, "*")
  parts <- strsplit(field, ",", fixed = TRUE)[[1L]]
  if (any(!nzchar(trimws(parts)))) {
    stop(
      sprintf("Empty list element in '%s' field: '%s'.", field_name, raw_field),
      call. = FALSE
    )
  }

  values <- integer(0L)
  for (part in parts) {
    part <- trimws(part)
    slash_split <- strsplit(part, "/", fixed = TRUE)[[1L]]
    if (length(slash_split) > 2L || grepl("/$", part)) {
      stop(
        sprintf("Invalid step syntax '%s' in '%s' field.", part, field_name),
        call. = FALSE
      )
    }

    range_str <- trimws(slash_split[[1L]])
    step <- 1L
    if (length(slash_split) == 2L) {
      step_str <- trimws(slash_split[[2L]])
      if (!grepl("^[0-9]+$", step_str)) {
        stop(
          sprintf("Invalid step value '%s' in '%s' field.", step_str, field_name),
          call. = FALSE
        )
      }
      step <- suppressWarnings(as.integer(step_str))
      if (is.na(step) || step < 1L) {
        stop(
          sprintf("Step value must be a positive integer in '%s' field.", field_name),
          call. = FALSE
        )
      }
    }

    if (identical(range_str, "*")) {
      start_val <- spec$min
      end_val <- if (isTRUE(spec$normalize_7)) 6L else spec$max
    } else if (grepl("-", range_str, fixed = TRUE)) {
      bounds <- strsplit(range_str, "-", fixed = TRUE)[[1L]]
      if (length(bounds) != 2L || any(!nzchar(trimws(bounds)))) {
        stop(
          sprintf("Invalid range syntax '%s' in '%s' field.", range_str, field_name),
          call. = FALSE
        )
      }
      start_val <- .parse_cron_value(bounds[[1L]], field_name, spec)
      end_val <- .parse_cron_value(bounds[[2L]], field_name, spec)
      if (start_val > end_val) {
        stop(
          sprintf(
            "Range start (%d) exceeds end (%d) in '%s' field: '%s'.",
            start_val, end_val, field_name, range_str
          ),
          call. = FALSE
        )
      }
    } else {
      start_val <- .parse_cron_value(range_str, field_name, spec)
      if (length(slash_split) == 2L) {
        # POSIX/Vixie semantics: n/s means n through max with step s.
        end_val <- if (isTRUE(spec$normalize_7)) 6L else spec$max
        if (isTRUE(spec$normalize_7) && start_val == 7L) {
          start_val <- 0L
        }
      } else {
        end_val <- start_val
      }
    }

    seq_vals <- seq.int(from = start_val, to = end_val, by = step)
    if (isTRUE(spec$normalize_7)) {
      seq_vals[seq_vals == 7L] <- 0L
    }
    values <- c(values, as.integer(seq_vals))
  }

  values <- sort(unique(values))
  if (length(values) == 0L) {
    stop(
      sprintf("Field '%s' resolved to no valid values: '%s'.", field_name, raw_field),
      call. = FALSE
    )
  }

  list(values = values, is_star = is_star, raw = field)
}

#' Compress a sorted integer vector into canonical cron syntax.
#' @noRd
.format_cron_field <- function(values, field_name) {
  spec <- .cron_field_spec[[field_name]]
  full_max <- if (isTRUE(spec$normalize_7)) 6L else spec$max
  full_set <- seq.int(spec$min, full_max)

  if (length(values) == length(full_set) && all(values == full_set)) {
    return("*")
  }

  # Collapse contiguous runs into a-b ranges.
  runs <- list()
  start_val <- values[[1L]]
  prev_val <- values[[1L]]
  if (length(values) > 1L) {
    for (v in values[-1L]) {
      if (v == prev_val + 1L) {
        prev_val <- v
      } else {
        runs[[length(runs) + 1L]] <- if (start_val == prev_val) {
          as.character(start_val)
        } else {
          sprintf("%d-%d", start_val, prev_val)
        }
        start_val <- v
        prev_val <- v
      }
    }
  }
  runs[[length(runs) + 1L]] <- if (start_val == prev_val) {
    as.character(start_val)
  } else {
    sprintf("%d-%d", start_val, prev_val)
  }

  paste(unlist(runs, use.names = FALSE), collapse = ",")
}

#' Parse a Cron Expression
#'
#' Parses and validates a standard 5-field cron expression (minute, hour,
#' day-of-month, month, day-of-week) or a standard `@` shorthand (`@yearly`,
#' `@annually`, `@monthly`, `@weekly`, `@daily`, `@midnight`, `@hourly`) into a
#' structured `"cronexpr"` object.
#'
#' @param expr A single character string containing a cron expression, or an
#'   existing `"cronexpr"` object (returned unchanged unless `match_mode` is
#'   explicitly supplied).
#' @param match_mode Character string controlling how day-of-month (`dom`) and
#'   day-of-week (`dow`) interact when both are restricted (neither is `*`).
#'   `"vixie"` (default) uses standard Vixie cron semantics (a date matches if
#'   either `dom` OR `dow` matches). `"and"` requires both `dom` AND `dow` to
#'   match (for example, Friday the 13th).
#'
#' @return An S3 object of class `"cronexpr"` containing the original and
#'   canonical expressions, expanded integer vectors for each field, wildcard
#'   flags, and `match_mode`.
#'
#' @examples
#' cron_parse("*/15 9-17 * * MON-FRI")
#' cron_parse("@daily")
#' cron_parse("0 9 13 * FRI", match_mode = "and")
#'
#' @export
cron_parse <- function(expr, match_mode = c("vixie", "and")) {
  mode_missing <- missing(match_mode)
  match_mode <- match.arg(match_mode)

  if (inherits(expr, "cronexpr")) {
    if (!mode_missing) {
      expr$match_mode <- match_mode
    }
    return(expr)
  }

  if (!is.character(expr) || length(expr) != 1L || is.na(expr)) {
    stop("`expr` must be a single non-NA character string.", call. = FALSE)
  }

  original <- trimws(expr)
  if (!nzchar(original)) {
    stop("`expr` cannot be empty.", call. = FALSE)
  }

  lower_orig <- tolower(original)
  if (lower_orig %in% names(.cron_shorthands)) {
    expanded <- unname(.cron_shorthands[[lower_orig]])
  } else {
    expanded <- original
  }

  tokens <- strsplit(expanded, "[[:space:]]+")[[1L]]
  if (length(tokens) != 5L) {
    stop(
      sprintf(
        "Expected 5 space-separated fields (minute hour dom month dow), got %d in '%s'.",
        length(tokens), original
      ),
      call. = FALSE
    )
  }

  f_min   <- .parse_cron_field(tokens[[1L]], "minute")
  f_hour  <- .parse_cron_field(tokens[[2L]], "hour")
  f_dom   <- .parse_cron_field(tokens[[3L]], "dom")
  f_month <- .parse_cron_field(tokens[[4L]], "month")
  f_dow   <- .parse_cron_field(tokens[[5L]], "dow")

  canonical <- paste(
    .format_cron_field(f_min$values, "minute"),
    .format_cron_field(f_hour$values, "hour"),
    if (f_dom$is_star) "*" else .format_cron_field(f_dom$values, "dom"),
    .format_cron_field(f_month$values, "month"),
    if (f_dow$is_star) "*" else .format_cron_field(f_dow$values, "dow"),
    sep = " "
  )

  structure(
    list(
      expr = original,
      canonical = canonical,
      minute = f_min$values,
      hour = f_hour$values,
      dom = f_dom$values,
      month = f_month$values,
      dow = f_dow$values,
      raw_fields = stats::setNames(tokens, c("minute", "hour", "dom", "month", "dow")),
      dom_star = f_dom$is_star,
      dow_star = f_dow$is_star,
      match_mode = match_mode
    ),
    class = "cronexpr"
  )
}

#' Validate Cron Expressions
#'
#' Checks whether each element of `expr` is a valid 5-field cron expression or
#' supported `@` shorthand without raising an error.
#'
#' @param expr A character vector of cron expressions.
#' @param match_mode Character string passed to [cron_parse()], either `"vixie"`
#'   (default) or `"and"`.
#'
#' @return A logical vector of the same length as `expr`.
#'
#' @examples
#' cron_valid(c("0 9 * * 1-5", "@weekly", "61 * * * *", NA))
#'
#' @export
cron_valid <- function(expr, match_mode = c("vixie", "and")) {
  match_mode <- match.arg(match_mode)
  if (length(expr) == 0L) {
    return(logical(0L))
  }
  if (!is.character(expr)) {
    return(rep(FALSE, length(expr)))
  }

  vapply(
    expr,
    function(e) {
      if (is.na(e)) {
        return(FALSE)
      }
      res <- tryCatch(
        cron_parse(e, match_mode = match_mode),
        error = function(err) NULL
      )
      !is.null(res)
    },
    logical(1L),
    USE.NAMES = FALSE
  )
}

#' @export
format.cronexpr <- function(x, ...) {
  x$canonical
}

#' @export
as.character.cronexpr <- function(x, ...) {
  x$canonical
}

#' @export
print.cronexpr <- function(x, ...) {
  cat("<cronexpr> ", x$expr, "\n", sep = "")
  if (!identical(x$expr, x$canonical)) {
    cat("  canonical : ", x$canonical, "\n", sep = "")
  }
  cat("  match_mode: ", x$match_mode, "\n", sep = "")
  cat("  minute    : ", .format_cron_field(x$minute, "minute"), "\n", sep = "")
  cat("  hour      : ", .format_cron_field(x$hour, "hour"), "\n", sep = "")
  cat("  dom       : ", if (x$dom_star) "*" else .format_cron_field(x$dom, "dom"), "\n", sep = "")
  cat("  month     : ", .format_cron_field(x$month, "month"), "\n", sep = "")
  cat("  dow       : ", if (x$dow_star) "*" else .format_cron_field(x$dow, "dow"), "\n", sep = "")
  invisible(x)
}
