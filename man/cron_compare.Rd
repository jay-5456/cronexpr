\name{cron_compare}
\alias{cron_compare}
\alias{print.cron_comparison}
\title{Compare Two Cron Schedules Over a Time Window}
\usage{
cron_compare(
  expr1,
  expr2,
  from,
  to,
  tz = NULL,
  match_mode = c("vixie", "and"),
  max_n = 10000L
)

\method{print}{cron_comparison}(x, ...)
}
\arguments{
\item{expr1, expr2}{Cron expression strings or \code{"cronexpr"} objects.}

\item{from, to}{Single non-\code{NA} \code{POSIXt} timestamps defining the
comparison window.}

\item{tz}{Optional time zone string. Defaults to the time zone attribute of
\code{from}, or \code{"UTC"} if absent.}

\item{match_mode}{Either \code{"vixie"} (default) or \code{"and"}.}

\item{max_n}{Safety cap passed to \code{\link{cron_seq}}. Defaults to
\code{10000L}.}

\item{x}{A \code{"cron_comparison"} object.}

\item{...}{Additional arguments (unused).}
}
\value{
\code{cron_compare()} returns an S3 object of class \code{"cron_comparison"}
containing \code{expr1}, \code{expr2}, \code{tz}, \code{from}, \code{to},
\code{equivalent}, \code{n_runs1}, \code{n_runs2}, \code{n_overlap},
\code{overlap}, \code{only_in_1}, and \code{only_in_2}. \code{print()} prints a
summary and returns \code{x} invisibly.
}
\description{
Evaluates two cron expressions over \code{[from, to]} and reports run counts,
exact overlapping run times, times unique to each schedule, and whether the
two schedules produce identical runs in the window.
}
\examples{
start <- as.POSIXct("2026-01-01 00:00:00", tz = "UTC")
end   <- as.POSIXct("2026-01-31 23:59:59", tz = "UTC")
cron_compare("0 0 * * *", "@daily", start, end)
cron_compare("0 9 * * MON-FRI", "0 9 * * 1,3,5", start, end)
}
