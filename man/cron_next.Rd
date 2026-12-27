\name{cron_next}
\alias{cron_next}
\title{Compute Upcoming Cron Run Times}
\usage{
cron_next(
  expr,
  from = Sys.time(),
  n = 1L,
  inclusive = FALSE,
  tz = NULL,
  match_mode = c("vixie", "and"),
  max_years = 100L
)
}
\arguments{
\item{expr}{A cron expression string or \code{"cronexpr"} object.}

\item{from}{A single non-\code{NA} \code{POSIXt} reference timestamp.}

\item{n}{A positive integer giving the number of upcoming timestamps to
return.}

\item{inclusive}{Logical; if \code{TRUE} and \code{from} matches (at zero
seconds), \code{from} itself is included as the first result. Defaults to
\code{FALSE}.}

\item{tz}{Optional time zone string. Defaults to the time zone attribute of
\code{from}, or \code{"UTC"} if absent.}

\item{match_mode}{Either \code{"vixie"} (default) or \code{"and"}.}

\item{max_years}{Maximum number of years to search ahead before raising an
error. Defaults to \code{100L}.}
}
\value{
A \code{POSIXct} vector of length \code{n} in time zone \code{tz}, ordered
chronologically.
}
\description{
Finds the next \code{n} timestamps matching \code{expr} starting from
\code{from}. Uses a calendar-jumping search over years, months, days, hours,
and minutes, and safely skips nonexistent local times during daylight saving
time spring-forward transitions.
}
\examples{
start <- as.POSIXct("2026-01-01 00:00:00", tz = "UTC")
cron_next("0 9 * * MON-FRI", from = start, n = 5)
cron_next("0 9 13 * FRI", from = start, n = 2, match_mode = "and")
}
