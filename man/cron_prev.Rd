\name{cron_prev}
\alias{cron_prev}
\title{Compute Previous Cron Run Times}
\usage{
cron_prev(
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

\item{n}{A positive integer giving the number of previous timestamps to
return.}

\item{inclusive}{Logical; if \code{TRUE} and \code{from} matches, \code{from}
(truncated to the minute) is included as the first result. Defaults to
\code{FALSE}.}

\item{tz}{Optional time zone string. Defaults to the time zone attribute of
\code{from}, or \code{"UTC"} if absent.}

\item{match_mode}{Either \code{"vixie"} (default) or \code{"and"}.}

\item{max_years}{Maximum number of years to search backward before raising an
error. Defaults to \code{100L}.}
}
\value{
A \code{POSIXct} vector of length \code{n} in time zone \code{tz}, ordered from
most recent to oldest.
}
\description{
Finds the previous \code{n} timestamps matching \code{expr} going backward
from \code{from}. Results are returned in reverse chronological order (most
recent first).
}
\examples{
ref <- as.POSIXct("2026-01-05 12:00:00", tz = "UTC")
cron_prev("0 9 * * MON-FRI", from = ref, n = 3)
}
