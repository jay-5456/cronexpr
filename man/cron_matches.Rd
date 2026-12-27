\name{cron_matches}
\alias{cron_matches}
\title{Test Whether Timestamps Match a Cron Schedule}
\usage{
cron_matches(
  expr,
  x,
  tz = NULL,
  match_mode = c("vixie", "and"),
  exact_second = FALSE
)
}
\arguments{
\item{expr}{A cron expression string or \code{"cronexpr"} object.}

\item{x}{A \code{POSIXt} vector of timestamps.}

\item{tz}{Optional time zone string. Defaults to the time zone attribute of
\code{x}, or \code{"UTC"} if absent.}

\item{match_mode}{Either \code{"vixie"} (default) or \code{"and"}. Ignored only
when \code{expr} is already a \code{"cronexpr"} object and \code{match_mode}
is omitted.}

\item{exact_second}{Logical; if \code{TRUE}, requires the second component to
be \code{0} for a match. Defaults to \code{FALSE}.}
}
\value{
A logical vector of the same length as \code{x}. \code{NA} timestamps produce
\code{NA}.
}
\description{
Checks each timestamp in \code{x} against a parsed or string cron expression in
the specified time zone.
}
\examples{
ts <- as.POSIXct(
  c("2026-01-05 09:00:00", "2026-01-05 09:15:00", "2026-01-05 18:00:00"),
  tz = "UTC"
)
cron_matches("*/15 9-17 * * MON-FRI", ts)
}
