\name{cron_seq}
\alias{cron_seq}
\title{Generate All Cron Run Times in a Window}
\usage{
cron_seq(
  expr,
  from,
  to,
  inclusive = TRUE,
  tz = NULL,
  match_mode = c("vixie", "and"),
  max_n = 10000L
)
}
\arguments{
\item{expr}{A cron expression string or \code{"cronexpr"} object.}

\item{from, to}{Single non-\code{NA} \code{POSIXt} timestamps defining the
window.}

\item{inclusive}{Logical; if \code{TRUE} (default), both endpoints are
eligible. If \code{FALSE}, the open interval \code{(from, to)} is used.}

\item{tz}{Optional time zone string. Defaults to the time zone attribute of
\code{from}, or \code{"UTC"} if absent.}

\item{match_mode}{Either \code{"vixie"} (default) or \code{"and"}.}

\item{max_n}{Safety cap on the maximum number of returned timestamps. Defaults
to \code{10000L}.}
}
\value{
A \code{POSIXct} vector in chronological order (possibly length \code{0}).
}
\description{
Returns all timestamps matching \code{expr} between \code{from} and \code{to}.
}
\examples{
start <- as.POSIXct("2026-01-01 00:00:00", tz = "UTC")
end   <- as.POSIXct("2026-01-07 23:59:59", tz = "UTC")
cron_seq("0 9 * * MON-FRI", from = start, to = end)
}
