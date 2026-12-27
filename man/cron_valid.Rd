\name{cron_valid}
\alias{cron_valid}
\title{Validate Cron Expressions}
\usage{
cron_valid(expr, match_mode = c("vixie", "and"))
}
\arguments{
\item{expr}{A character vector of cron expressions.}

\item{match_mode}{Character string passed to \code{\link{cron_parse}}, either
\code{"vixie"} (default) or \code{"and"}.}
}
\value{
A logical vector of the same length as \code{expr}. \code{NA} entries and
non-character inputs return \code{FALSE}.
}
\description{
Checks whether each element of \code{expr} is a valid five-field cron
expression or supported \code{@} shorthand without raising an error.
}
\examples{
cron_valid(c("0 9 * * 1-5", "@weekly", "61 * * * *", NA))
}
