\name{cron_explain}
\alias{cron_explain}
\title{Explain Cron Expressions in Plain English}
\usage{
cron_explain(expr, match_mode = c("vixie", "and"))
}
\arguments{
\item{expr}{A character vector of cron expressions, or a single
\code{"cronexpr"} object.}

\item{match_mode}{Either \code{"vixie"} (default) or \code{"and"}. Controls
whether restricted day-of-month and day-of-week clauses are joined with
\code{"or"} or \code{"and"}.}
}
\value{
A character vector of the same length as \code{expr} (length \code{1} for a
\code{"cronexpr"} object).
}
\description{
Translates one or more cron expressions (or \code{"cronexpr"} objects) into
concise, human-readable English descriptions.
}
\examples{
cron_explain("*/15 9-17 * * MON-FRI")
cron_explain(c("@daily", "0 9 13 * FRI"))
cron_explain("0 9 13 * FRI", match_mode = "and")
}
