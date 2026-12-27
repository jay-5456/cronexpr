\name{cron_parse}
\alias{cron_parse}
\alias{format.cronexpr}
\alias{as.character.cronexpr}
\alias{print.cronexpr}
\title{Parse a Cron Expression}
\usage{
cron_parse(expr, match_mode = c("vixie", "and"))

\method{format}{cronexpr}(x, ...)

\method{as.character}{cronexpr}(x, ...)

\method{print}{cronexpr}(x, ...)
}
\arguments{
\item{expr}{A single character string containing a five-field cron expression
or supported \code{@} shorthand, or an existing \code{"cronexpr"} object.}

\item{match_mode}{Character string controlling how day-of-month (\code{dom})
and day-of-week (\code{dow}) interact when both are restricted (neither is
\code{*}). \code{"vixie"} (default) uses standard Vixie cron semantics (a date
matches if either \code{dom} OR \code{dow} matches). \code{"and"} requires
both \code{dom} AND \code{dow} to match.}

\item{x}{A \code{"cronexpr"} object.}

\item{...}{Additional arguments (unused).}
}
\value{
\code{cron_parse()} returns an S3 object of class \code{"cronexpr"} containing
the original and canonical expressions, expanded integer vectors for each
field (\code{minute}, \code{hour}, \code{dom}, \code{month}, \code{dow}),
\code{raw_fields}, wildcard flags (\code{dom_star}, \code{dow_star}), and
\code{match_mode}.

\code{format()} and \code{as.character()} return the canonical five-field cron
string. \code{print()} prints a summary and returns \code{x} invisibly.
}
\description{
Parses and validates a standard five-field cron expression (minute, hour,
day-of-month, month, day-of-week) or a standard \code{@} shorthand
(\code{@yearly}, \code{@annually}, \code{@monthly}, \code{@weekly},
\code{@daily}, \code{@midnight}, \code{@hourly}) into a structured
\code{"cronexpr"} object.
}
\details{
Supported field ranges are minutes (\code{0-59}), hours (\code{0-23}),
day-of-month (\code{1-31}), month (\code{1-12} or \code{JAN-DEC}), and
day-of-week (\code{0-7}, where both \code{0} and \code{7} represent Sunday,
or \code{SUN-SAT}). Names are case-insensitive. Wildcards (\code{*}), lists
(\code{1,15}), ranges (\code{9-17}), and steps (\code{*/15}, \code{0-30/5},
\code{5/15}) are supported in every field.
}
\examples{
cron_parse("*/15 9-17 * * MON-FRI")
cron_parse("@daily")
cron_parse("0 9 13 * FRI", match_mode = "and")
}
