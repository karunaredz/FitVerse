\name{ranking}
\alias{ranking}
\alias{ranking.fitverse}
\alias{ranking.fitverse_censored}

\title{Extract the Ranking Table from a Fitted Object}

\description{
Retrieves the ranking table from a \code{fitverse} or
\code{fitverse_censored} object without using the \code{$} operator.
For ordinary fits, the table contains one row per candidate distribution.
For censored fits, it contains the supported candidate models sorted by the
selected information criterion.
}

\usage{
ranking(object, \dots)
\method{ranking}{fitverse}(object, \dots)
\method{ranking}{fitverse_censored}(object, \dots)
}

\arguments{
  \item{object}{A \code{fitverse} or \code{fitverse_censored} object.}
  \item{\dots}{Passed to methods.}
}

\value{
A data frame. Ordinary fits include columns such as \code{Rank},
\code{Distribution}, \code{Method}, \code{AIC}, \code{BIC}, and available
goodness-of-fit summaries. Censored fits include \code{Rank},
\code{Distribution}, \code{LogLik}, \code{AIC}, \code{BIC}, and
\code{Converged}.
}

\examples{
\donttest{
  set.seed(1)
  x   <- rgamma(200, shape = 2, rate = 0.5)
  fit <- fitverse(x, dists = c("gamma", "lognormal"), plot = FALSE, verbose = FALSE)
  r   <- ranking(fit)
  head(r)
}
}

\seealso{
\code{\link{fitverse}}, \code{\link{all_fits}}, \code{\link{summary.fitverse}}
}

\author{
Karuna G. Reddy \email{karuna.reddy@auckland.ac.nz} \cr
M. G. M. Khan \email{mgm.khan@usp.ac.fj}
}

\keyword{methods}
