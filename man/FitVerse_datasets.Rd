\name{FitVerse_datasets}
\alias{FitVerse_datasets}
\alias{concrete.csv}
\alias{danish_fire_grouped.csv}
\title{Documented Example Data Bundled with FitVerse}
\description{
FitVerse includes two example CSV files in \code{inst/extdata/}. Their source information is recorded in \code{inst/extdata/README.txt}.
}
\format{
\describe{
  \item{\code{concrete.csv}}{Concrete mix measurements and compressive strength for 1,030 observations. The \code{Strength} column is measured in MPa.}
  \item{\code{danish_fire_grouped.csv}}{Grouped Danish fire-loss observations. Consult the file header for source, grouping, and truncation notes.}
}
}
\details{
The package does not bundle the previously listed Fiji river, wind, rainfall, insurance, or reliability examples because their provenance was not documented. For sourced annual peak streamflow data, see \code{lmomco::USGSsta01515000peaks}; for Danish fire-loss observations, see \code{fitdistrplus::danishuni}.
}
\seealso{\code{\link{fitverse}}, \code{\link{fitverse_grouped}}}
\examples{
path <- system.file("extdata", "concrete.csv", package = "FitVerse")
stopifnot(file.exists(path))
dat <- read.csv(path)
summary(dat$Strength)
}
\author{Karuna G. Reddy \email{karuna.reddy@auckland.ac.nz}}
\keyword{datasets}
