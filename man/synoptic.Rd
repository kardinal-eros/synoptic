\name{synoptic}
\alias{synoptic}
\alias{print.synoptic}
\alias{summary.synoptic}

\title{
Create synoptic objects.
}
\description{
Create an object of class \code{synoptic} from a \code{\linkS4class{VegsoupPartitionFidelity}} object.
}
\usage{
synoptic(obj, stat.min = 0.4, p.max = 0.05, coverscale = TRUE, p.adjust = "none", pr.min = 1)
}
\arguments{
  \item{obj}{
\code{VegsoupFidelity} object.
}
  \item{stat.min}{
\code{numeric}. Threshold value of fidelity statistics.
}
  \item{p.max}{
\code{numeric}. Threshold value of fisher test.
}
  \item{coverscale}{
\code{logical}. Report quantiles in original abundance scale.
}
  \item{p.adjust}{
\code{character}. Method to adjust the p-values of the Fisher test for multiple
testing, one of \code{\link[stats]{p.adjust.methods}}, e.g. \code{"BH"}. The default
\code{"none"} applies no adjustment.
}
  \item{pr.min}{
\code{numeric}. Minimum number of occurrences for a species to be reported as
private to a cluster. The default \code{1} includes single records.
}
}

\details{
The function processes an object of class \verb{VegsoupPartitionFidelity} and returns an object of class \verb{synoptic} containing all necessary information for the generation of synoptic vegetation tables.

Significance symbols of the fisher test are given for values not exceeding \code{p.max}: \verb{***} (p <= 0.001), \verb{**} (p <= 0.01), \verb{*} (p <= 0.05) and \verb{.} (p > 0.05).

Each species is tested against each cluster. If \code{p.adjust} is given, all these tests are adjusted together, and \code{p.max} as well as the significance symbols refer to the adjusted p-values. The method is mentioned in the table caption.
}

\value{
An object of class \verb{synoptic}.
}

\author{
Roland Kaiser
}
\seealso{
\code{\link{monoptic}}, \code{\link{as.data.frame.synoptic}}
}
\examples{
library(vegsoup)
xx <- fidelity(VegsoupPartition(coenoflex(), k = 3))
x <- synoptic(xx)

x

# adjust p-values for multiple testing
synoptic(xx, p.adjust = "BH")

# generate LaTex file
latex2(x, file = tempfile())
}
\keyword{ methods }
