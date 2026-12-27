\name{monoptic}
\alias{monoptic}
\alias{print.monoptic}

\title{
Create monoptic objects.
}
\description{
Create an object of class \code{monoptic} where clusters are separated from a \code{\linkS4class{VegsoupPartitionFidelity}} object.
}
\usage{
monoptic(obj, stat.min = 0.4, p.max = 0.05, coverscale = TRUE, p.adjust = "none", pr.min = 1,
         criterion = c("fidelity", "character", "differential", "tsiripidis"),
         plot.size = c("plsx", "plsy"))
}
\arguments{
  \item{obj}{
\code{synoptic} object.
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
  \item{criterion}{
\code{character}. Criterion for faithful species. The default \code{"fidelity"} uses the fidelity measure and \code{stat.min}, \code{"character"}, \code{"differential"} and \code{"tsiripidis"} compare constancy between clusters, see \code{\link{synoptic}}.
}
  \item{plot.size}{
\code{character}. Variables in the sites data giving the plot size, either the two side lengths in metres or a single variable with the area in square metres. Plot size is omitted from tables if the default variables do not exist, or if \code{NULL}.
}
}

\details{
The function processes an object of class \verb{VegsoupPartitionFidelity} and returns an object of class \verb{monoptic} containing all information separated into clusters. Internally \verb{synoptic} is called first.
}

\value{
An object of class \verb{monoptic}.
}

\author{
Roland Kaiser
}
\seealso{
\code{\link{synoptic}}
}
\examples{
library(vegsoup)
xx <- fidelity(VegsoupPartition(coenoflex(), k = 3))
x <- monoptic(xx)

x

# generate LaTex file
#latex2(x, file = tempfile())
}
\keyword{ methods }
