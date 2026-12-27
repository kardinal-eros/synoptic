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
synoptic(obj, stat.min = 0.4, p.max = 0.05, coverscale = TRUE, p.adjust = "none", pr.min = 1,
         criterion = c("fidelity", "character", "differential", "tsiripidis"),
         plot.size = c("plsx", "plsy"))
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
  \item{criterion}{
\code{character}. Criterion for faithful species. The default \code{"fidelity"} uses the fidelity measure and \code{stat.min}, \code{"character"}, \code{"differential"} and \code{"tsiripidis"} compare constancy between clusters, see details.
}
  \item{plot.size}{
\code{character}. Variables in the sites data giving the plot size, either the two side lengths in metres or a single variable with the area in square metres. Plot size is omitted from tables if the default variables do not exist, or if \code{NULL}.
}
}

\details{
The function processes an object of class \verb{VegsoupPartitionFidelity} and returns an object of class \verb{synoptic} containing all necessary information for the generation of synoptic vegetation tables.

Significance symbols of the fisher test are given for values not exceeding \code{p.max}: \verb{***} (p <= 0.001), \verb{**} (p <= 0.01), \verb{*} (p <= 0.05) and \verb{.} (p > 0.05).

Each species is tested against each cluster. If \code{p.adjust} is given, all these tests are adjusted together, and \code{p.max} as well as the significance symbols refer to the adjusted p-values. The method is mentioned in the table caption.

Argument \code{criterion} selects the rule for faithful species, see \code{\link{d}}. All rules but \code{"tsiripidis"} require that the Fisher test does not exceed \code{p.max} in the same cluster.
\describe{
  \item{\code{"fidelity"}}{The fidelity value reaches \code{stat.min}.}
  \item{\code{"character"}}{The constancy is at least twice as high as in any other cluster.}
  \item{\code{"differential"}}{As before, but the constancy is also at least 10 percentage points higher than in any other cluster, where it does not exceed 20 percent.}
  \item{\code{"tsiripidis"}}{The species is positively differentiating for the cluster by the algorithm of Tsiripidis et al. (2009), see \code{\link[vegsoup]{differential}}.}
}
Criteria \code{"character"} and \code{"differential"} follow Dengler et al. (2005). They compare the clusters in \code{obj} with each other. Whether a species is a character species beyond that depends on the vegetation types included. Both are always computed, see \code{\link{sp.c}} and \code{\link{sp.d}}.

Criterion \code{"tsiripidis"} also finds species that differentiate several clusters together. The Fisher test is not considered, because the algorithm does not account for the number of plots. A message names clusters with less than 20 plots, where results may be unreliable. In tables made with \code{\link{latex2}} constancy is set in bold face if a species is positively differentiating, in italics if negatively and in bold italics if positively-negatively. The result is always computed, see \code{\link{sp.t}}.
}

\value{
An object of class \verb{synoptic}.
}

\references{
Dengler, J., Berg, C. & Jansen, F. (2005): New ideas for modern phytosociological monographs. \emph{Annali di Botanica nuova serie} 5: 49--66.

Tsiripidis, I., Bergmeier, E., Fotiadis, G. & Dimopoulos, P. (2009): A new algorithm for the determination of differential taxa. \emph{Journal of Vegetation Science} 20: 233--240.
}
\author{
Roland Kaiser
}
\seealso{
\code{\link{monoptic}}, \code{\link{sufficient}}, \code{\link{as.data.frame.synoptic}}
}
\examples{
library(vegsoup)
xx <- fidelity(VegsoupPartition(coenoflex(), k = 3))
x <- synoptic(xx)

x

# adjust p-values for multiple testing
synoptic(xx, p.adjust = "BH")

# character species based on constancy
synoptic(xx, criterion = "character")

# differential species of one or several clusters
synoptic(xx, criterion = "tsiripidis")

# generate LaTex file
latex2(x, file = tempfile())
}
\keyword{ methods }
