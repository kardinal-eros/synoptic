\name{sufficient}
\alias{sufficient}
\title{
Are clusters sufficiently characterised?
}
\description{
Check for each cluster of a \code{synoptic} object if it is sufficiently characterised by character species.
}
\usage{
sufficient(x, sum.min = 100, cs.min = 20)
}
\arguments{
  \item{x}{
\code{synoptic} object.
}
  \item{sum.min}{
\code{numeric}. Minimum of the summed constancy of all character species, in percent.
}
  \item{cs.min}{
\code{numeric}. Minimum constancy of the most constant character species, in percent.
}
}
\details{
The rule follows Dengler et al. (2005). A cluster is sufficiently characterised if the constancy of its character species (see \code{\link{sp.c}}) sums up to at least \code{sum.min}, and if at least one of them reaches \code{cs.min}. A species occurring in several layers counts once, with its highest constancy.

In the original rule half of the constancy sum of differential species is added. It refers to species that differentiate only within the next higher unit. All clusters in \code{x} are compared with each other, hence each differential species is also a character species and already counted in full.

The original concept accepts one central unit without sufficient character species within each higher unit. If exactly one cluster fails, and if all clusters belong to the same higher unit, that cluster is a candidate. If several clusters fail the classification does not comply with the rule.

The result depends on the clusters included. With few or very different clusters many species meet the criterion and the rule is easily fulfilled.
}
\value{
A \code{data.frame} with one row for each cluster:
  \item{cluster}{number of the cluster}
  \item{plots}{number of plots}
  \item{character}{number of character species}
  \item{differential}{number of differential species, a subset of the character species}
  \item{cs.sum}{constancy sum of character species}
  \item{cs.max}{highest constancy of a character species, 0 if there is none}
  \item{sufficient}{\code{TRUE} if sufficiently characterised}
  \item{central}{\code{TRUE} for the only cluster that is not}
}
\references{
Dengler, J., Berg, C. & Jansen, F. (2005): New ideas for modern phytosociological monographs. \emph{Annali di Botanica nuova serie} 5: 49--66.
}
\author{
Roland Kaiser
}
\seealso{
\code{\link{synoptic}}, \code{\link{sp.c}}
}
\examples{
library(vegsoup)
x <- synoptic(fidelity(VegsoupPartition(coenoflex(), k = 3)))
sufficient(x)
}
\keyword{ methods }
