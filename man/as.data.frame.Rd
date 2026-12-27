\name{as.data.frame.synoptic}
\alias{as.data.frame.synoptic}
\alias{as.data.frame.monoptic}

\title{
Coerce to a data.frame
}
\description{
Get the content of \code{synoptic} and \code{monoptic} objects as a \code{data.frame}, e.g. to write a CSV file.
}
\usage{
\method{as.data.frame}{synoptic}(x, row.names = NULL, optional = FALSE, long = FALSE, ...)

\method{as.data.frame}{monoptic}(x, row.names = NULL, optional = FALSE, ...)
}
\arguments{
  \item{x}{
\code{synoptic} or \code{monoptic} object.
}
  \item{row.names}{
\code{NULL} or a vector giving the row names.
}
  \item{optional}{
not used.
}
  \item{long}{
\code{logical}. If \code{TRUE} return one row for each species and cluster.
}
  \item{\dots}{
not used.
}
}
\details{
Constancy and frequency are given as numbers, fidelity values are not multiplied by 100. The order of species in \code{x} is retained. Column \code{p.value} contains the adjusted p-values if argument \code{p.adjust} was used in \code{\link{synoptic}}.
}
\value{
A \code{data.frame}. For \code{synoptic} objects it has one row for each species (and layer), and the columns \code{constancy}, \code{contingency}, \code{fidelity}, \code{p.value}, \code{character}, \code{differential} and \code{tsiripidis} are repeated for each cluster, with the cluster number as suffix.

With \code{long = TRUE}, and for \code{monoptic} objects, there is one row for each species and cluster. Abundance quantiles (\code{q0} to \code{q1}) and private species are included, and \code{faithful} refers to the particular cluster and to argument \code{criterion} of \code{\link{synoptic}}. Objects of class \code{monoptic} contain only species occurring in the cluster. Column \code{cluster} is missing if a single element of a \code{monoptic} list is supplied.
}
\author{
Roland Kaiser
}
\seealso{
\code{\link{synoptic}}, \code{\link{monoptic}}
}
\examples{
library(vegsoup)
xx <- fidelity(VegsoupPartition(coenoflex(), k = 3))
x <- as.data.frame(synoptic(xx))
head(x)

write.csv(x, tempfile(fileext = ".csv"), row.names = FALSE)

head(as.data.frame(monoptic(xx)))
}
\keyword{ manip }
