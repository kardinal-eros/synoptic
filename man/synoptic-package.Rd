\name{synoptic-package}
\alias{synoptic-package}
\docType{package}
\title{
\packageTitle{synoptic}
}
\description{
\packageDescription{synoptic}
}
\details{

The DESCRIPTION file:
\packageDESCRIPTION{synoptic}
\packageIndices{synoptic}

Tables start from an object returned by \code{\link[vegsoup]{fidelity}}. \code{\link{synoptic}} compares all clusters in a single table, \code{\link{monoptic}} summarizes each cluster in a table of its own. Both can be written to LaTeX (\code{\link{latex2}}, \code{\link{latex2triplet}}) or converted to a \code{data.frame} (\code{\link{as.data.frame.synoptic}}). See \code{vignette("synoptic")} for an introduction.
}
\author{
\packageAuthor{synoptic}

Maintainer: \packageMaintainer{synoptic}
}
\keyword{ package }

\examples{
library(vegsoup)
x <- fidelity(VegsoupPartition(coenoflex(), k = 3))

# a table of all clusters
head(as.data.frame(synoptic(x)))

# write all tables to LaTeX files
latex2triplet(x, path = tempdir())
}
