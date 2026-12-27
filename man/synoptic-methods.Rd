\encoding{UTF-8}

\name{synoptic-methods}

\alias{synoptic-methods}
\alias{nc}
\alias{nc.n}
\alias{nc.ps}
\alias{nc.rn}
\alias{criterion}
\alias{sp.c}
\alias{sp.d}
\alias{sp.t}
\alias{stat.min}
\alias{p.max}
\alias{p.method}
\alias{pr.min}
\alias{stat.method}
\alias{fm}
\alias{fm.m}
\alias{cs}
\alias{cs.class}
\alias{ct}
\alias{oc}
\alias{fq}
\alias{ll}
\alias{ll.o}
\alias{tt}
\alias{d}
\alias{dc}
\alias{ft.t}
\alias{ft.s}
\alias{ft.n}
\alias{ft.c}
\alias{ff}
\alias{ft.any}
\alias{q0}
\alias{q0.25}
\alias{q0.5}
\alias{q0.75}
\alias{q1}
\alias{qs}
\alias{pr}

\title{
 Get components of synoptic objects.
}
\description{
 A set of simple functions to obtain components, summary tables or index-like
 vectors and matrices of \verb{synoptic} and/or \verb{monoptic} objects.
 The function names are held as short as possible, reoccurring acronyms include
 the following: \emph{ft} stands for Fisher test and \emph{fm} for fidelity measure.
}
\usage{
nc(x)
nc.n(x)
nc.ps(x)
nc.rn(x)

criterion(x)
stat.min(x)
p.max(x)
p.method(x)
pr.min(x)
stat.method(x)

fm(x)
fm.m(x)

cs(x)
cs.class(x)
ct(x)
oc(x)
fq(x)

ll(x)
ll.o(x)
tt(x)

d(x)
dc(x)
sp.c(x)
sp.d(x)
sp.t(x)

ft.t(x)
ft.s(x)
ft.n(x)
ft.c(x)
ft.any(x)

ff(x)

q0(x)
q0.25(x)
q0.5(x)
q0.75(x)
q1(x)
qs(x)

pr(x)
}

\arguments{
 \item{x}{
  \code{synoptic} object.
 }

}

\details{

 The methods have the following meaning for \verb{synoptic} objects.
 

 \describe{
  \item{ \code{nc} }{
    Returns number of clusters.
  }
  \item{ \code{nc.n} }{
    Returns number of plots per cluster.
  }
  \item{ \code{nc.ps} }{
    Returns the median plot size per cluster, \code{NA} if not available.
  }
  \item{ \code{nc.rn} }{
    Returns the mean number of species per plot for each cluster. A species
    occurring in several layers counts once.
  }
  \item{ \code{criterion} }{
    Reports the criterion for faithful species, see \code{\link{synoptic}}.
  }
  \item{ \code{stat.min} }{
    Reports the applied threshold value for fidelity statistic.
  }
  \item{ \code{p.max} }{
    Reports the applied threshold value of Fisher test.
  }
  \item{ \code{p.method} }{
    Reports the method used to adjust p-values of the Fisher test.
  }
  \item{ \code{pr.min} }{
    Reports the minimum number of occurrences for private species.
  }
  \item{ \code{stat.method} }{
    Reports the name of the fidelity measure.
  }
  \item{ \code{fm} }{
    Returns fidelity values.
  }
  \item{ \code{fm.m} }{
    Returns the cluster with highest fidelity value for each species.
  }
  \item{ \code{cs} }{
    Returns a constancy table.
  }
  \item{ \code{cs.class} }{
    Returns a table of constancy classes, I (up to 20 percent), II (40), III (60),
    IV (80) and V (100). Absent species give an empty string.
  }
  \item{ \code{ct} }{
    Returns a contingency table.
  }
  \item{ \code{oc} }{
    Returns a logical matrix of species occurrences in clusters.
  }
  \item{ \code{fq} }{
    Returns species frequencies.
  }
  \item{ \code{ll} }{
    Returns layer assignments.
  }
  \item{ \code{ll.o} }{
    Returns layer assignments as ordered integer (see
    \code{\link[vegsoup:layernumber]{layernumber}}).
  }
  \item{ \code{tt} }{
    Returns scientific species names.
  }
  \item{ \code{d} }{
    Returns \verb{TRUE} for faithful species, those with fidelity values
    and Fisher test above threshold (\verb{stat.min} and \verb{p.max}) in
    at least in one cluster. If \code{criterion(x)} is not \code{"fidelity"}
    the character or differential species are returned instead.
  }
  \item{ \code{sp.c}, \code{sp.d} }{
    Return a logical matrix of character and differential species in clusters,
    see \code{\link{synoptic}}. They do not depend on argument \code{criterion}.
  }
  \item{ \code{sp.t} }{
    Returns a character matrix of differential species according to Tsiripidis et al. (2009),
    \verb{p} (positive), \verb{n} (negative), \verb{pn} (positive-negative) or \verb{-},
    see \code{\link{synoptic}}. It does not depend on argument \code{criterion}.
  }
  \item{ \code{dc} }{
    Returns \verb{TRUE} for faithful species, as above, but only in a
    particular partition, hence only applicable for class
    \verb{monoptic}.
  }
  \item{ \code{ft.t} }{
    Reports if Fisher test is within threshold \verb{p.max}.
  }
  \item{ \code{ft.s} }{
    Returns Fisher test significance symbols.
  }
  \item{ \code{ft.n} }{
    Reports the number of clusters with significant Fisher test (see \verb{p.max}).
  }
  \item{ \code{ft.c} }{
    Returns the clusters for which a Fisher test is significant.
  }
  \item{ \code{ff} }{
    Reports species with at least one significant Fisher test (\verb{p.max})
    that are not faithful in the sense of \code{d}, because the fidelity value of
    the respective cluster is below threshold \verb{stat.min}.
  }
  \item{ \code{ft.any} }{
    Reports if at least one species is significant for a Fisher test
    in any cluster.
  }
  \item{ \code{q0}, \code{q0.25}, \code{q0.5}, \code{q0.75}, \code{q1} }{
    Get abundance quantiles (min, lower, median, upper, max).
  }
  \item{ \code{qs} }{
    Reports if cover is back transformed. If \code{TRUE} abundance quantiles
    are available in original abundance scale, otherwise class midpoints are
    returned.
  }
  \item{ \code{pr} }{
    Reports the private species, those occurring in a particular cluster only,
    with at least \code{pr.min} occurrences. Only applicable for class \verb{monoptic}.
  }
 }

}

\value{
 The functions are grouped by their returned class and/or mode. Except
 otherwise mentioned the function return objects equal to \verb{length(x)}.

 \describe{

  \item{
    \code{nc},
    \code{nc.n},
    \code{stat.min},
    \code{p.max},
    \code{fm.m},
    \code{fq},
    \code{ll.o},
    \code{ft.n}
  }{
    Return \verb{numeric} vectors. \code{stat.min} and \code{p.max} return
    vectors of length 1, the remaining functions vectors of \code{length(x)},
    the number of species and species layer replicates, respectively.
  }

  \item{
    \code{ll},
    \code{tt}
  }{
    Return a \verb{character} vector.
  }

  \item{
    \code{d},
    \code{ff},
    \code{ft.any},
    \code{pr}
  }{
    Return \verb{logical} vectors, \code{ft.any} of length 1.
  }

  \item{
    \code{fm},
    \code{cs},
    \code{ct},
  }{
    Return a \verb{matrix} of mode \verb{numeric} with as many columns as there
    are clusters (\code{nc(x)}).
  }

  \item{
    \code{oc}
  }{
    Return a \verb{matrix} of mode \verb{logical} with as many columns as there
    are clusters (\code{nc(x)}).
  }

  \item{
     \code{ft.t}
  }{
    Returns a \verb{logical} vector signifying if Fisher test threshold
    (\verb{p.max}) is achieved.
  }

  \item{
    \code{ft.s}
  }{
    Returns a \verb{matrix} of mode \verb{character}
  }

  \item{
    \code{ft.c}
  }{
    Returns a \verb{list} of \verb{numeric} vectors
  }
 }
}

\author{
Roland Kaiser
}
\examples{
# a dummy example using simulated data
library(vegsoup)
xx <- fidelity(VegsoupPartition(coenoflex(), k = 3))
x <- synoptic(xx)

# show object
x

# number of clusters
nc(x)
# number of samples per cluster
nc.n(x)
# threshold value fidelity statistic
stat.min(x)
# threshold value Fisher test
p.max(x)
# fidelity values
fm(x)
# cluster with highest fidelity
fm.m(x)
# constancy table
cs(x)
# constancy classes
cs.class(x)
# contingency table
ct(x)
# matrix of species occurences
oc(x)
# species frequencies
fq(x)
# layer assigment
ll(x)
# layer assignments as ordered integer
ll.o(x)
# scientific species name
tt(x)

# TRUE if faithful species
d(x)
# Fisher test is within threshold
ft.t(x)
# Fisher test significance symbols
ft.s(x)
# number of clusters with significant Fisher test
ft.n(x)
# clusters for which Fisher test is significant
ft.c(x)
# at least one significant Fisher test, but not faithful
ff(x)
# at least one species is significant for a Fisher test
ft.any(x)
}
\keyword{ methods }

