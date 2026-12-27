\name{latex2}
\alias{latex2}
\alias{latex2.synoptic}
\alias{latex2.monoptic}
\alias{latex2triplet}
\alias{template2}
\title{
Write table to Latex
}
\description{
A simple interface to write a file that can be typeset with LaTeX.
}
\usage{
latex2(obj, file = "foo.tex", faithful = TRUE, abundance = 0,
       taxa.width = 70, layer.width = NULL, col.width = NULL,
       unit = "mm", paper = "a3paper", warn = FALSE, fontsize = "10pt",
       lang = c("en", "de"), clusters = NULL,
       constancy = c("percent", "class"), label = "THELABEL")

latex2triplet(obj, stat.min = 0.4, p.max = 0.05, paper = c("a4paper", "a4paper", "a4paper"),
       taxa.width = c(70,70,70), fontsize = c("10pt", "10pt", "10pt"),
       file = c("faithful.tex","remaining.tex","monoptic.tex"),
       path = tempdir(), suffix = NULL, p.adjust = "none", pr.min = 1,
       criterion = c("fidelity", "character", "differential", "tsiripidis"),
       plot.size = c("plsx", "plsy"), ...)

template2(paper = "a4paper", color = "lightgray", fontsize = "10pt",
          margin = NULL, lang = "en")
}
\arguments{
  \item{obj}{
\code{synoptic} object.
}
  \item{file}{
\code{character}. A file name with extension. For \code{latex2triplet} a vector
of length three, giving the names for faithful species, remaining species and
the monoptic tables.
}
  \item{faithful}{
\code{logical}. If \code{TRUE} subset only faithful species.
}
  \item{abundance}{
\code{numeric}. Abundance threshold value for species in the table footer.
The default of \code{abundance = 0} suppresses the creation of a table footer.
}
  \item{taxa.width}{
\code{numeric}. Width of the column containing scientific species names.
See also \code{unit}.
}
  \item{layer.width}{
\code{numeric}. Minimum width of the column containing the layer assignment. The
default \code{NULL} uses the natural width.
}
  \item{col.width}{
\code{numeric}. Minimum width of remaining columns. The default \code{NULL} uses the
natural width.
}
  \item{unit}{
\code{character}. Any unit suitable for LaTeX. Applies to all widths.
}
  \item{warn}{
\code{logical}. Print warnings.
}
  \item{paper}{
\code{character}. Standard LaTex paper size.
}
  \item{fontsize}{
\code{character}. Standard LaTex font size.
}
  \item{color}{
\code{character}. Color definition for LaTex packages \emph{xcolor}
and \emph{colortbl}.
}
  \item{margin}{
\code{character}. Page margins including unit, e.g. \code{"15mm"}. The default
\code{NULL} uses the margins of LaTex package \emph{geometry}.
}
  \item{path}{
\code{character}. File path.
}
  \item{stat.min}{
\code{numeric}. Threshold value of fidelity statistics.
}
  \item{p.max}{
\code{numeric}. Threshold value of fisher test.
}
  \item{suffix}{
\code{character}. String to be pasted to file names.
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
  \item{lang}{
\code{character}. Language of captions and column names, either \code{"en"} or
\code{"de"}.
}
  \item{clusters}{
\code{character}. Names of the clusters, one for each cluster. The default
\code{NULL} uses cluster numbers. Long names widen the columns of synoptic tables.
}
  \item{constancy}{
\code{character}. Give constancy as \code{"percent"} or \code{"class"}, see
\code{\link{cs.class}}.
}
  \item{label}{
\code{character}. LaTeX label of the table. For \code{'monoptic'} objects the
number of the cluster is appended, e.g. \code{THELABEL-1}.
}
  \item{\dots}{
Further arguments passed to \code{latex2}, e.g. \code{lang} or \code{clusters}.
}
}
\details{
\code{latex2} can be used in three flavors. Given an object of class
\code{'synoptic'} \code{latex2(obj, faithful = TRUE)} generates a table of 
faithful species only, whereas setting \code{faithful = FALSE} will produce 
a table of all remaining species not meeting the threshold of \code{stat.min}. 

With objects of class \code{'monoptic'} \code{latex2} prints a series of
tables, where each partition is summarized independently.

\code{latex2triplet} produces all three versions in a single step by 
internal calls to \code{synoptic} and \code{monoptic}. Files are 
named according to argument \code{file} and can be expanded with argument 
\code{suffix} if the default file names are acceptable. In any case, the 
function asks for an argument \code{path} to which files are written. 
Parameters \code{paper} are applied according to the types of output indicated 
by argument \code{file}. If there are no faithful, or no remaining species, the 
respective file is not written and a warning is raised.

For objects of class \code{'monoptic'} the abundance threshold is estimated for 
each partition as 10 percent of plots if argument \code{abundance} is missing. 
All species are shown if none exceeds the threshold, e.g. in partitions with a
single plot.

The head of synoptic tables gives the number of plots, the median plot size in square metres and the mean number of species per plot for each cluster. In the tables for objects of class \code{'monoptic'} these numbers are part of the caption. Shaded cells mark a significant Fisher test, or the cluster a species is faithful to if argument \code{criterion} of \code{\link{synoptic}} is not \code{"fidelity"}.

The characters \verb{&}, \verb{\%}, \verb{_} and \verb{#} in taxon names are escaped,
unless they are already preceded by a backslash.
}
\value{
In case of \code{template} a list of characters, other wise a file written
to disk.
}
\author{
Roland Kaiser
}
\seealso{
\code{\link{Latex}}
}
\examples{
library(vegsoup)
#	dummy example with simulated data
x <- synoptic(fidelity(VegsoupPartition(coenoflex(), k = 3)))

# generate LaTex file
latex2(x, file = tempfile()) # default is faithful = TRUE
latex2(x, file = tempfile(), faithful = FALSE)

# German text, named clusters and constancy classes
latex2(x, file = tempfile(), lang = "de", clusters = c("A", "B", "C"),
       constancy = "class")

x <- monoptic(fidelity(VegsoupPartition(coenoflex(), k = 3)))

# generate LaTex file
latex2(x, file = tempfile())

# all three modes at once
x <- fidelity(VegsoupPartition(coenoflex(), k = 3))

latex2triplet(x, path = tempdir())

}
\keyword{ file }
\keyword{ misc }
