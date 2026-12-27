\name{longtable}
\alias{longtable}
\alias{longtable.synoptic}
\alias{longtable.monoptic}
\alias{glyphs}
\alias{minwidth}
\alias{escape.tex}
\alias{caption}
\alias{footer}
\alias{list2tex}
\alias{list2tex.synoptic}
\alias{list2tex.monoptic}
\alias{multicolumn}
\alias{begin.longtable}
\title{
Function to construct LaTex commands.
}
\description{
LaTex utility functions to create longtable structure.
}
\usage{
longtable(x, y, stat.min = NULL, taxa.width = 70, layer.width = NULL, col.width = NULL,
          columntype = "p", unit = "mm", nc = NULL, nc.n = NULL, k, seperate = TRUE,
          what = "layer", abundance = 0, columns = 2, lang = "en",
          clusters = NULL, constancy = "percent", label = "THELABEL")
list2tex(x, seperate, what, constancy = "percent")
begin.longtable(width = 0, columntype = "p", unit = "mm")
multicolumn(text = "NULL", format = "c", number = 1, newline = FALSE, textbf = FALSE)
caption(stat.min = NULL, what = c("synoptic", "monoptic"), nc.n = NULL, sp = NULL, k = NULL,
        p.method = "none",
        stat.method = NULL, p.max = NULL, pr.min = 1, lang = "en",
        criterion = "fidelity", nc.ps = NA, nc.rn = NA)
footer(x, columns = 2, abundance, lang = "en", clusters = NULL)
minwidth(text, width = NULL, unit = "mm")
glyphs(x)
escape.tex(x)
}

\arguments{
  \item{x}{
\code{synoptic} object giving the main table content
}
  \item{y}{
\code{synoptic} object giving the content of the table footer (usually the rare species).
}
  \item{stat.min}{
\code{numeric}. Threshold value of fidelity statistics. If \code{NULL} obtained from \code{x}. See function \code{\link{synoptic}}.
}
  \item{sp}{
\code{numeric}. Number of species.
}
  \item{p.method}{
\code{character}. Method used to adjust p-values, see \code{\link{p.method}}.
}
  \item{stat.method}{
\code{character}. Name of the fidelity measure, not mentioned if \code{NULL}.
}
  \item{p.max}{
\code{numeric}. Threshold value of Fisher test, not mentioned if \code{NULL}.
}
  \item{pr.min}{
\code{numeric}. Minimum number of occurrences for private species.
}
  \item{criterion}{
\code{character}. Criterion for faithful species, see \code{\link{synoptic}}.
}
  \item{nc.ps, nc.rn}{
\code{numeric}. Median plot size and mean species richness, see \code{\link{nc.ps}}. Not mentioned if \code{NA}.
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
\code{character}. LaTeX label of the table. }
  \item{taxa.width}{
\code{numeric}. Width of the column containing scientific species names.
}
  \item{layer.width}{
\code{numeric}. Minimum width of the column containing the layer assignment, natural width if \code{NULL}.
}
  \item{col.width}{
\code{numeric}. Minimum width of remaining columns, natural width if \code{NULL}.
}
  \item{columntype}{
\code{character}. LaTex column type to apply.
}
  \item{unit}{
\code{character}. Any unit suitable for Latex.
}
  \item{nc}{
\code{numeric}. If \code{NULL} obtained from \code{x}, see \code{\link{nc}}.
}
  \item{nc.n}{
\code{numeric}. If \code{NULL} obtained from \code{x}, see \code{\link{nc.n}}.
}
  \item{k}{
\code{numeric}. Useful for class monoptic only.
}
  \item{seperate}{
\code{logical}. If \code{TRUE} add seperating lines.
}
  \item{what}{
\code{character}. Either \code{"layer"} or \code{"cluster"}.
}
  \item{abundance}{
\code{numeric}. Abundance threshold for species to be omitted from the main
and put to the table footer.
}
  \item{columns}{
\code{numeric}. Number of columns in table footer.
}
  \item{width}{
\code{numeric}. Width of columns. See arguments \code{unit} and \code{columntype}.
}
  \item{text}{
\code{character}. A character string.
}
  \item{format}{
\code{character}. A LaTex column format. See \code{\link{template2}} and the custom column type defined in the preamble.
}
  \item{number}{
\code{numeric}. Number of columns in table footer.
}
  \item{newline}{
\code{logical}. Apply LaTex \emph{\\tabularnewline} command instead of \emph{\\\\}
}
  \item{textbf}{
\code{logical}. Use bold face.
}
}
\details{
These are all helper function applied by \code{latex2}.

\code{escape.tex} escapes the characters \verb{&}, \verb{\%}, \verb{_} and \verb{#} in a character vector, unless they are already preceded by a backslash.

\code{minwidth} sets a minimum width in a table cell, text wider than that is not affected.
}
\value{
\code{character}.
}
\author{
Roland Kaiser
}
\seealso{
\code{\link{latex2}}
}
\examples{
library(vegsoup)
x <- synoptic(fidelity(VegsoupPartition(coenoflex(), k = 3)))

# LaTeX code without preamble, e.g. to be included in another document
head(longtable(x), 10)

multicolumn("Taxon", textbf = TRUE)
escape.tex("A & B")
}
\keyword{ file }
\keyword{ utilities }
