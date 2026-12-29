###  subsetting and mutation methods
#	list of monoptic objects as returned by monoptic()
"[[.monoptic" <- function (x, ...) {
    c <- oldClass(x)
    class(x) <- NULL
    r <- NextMethod("[[")
    class(r) <- c[ -grep("list", c) ]
    return(r)
}

#	monoptic object
"[.monoptic" <- function (x, ...) {
    c <- oldClass(x)
    class(x) <- NULL
    r <- NextMethod("[")
    class(r) <- c
    return(r)
}

#	synoptic object
"[.synoptic" <- function (x, ...) {
    c <- oldClass(x)
    class(x) <- NULL
    r <- NextMethod("[")
    class(r) <- c
    return(r)
}


###	section of pointer (index) functions
#	for acronyms see the naming scheme in synoptic-methods.R
#	.ij = index to cells, row i and column j
#	ft.s.ij = fisher test, symbols, cell index, as ft.s but logical matrix with TRUE for sig.
ft.s.ij   <- function (x) {
	r <- ft.s(x)
	r <- r != ""
	return(r)
}	
#	ft.c.ij = fisher test, clusters, cell index, index function to cells of species by cluster groups
ft.c.ij <- function (x) {
	r <- tb.0(x)
	mode(r) <- "logical"
	r[] <- FALSE
	r1 <- ft.c(x)
	r2 <- names(r1)
	for (i in r2) r[i, r1[ r2 == i ][[1]] ] <- TRUE	
	return(r)	
}
#	ft.c2 = second form of ft.c, numeric matrix with cluster numbers in cells of species by cluster groups
ft.c2 <- function (x) {
	r <- ft.c.ij(x)
	mode(r) <- "numeric"
	for (i in 1:ncol(r)) {
		ri <- r[, i]
		r[ri == 1, i] <- i
	}
	return(r)
}
#	ft.nc.c = fisher test, cluster numbers, like ft.c but pasted to a string, character vector with strings identifing species by cluster groups
ft.nc.c <- function (x, collapse = " + ") {
		x1 <- x[ .grouped(x) ] # empty if no sig. species
		if (length(x1) > 0) {
			r <- .blocks(x1)
			r <- sapply(r, paste, collapse = collapse)
		} else {
			stop("can't find cluster groups, no species is assigned to a cluster")
		}
	return(r)
}
#	cs.ft = cs and ft pasted, matrix of constancies and fisher test
cs.ft <- function (x) {
	r <- ft.s(x)
	r[] <- paste(cs(x), ft.s(x))
	return(r)
}
#	fm.ft = fm and ft pasted, matrix of fidelity values and fisher test
fm.ft <- function (x) {
	r <- ft.s(x)
	r[] <- paste(round(fm(x), 3) * 100, ft.s(x))
	return(r)
}
#	tb.0 = table, 0 for no content, empty matrix in text mode for further manipulation
tb.0 <- function (x) {
	r <- cs(x)
	r[] <- ""
	return(r)
}
