###	naming scheme of functions and list components
#	Names are made of short acronyms joined by dots. The first part tells what is
#	returned, the parts that follow tell which aspect of it, or in which form.
#	Example: ft.s = fisher test, symbols; ft.s.ij = the same as cell index.
#
#	first part, the subject
#	fm   fidelity measure
#	ft   fisher test
#	fq   frequency, absolute number of occurrences
#	cs   constancy, in percent
#	ct   contingency, number of occurrences per cluster
#	oc   occurrence, present in cluster or not
#	nc   number of clusters, as first part of a longer name: per cluster
#	ll   layer, letter doubled
#	tt   taxon, letter doubled
#	d    diagnostic (faithful) species, in at least one cluster
#	dc   diagnostic (faithful) species in a particular cluster
#	sp   species, always followed by the kind of species
#	pr   private species
#	p    p-value of fisher test, only in p.max and p.method
#	q    quantile, followed by the probability (q0, q0.25, q0.5, q0.75, q1)
#	tb   table
#
#	parts that follow, for the methods below
#	.n   number, ft.n = number of sig. clusters, nc.n = number of plots per cluster
#	.m   maximum, fm.m = cluster with highest fidelity
#	.t   threshold test, fm.t and ft.t = stat.min and p.max are met
#	.s   symbols, ft.s = significance stars
#	.c   clusters, ft.c = index to sig. clusters
#	.o   order, ll.o = layer as ordered integer
#	.ps  plot size, nc.ps = median plot size per cluster
#	.rn  richness, number of species, nc.rn = mean richness of plots per cluster
#	.min, .max, .method, .class, .any are written in full
#
#	parts that follow, for functions in other files
#	.ij  index to cells, row i and column j (extract.R)
#	.up  sort rows, what comes first is moved up (order.R)
#	.tex LaTeX markup, .tex.d the same for dcolumns (latex2-methods.R)
#	Two or more acronyms from the first list are combined, either as pasted cells
#	(cs.ft, fm.ft, ft.fm.tex) or as sort keys in order of precedence (fm.fq, fm.ll.fq).
#
#	exceptions
#	sp.c, sp.d, sp.t: here .c = character species, .d = differential species and
#	  .t = Tsiripidis et al. (2009), not clusters, dcolumn and threshold
#	pr.min: here pr = private species, not p-value
#	qs: not a quantile, but the scale used for quantiles (argument coverscale)
#	ff: species with sig. fisher test that are not faithful, the meaning of the acronym
#	  is no longer known
#	ft.nc.c, nc.c.tex: .c = clusters as in ft.c, both use the index to clusters a species
#	  is assigned to, nc.c = cluster numbers, not number of clusters
#	stat.min, stat.method, criterion: named after arguments and slots, no acronyms
#
#	A leading dot marks internal functions. Most of them get the component of the
#	same name for a single species, the exported function does so for all species.

#	simple accesor functions for apply calls to get list subcomponents
#	not to be exported
.fm    <- function (x) x$fm
.fm.m  <- function (x) which(x$fm.m)
.fm.t  <- function (x) any(x$fm.t)
.ft.t  <- function (x) any(x$ft.t)
.ft.s  <- function (x) x$ft.s
.cs    <- function (x) x$cs
.ct    <- function (x) x$ct
.oc    <- function (x) x$cs > 0
.ll    <- function (x) x$ll
.ll.o  <- function (x) x$ll.o
.tt    <- function (x) x$tt
.d     <- function (x) x$d
.fq    <- function (x) x$fq
.ft.n  <- function (x) x$ft.n
.ft.c  <- function (x) x$ft.c
.ff    <- function (x) x$ff
.q0    <- function (x) x$q0
.q0.25 <- function (x) x$q0.25
.q0.5  <- function (x) x$q0.5
.q0.75 <- function (x) x$q0.75
.q1    <- function (x) x$q1
.qs    <- function (x) x$qs

.pr    <- function (x) x$pr

.stat.min <- function (x) x$stat.min
.p.max    <- function (x) x$p.max
.p.adjust <- function (x) if (is.null(x$p.adjust)) "none" else x$p.adjust # objects prior to 0.1-7
.pr.min   <- function (x) if (is.null(x$pr.min)) 1 else x$pr.min # objects prior to 0.1-8
.nc.n     <- function (x) x$nc.n
#	objects prior to 0.1-9 know nothing about plots
.nc.ps    <- function (x) if (is.null(x$nc.ps)) rep(NA_real_, length(x$ct)) else x$nc.ps
.nc.rn    <- function (x) if (is.null(x$nc.rn)) rep(NA_real_, length(x$ct)) else x$nc.rn
.criterion <- function (x) if (is.null(x$criterion)) "fidelity" else x$criterion
#	clusters a species is faithful to, according to the criterion
.di <- function (x) {
	switch(.criterion(x),
		fidelity = x$fm.t & x$ft.t,
		character = x$sp.c,
		differential = x$sp.d,
		tsiripidis = x$sp.t == "p")
}
#	clusters a species is assigned to in tables: those it is faithful to,
#	otherwise, and with criterion fidelity, those with sig. fisher test
.blocks <- function (x) {
	r <- ft.c(x)
	if (criterion(x) == "fidelity") return(r)
	i <- d(x)
	r[ i ] <- lapply(unclass(x)[ i ], function (x) which(.di(x)))
	return(r)
}

#	species assigned to at least one cluster, with criterion tsiripidis also without sig. fisher test
.grouped <- function (x) d(x) | ft.t(x)

#	exported functions
#	works for synoptic and monoptic objects

#	nc = number of clusters
nc     <- function (x) length(x[[ 1 ]]$ct)

# nc.n = number of samples (plots) per cluster
nc.n <- function (x) {
		if (inherits(x, "monoptic")) {
			.nc.n(x[[ 1 ]])
			#stop("nc.n is not implemented for class monoptic", call. = FALSE)
		} else {
			.nc.n(x[[ 1 ]])
		}
}

# applied threshold value for fidelity statistic
stat.min <- function (x) {
		if (inherits(x, "monoptic")) {
			if (inherits(x, "list")) {
				.stat.min(x[[ 1 ]][[ 1 ]])
			} else {
				.stat.min(x[[ 1 ]])				
			}		
		} else {
			.stat.min(x[[ 1 ]])
		}
}

# applied threshold value for fisher test
p.max <- function (x) {
		if (inherits(x, "monoptic")) {
			if (inherits(x, "list")) {			
			.p.max(x[[ 1 ]][[ 1 ]])
			} else {
				.p.max(x[[ 1 ]])				
			}			
		} else {
			.p.max(x[[ 1 ]])
		}
}

	
# first species of synoptic and monoptic objects, or lists of the latter
.first <- function (x) {
		if (inherits(x, "monoptic") & inherits(x, "list")) x[[ 1 ]][[ 1 ]] else x[[ 1 ]]
}

# method used to adjust p-values of fisher test
p.method <- function (x) .p.adjust(.first(x))

# pr.min = private species, minimum number of occurrences for private species
pr.min <- function (x) .pr.min(.first(x))

# criterion for faithful species
criterion <- function (x) .criterion(.first(x))

# nc.ps = plot size, median plot size for each cluster, NA if not available
nc.ps <- function (x) .nc.ps(x[[ 1 ]])

# nc.rn = richness, mean species richness of plots for each cluster
nc.rn <- function (x) .nc.rn(x[[ 1 ]])

# name of fidelity measure, NULL for objects prior to 0.1-8
stat.method <- function (x) .first(x)$stat.method

#	fm = fidelity measure, numeric matrix of fidelity values
fm     <- function (x) {
		if (inherits(x, "monoptic")) {
			return(t(t(sapply(x, .fm))))
		} else {
			return(t(sapply(x, .fm)))
		}
}	

#	fm.m = fidelity measure, maximum, numeric vector giving index to clusters with highest fidelity
fm.m   <- function (x) as.vector(sapply(x, .fm.m))

#	cs = constancy, numeric matrix of constancy values
cs     <- function (x) {
		if (inherits(x, "monoptic")) {
			return(t(t(sapply(x, .cs))))
		} else {
			return(t(sapply(x, .cs)))
		}
}	

#	character matrix of constancy classes (I to V), empty if absent
cs.class <- function (x) {
		r <- ct(x)
		#	use exact values, not the rounded percentages
		n <- if (inherits(x, "monoptic")) nc.n(x) else rep(nc.n(x), each = nrow(r))
		p <- round(r / n * 100, 6)
		r[] <- as.character(cut(as.vector(p), breaks = c(0, 20, 40, 60, 80, 100),
			labels = c("I", "II", "III", "IV", "V")))
		r[ is.na(r) ] <- ""
		return(r)
}

#	ct = contingency, numeric matrix of contingency values
ct     <- function (x) {
		if (inherits(x, "monoptic")) {
			return(t(t(sapply(x, .ct))))
		} else {
			return(t(sapply(x, .ct)))
		}
}

#	oc = occurrence, logical matrix of species occurences
oc     <- function (x) {
		if (inherits(x, "monoptic")) {
			return(t(t(sapply(x, .oc))))
		} else {
			return(t(sapply(x, .oc)))
		}
}		

#	fq = frequency, numeric vector of species frequencies
fq     <- function (x) {
		if (inherits(x, "monoptic")) {
			return(c(ct(x)))
		} else {
			return(as.vector(colSums(sapply(x, .ct))))
		}
}	
	
#	ll = layer, character vector of layer assigments
ll     <- function (x) as.vector(sapply(x, .ll) )

#	ll.o = layer, order, numeric vector of layer assigments
ll.o   <- function (x) as.vector(sapply(x, .ll.o))

#	tt = taxon, character vector of scientific species names
tt     <- function (x) as.vector(sapply(x, .tt) )

#	d = diagnostic, logical vector, TRUE if faithful species across all partitions (class synoptic)
d      <- function (x) as.vector(sapply(x, .d) )

#	dc = diagnostic in cluster, logical vector, TRUE if faithful species in a particular partition (class monoptic)
dc <- function (x) {
		if (criterion(x) == "fidelity") return(c(fm(x)) >= stat.min(x))
		return(as.vector(sapply(x, .di)))
}

#	sp.c = species, character, logical matrix of character species
sp.c   <- function (x) .sp(x, "sp.c")

#	sp.d = species, differential, logical matrix of differential species
sp.d   <- function (x) .sp(x, "sp.d")

#	sp.t = species, Tsiripidis, character matrix of differential species according to Tsiripidis et al. (2009)
sp.t   <- function (x) .sp(x, "sp.t")

.sp <- function (x, name) {
		if (is.null(x[[ 1 ]][[ name ]])) {
			stop("object was created with an older version of synoptic, please create it again", call. = FALSE)
		}
		r <- matrix(unlist(lapply(x, "[[", name)), ncol = nc(x), byrow = TRUE)
		rownames(r) <- names(x)
		return(r)
}

#	ft.t = fisher test, threshold, logical vector, TRUE if within p.max in at least one cluster
ft.t   <- function (x) as.vector(sapply(x, .ft.t) )

#	ft.s = fisher test, symbols, character matrix with sig. symbols
ft.s   <- function (x) {
		if (inherits(x, "monoptic")) {
			return(t(t(sapply(x, .ft.s))))
		} else {
			return(t(sapply(x, .ft.s)))
		}
}	

#	ft.n = fisher test, number, numeric vector of number of clusters with sig. fisher test
ft.n   <- function (x) as.vector(sapply(x, .ft.n))

#	ft.c = fisher test, clusters, list of numeric index vectors to clusters for which fisher test is sig.
ft.c   <- function (x) sapply(x, .ft.c, simplify = FALSE)

#	ff = logical, if not faithful (see d) but at least 1 sig. fisher test
ff     <- function (x) sapply(x, .ff)

#	ft.any = fisher test, any, logical, if at least one species has sig. fisher test
ft.any <- function (x) any(as.vector(ft.s(x)) != "")

#	q = quantile, followed by the probability, from minimum (q0) to maximum (q1)
q0     <- function (x) as.vector(sapply(x, .q0) )
q0.25  <- function (x) as.vector(sapply(x, .q0.25) )
q0.5   <- function (x) as.vector(sapply(x, .q0.5) )
q0.75  <- function (x) as.vector(sapply(x, .q0.75) )
q1     <- function (x) as.vector(sapply(x, .q1) )

#	qs = quantile scale, value of argument coverscale for quantiles
qs     <- function (x) as.vector(sapply(x, .qs))

#	pr = private, logical vector, TRUE for private species
pr <- function (x) {
		if (inherits(x, "monoptic")) {
			if (inherits(x, "list")) {
				stop("please supply a monoptic object, not a list of objects")
			} else {
				sapply(x, .pr)
			}		
		} else {
			stop("pr is currently only defined for class monoptic")
		}
}
