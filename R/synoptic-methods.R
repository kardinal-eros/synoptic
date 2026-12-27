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

#	number of clusters
nc     <- function (x) length(x[[ 1 ]]$ct)

# number of samples per cluster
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

# minimum number of occurrences for private species
pr.min <- function (x) .pr.min(.first(x))

# criterion for faithful species
criterion <- function (x) .criterion(.first(x))

# median plot size for each cluster, NA if not available
nc.ps <- function (x) .nc.ps(x[[ 1 ]])

# mean species richness of plots for each cluster
nc.rn <- function (x) .nc.rn(x[[ 1 ]])

# name of fidelity measure, NULL for objects prior to 0.1-8
stat.method <- function (x) .first(x)$stat.method

#	numeric matrix of fidelity values
fm     <- function (x) {
		if (inherits(x, "monoptic")) {
			return(t(t(sapply(x, .fm))))
		} else {
			return(t(sapply(x, .fm)))
		}
}	

#	numeric vector giving index to clusters with highest fidelity
fm.m   <- function (x) as.vector(sapply(x, .fm.m))

#	numeric matrix of constancy values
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

#	numeric matrix of contingency values
ct     <- function (x) {
		if (inherits(x, "monoptic")) {
			return(t(t(sapply(x, .ct))))
		} else {
			return(t(sapply(x, .ct)))
		}
}

#	logical matrix of species occurences
oc     <- function (x) {
		if (inherits(x, "monoptic")) {
			return(t(t(sapply(x, .oc))))
		} else {
			return(t(sapply(x, .oc)))
		}
}		

#	numeric vector of species fequencies
fq     <- function (x) {
		if (inherits(x, "monoptic")) {
			return(c(ct(x)))
		} else {
			return(as.vector(colSums(sapply(x, .ct))))
		}
}	
	
#	character vector of layer assigments
ll     <- function (x) as.vector(sapply(x, .ll) )

#	numeric vector of layer assigments
ll.o   <- function (x) as.vector(sapply(x, .ll.o))

#	numeric vector of species fequencies
tt     <- function (x) as.vector(sapply(x, .tt) )

#	logical vector, TRUE if faithful species across all partitions (class synoptic)
d      <- function (x) as.vector(sapply(x, .d) )

#	logical vector, TRUE if faithful species in a particular partition (class monoptic)
dc <- function (x) {
		if (criterion(x) == "fidelity") return(c(fm(x)) >= stat.min(x))
		return(as.vector(sapply(x, .di)))
}

#	logical matrix of character species
sp.c   <- function (x) .sp(x, "sp.c")

#	logical matrix of differential species
sp.d   <- function (x) .sp(x, "sp.d")

#	character matrix of differential species according to Tsiripidis et al. (2009)
sp.t   <- function (x) .sp(x, "sp.t")

.sp <- function (x, name) {
		if (is.null(x[[ 1 ]][[ name ]])) {
			stop("object was created with an older version of synoptic, please create it again", call. = FALSE)
		}
		r <- matrix(unlist(lapply(x, "[[", name)), ncol = nc(x), byrow = TRUE)
		rownames(r) <- names(x)
		return(r)
}

#	fisher test within p.max
ft.t   <- function (x) as.vector(sapply(x, .ft.t) )

#	character matrix with sig. symbols
ft.s   <- function (x) {
		if (inherits(x, "monoptic")) {
			return(t(t(sapply(x, .ft.s))))
		} else {
			return(t(sapply(x, .ft.s)))
		}
}	

#	numeric vector of number of clusters with sig. fisher test
ft.n   <- function (x) as.vector(sapply(x, .ft.n))

#	list of numeric index vectors to clusters for which fisher test is sig.
ft.c   <- function (x) sapply(x, .ft.c, simplify = FALSE)

#	logical, if fidelity measure above threshold but at least 1 sig. fisher test
ff     <- function (x) sapply(x, .ff)

#	logical, if at least one species has sig. fisher test
ft.any <- function (x) any(as.vector(ft.s(x)) != "")

#	quantiles
q0     <- function (x) as.vector(sapply(x, .q0) )
q0.25  <- function (x) as.vector(sapply(x, .q0.25) )
q0.5   <- function (x) as.vector(sapply(x, .q0.5) )
q0.75  <- function (x) as.vector(sapply(x, .q0.75) )
q1     <- function (x) as.vector(sapply(x, .q1) )

#	coverscale for quantiles
qs     <- function (x) as.vector(sapply(x, .qs))

#	logical vector, TRUE for private species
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
