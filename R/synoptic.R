synoptic <- function (obj, stat.min = 0.4, p.max = 0.05, coverscale = TRUE, p.adjust = "none", pr.min = 1, criterion = c("fidelity", "character", "differential", "tsiripidis"), plot.size = c("plsx", "plsy")) {
	stopifnot(inherits(obj, "VegsoupPartitionFidelity"))
	if (!is.ordinal(obj) & coverscale) coverscale <- FALSE	
	p.adjust <- match.arg(p.adjust, p.adjust.methods)
	criterion <- match.arg(criterion)

	fm <- getStat(obj)               # fidelity measure

	ft <- FisherTest(obj)            # fisher test
	#	adjust for multiple testing, all species in all clusters are one family of tests
	if (p.adjust != "none") ft[] <- stats::p.adjust(as.vector(ft), method = p.adjust)

	ct <- contingency(obj)           # contingency table
	cs <- constancy(obj)             # constancy table
	
	ll  <- splitAbbr(obj)$layer      # layer assignment
	ll.o <- layernumber(obj)         # layer as ordered integer
	tt  <- splitAbbr(obj)$taxon      # scientific species name
	
	sz <- partitions(obj)            # cluster sizes
	
	fq <- colSums(obj)               # species frequency
	
	nc <- getK(obj)                  # number of clusters
	nc.n <- partitions(obj)          # number of sites per cluster
#	nc.s <- richness(obj, "part")    # number of species per cluster
	n <- ncol(obj)                   # number of species layer replicates
	
	qq <- quantile(obj, coverscale = coverscale)
	qx <- dimnames(qq)[[ 3 ]]
	qs <- coverscale
	
	q0 <- qq[ , , qx = "q0"]
	q0.25 <- qq[ , , qx = "q0.25"]
	q0.5 <- qq[ , , qx = "q0.5"]
	q0.75 <- qq[ , , qx = "q0.75"]
	q1 <- qq[ , , qx = "q1"]
	
	pr <- private(obj) & ct >= pr.min # private with at least pr.min occurrences
	sp <- rowSums(ct > 0)            # spread

	ps <- .plot.size(obj, plot.size) # median plot size per cluster
	rn <- .plot.richness(obj)        # mean species richness of plots per cluster

	#	character and differential species based on constancy,
	#	the fisher test ensures that differences are not due to chance
	sg <- !is.na(ft) & ft <= p.max
	sp.c <- .ratio(ct, sz) & sg
	sp.d <- .ratio(ct, sz, strict = TRUE) & sg

	#	differential species according to Tsiripidis et al. (2009), independent of the fisher test
	sp.t <- ct
	sp.t[] <- "-"
	if (nc > 1) {
		#	report small clusters only if it matters
		sp.t[] <- if (criterion == "tsiripidis") {
			differential(obj)$differential
		} else {
			differential(obj, min.size = 0)$differential
		}
	}

	#	fisher test significance symbols
	ft.s <- ft
	ft.s[] <- as.character(cut(as.vector(ft),
		breaks = c(0, 0.001, 0.01, 0.05, 1), labels = c("***", "**", "*", "."),
		include.lowest = TRUE))
	ft.s[ is.na(ft) | ft > p.max ] <- "" # only within threshold p.max
	
	#	initialize list, for the names of components see synoptic-methods.R
	r <- sapply(1:n, function (x) {
		list(
			fm   = rep(NA,    nc),   # fidelity measure raw numbers
			fm.m = rep(FALSE, nc),   # cluster with highest fidelity
			fm.t = rep(FALSE, nc),   # fidelity measure within threshold stat.min
			
			ft   = rep(NA,    nc),   # fisher test raw numbers
			ft.t = rep(FALSE, nc),   # fisher test within threshold p.max
			ft.s = rep(FALSE, nc),   # fisher test sig. symbols
			
			ct 	 = rep(NA, nc),      # contingency
			cs 	 = rep(NA, nc),      # constancy
			
			ll   = ll[ x ],          # layer
			ll.o = ll.o[ x ],        # layer as integer
			tt   = tt[ x ],          # scientific taxon name
			
			d    = FALSE,            # sig. faithful species
			ft.n = NA,               # number of clusters with sig. fisher test
			ft.c = NA,               # index to cluster with sig. fisher test
			ff   = FALSE,            # not faithful but at least 1 sig. fisher test
			
			qs   = NA,               # save argument coverscale from quantile
			q0   = rep("", nc),      # min cover			
			q0.25 = rep("", nc),     # lower frindge cover
			q0.5  = rep("", nc),     # median cover
			q0.75 = rep("", nc),     # upper frindge cover
			q1   = rep("", nc),      # max cover
			
			pr   = rep(NA,    nc),   # private species
			sp.c = rep(FALSE, nc),   # character species
			sp.d = rep(FALSE, nc),   # differential species
			sp.t = rep("-",   nc),   # differential species, algorithm of Tsiripidis et al.
			
			nc.n = as.vector(nc.n),  # number of sites per cluster
			nc.ps = ps,              # median plot size per cluster
			nc.rn = rn,              # mean species richness of plots per cluster
			criterion = criterion,   # criterion for faithful species
			stat.min = stat.min,     # value of stat.min as defined in call
			p.max = p.max,           # value of p.max as defined in call
			p.adjust = p.adjust,     # method used to adjust p-values
			pr.min = pr.min,         # value of pr.min as defined in call
			stat.method = obj@fidelity.method # name of fidelity measure
			)
		}, simplify = FALSE)
	names(r) <- rownames(cs)
	
	#	populate list
	for (i in 1:n) {
		r[[ i ]]$fm <- as.vector(fm[ i, ])
		r[[ i ]]$fm.m[ which.max(fm[ i, ]) ] <- TRUE 
		r[[ i ]]$fm.t[ fm[ i, ] >= stat.min ] <- TRUE
		
		r[[ i ]]$ft <- as.vector(ft[ i, ])
		r[[ i ]]$ft.t[ ft[i, ] <= p.max ] <- TRUE
		r[[ i ]]$ft.s <- as.vector(ft.s[ i, ])
		
		r[[ i ]]$cs <- as.vector(cs[ i, ])
		r[[ i ]]$ct <- as.vector(ct[ i, ])
		
		r[[ i ]]$sp.c <- as.vector(sp.c[ i, ])
		r[[ i ]]$sp.d <- as.vector(sp.d[ i, ])
		r[[ i ]]$sp.t <- as.vector(sp.t[ i, ])

		r[[ i ]]$d <- any(.di(r[[ i ]]))
		r[[ i ]]$ft.n <- ifelse(length(r[[ i ]]$ft.t) == 0, NA, length(which(r[[ i ]]$ft.t )))
		r[[ i ]]$ft.c <- which(r[[ i ]]$ft.t )
		r[[ i ]]$ff <- !r[[ i ]]$d & any(r[[ i ]]$ft.t)

		r[[ i ]]$qs <- qs
		r[[ i ]]$q0 <- as.vector(qq[ i, , qx = "q0" ])
		r[[ i ]]$q0.25 <- as.vector(qq[ i, , qx = "q0.25" ])
		r[[ i ]]$q0.5 <- as.vector(qq[ i, , qx = "q0.5" ])
		r[[ i ]]$q0.75 <- as.vector(qq[ i, , qx = "q0.75" ])
		r[[ i ]]$q1 <- as.vector(qq[ i, , qx = "q1" ])
		
		r[[ i ]]$pr <- as.vector(pr[ i, ])		
				
		if (length(r[[ i ]]$ft.c ) == 0) r[[ i ]]$ft.c <- NA # which returns NULL if !any(ft.t)
	}
	
	class(r) <- "synoptic"
	return(r)
}

print.synoptic <- function (x, ...) {
	stopifnot(inherits(x, "synoptic"))
	cat("object of class  :", class(x),"\n")
	cat("clusters         :", nc(x),"\n")	
	print(head(cs(x)))
}

summary.synoptic <- function (object, ...) {
	stopifnot(inherits(object, "synoptic"))
	cat("object of class  :", class(object),"\n")
	cat("species          :", nrow(cs(object)),"\n")
	cat("criterion        :", criterion(object),"\n")
	cat("faithful species :", sum(d(object)),"\n")
	cat("median fidelity  :", median(fm(object)),"\n")
}

#	median plot size per cluster, NA if not available
#	columns names one variable giving the area, or two giving the side lengths
.plot.size <- function (obj, columns) {
	k <- getK(obj)
	s <- sites(obj)
	if (is.null(columns)) return(rep(NA_real_, k))
	if (!all(columns %in% names(s))) {
		#	the default names need not be present
		if (!identical(columns, c("plsx", "plsy"))) {
			stop("plot.size not found in sites data: ",
				paste(setdiff(columns, names(s)), collapse = ", "), call. = FALSE)
		}
		return(rep(NA_real_, k))
	}
	if (length(columns) > 2) stop("plot.size must name one or two variables", call. = FALSE)
	x <- lapply(s[ columns ], function (x) suppressWarnings(as.numeric(as.character(x))))
	x <- Reduce("*", x)
	#	not recorded
	x[ !is.na(x) & x <= 0 ] <- NA
	r <- tapply(x, factor(partitioning(obj)[ rownames(s) ], 1:k), median, na.rm = TRUE)
	return(as.vector(r))
}

#	mean number of species per plot for each cluster, layers are not counted separately
.plot.richness <- function (obj) {
	x <- species(species(obj))
	x <- unique(data.frame(plot = as.character(x$plot), abbr = as.character(x$abbr)))
	p <- partitioning(obj)
	n <- table(factor(x$plot, names(p)))
	r <- tapply(as.vector(n), factor(p, 1:getK(obj)), mean)
	return(as.vector(r))
}
