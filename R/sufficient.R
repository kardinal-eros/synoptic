#	constancy criterion for character and differential species (Dengler et al. 2005)
#	compares each cluster with all others, ct is a contingency table, n the cluster sizes
.ratio <- function (ct, n, strict = FALSE) {
	r <- ct > 0
	k <- ncol(r)
	#	nothing to compare with
	if (k < 2) {
		r[] <- FALSE
		return(r)
	}
	#	exact values, not the rounded percentages
	p <- sweep(ct, 2, as.vector(n), "/") * 100
	e <- 1e-6 # tolerance for floating point numbers
	for (i in 1:k) {
		o <- apply(p[ , -i, drop = FALSE], 1, max)
		r[ , i ] <- r[ , i ] & p[ , i ] >= 2 * o - e
		if (strict) r[ , i ] <- r[ , i ] & p[ , i ] >= o + 10 - e & o <= 20 + e
	}
	return(r)
}

#	are clusters sufficiently characterised by character species?
sufficient <- function (x, sum.min = 100, cs.min = 20) {
	stopifnot(inherits(x, "synoptic"))
	i <- sp.c(x)
	p <- ct(x) / rep(nc.n(x), each = length(x)) * 100
	#	a species may occur in several layers but counts only once, take the most constant one
	p[ !i ] <- 0
	g <- match(tt(x), tt(x))
	p <- .rowmax(p, g)
	#	all clusters are compared with each other, every differential species is a
	#	character species as well and must not be counted twice
	s <- colSums(p)
	m <- apply(p, 2, max)
	e <- 1e-6
	r <- data.frame(
		cluster      = 1:nc(x),
		plots        = nc.n(x),
		character    = colSums(p > 0),
		differential = colSums(.rowmax(sp.d(x), g)),
		cs.sum       = round(s, 1),
		cs.max       = round(m, 1),
		sufficient   = s >= sum.min - e & m >= cs.min - e)
	#	up to one cluster may lack character species
	r$central <- !r$sufficient & sum(!r$sufficient) == 1
	row.names(r) <- NULL
	return(r)
}

#	maximum of rows sharing the same group
.rowmax <- function (x, group) {
	r <- lapply(split(seq_len(nrow(x)), group), function (i) apply(x[ i, , drop = FALSE], 2, max))
	return(do.call("rbind", r))
}
