#	long format, one row for each species in object x and cluster
.long <- function (x, cluster = NULL) {
	#	x[[ i ]][[ name ]] is a vector with one value for each cluster
	get <- function (name) unlist(lapply(x, "[[", name), use.names = FALSE)

	k <- length(x[[ 1 ]]$ct)
	each <- function (y) rep(y, each = k)

	r <- data.frame(
		abbr         = each(names(x)),
		taxon        = each(tt(x)),
		layer        = each(ll(x)),
		cluster      = if (is.null(cluster)) rep(1:k, length(x)) else cluster,
		contingency  = get("ct"),
		constancy    = get("cs"),
		fidelity     = get("fm"),
		p.value      = get("ft"),
		significance = get("ft.s"),
		faithful     = unlist(lapply(x, .di), use.names = FALSE),
		character    = c(t(sp.c(x))),
		differential = c(t(sp.d(x))),
		tsiripidis   = c(t(sp.t(x))),
		private      = get("pr"),
		q0           = get("q0"),
		q0.25        = get("q0.25"),
		q0.5         = get("q0.5"),
		q0.75        = get("q0.75"),
		q1           = get("q1"),
		stringsAsFactors = FALSE)
	return(r)
}

as.data.frame.synoptic <- function (x, row.names = NULL, optional = FALSE, long = FALSE, ...) {
	if (length(x) == 0) stop("object contains no species")

	r <- .long(x)
	if (!long) {
		k <- nc(x)
		#	one row for each species, one column for each cluster
		wide <- function (name) {
			m <- matrix(r[[ name ]], ncol = k, byrow = TRUE)
			colnames(m) <- paste(name, 1:k, sep = ".")
			return(m)
		}
		i <- seq(1, nrow(r), by = k)
		r <- data.frame(r[ i, c("abbr", "taxon", "layer") ],
			frequency = rowSums(wide("contingency")),
			faithful = d(x),
			wide("constancy"), wide("contingency"), wide("fidelity"),
			wide("p.value"), wide("character"), wide("differential"),
			wide("tsiripidis"),
			stringsAsFactors = FALSE)
	}
	row.names(r) <- row.names
	return(r)
}

as.data.frame.monoptic <- function (x, row.names = NULL, optional = FALSE, ...) {
	if (inherits(x, "list")) {
		#	skip clusters without species
		i <- which(lengths(x) > 0)
		r <- lapply(i, function (i) .long(x[[ i ]], cluster = i))
		r <- do.call("rbind", unname(r))
	} else {
		if (length(x) == 0) stop("object contains no species")
		#	a single monoptic object does not know its cluster
		r <- .long(x)
		r$cluster <- NULL
	}
	row.names(r) <- row.names
	return(r)
}
