monoptic <- function (obj, stat.min = 0.4, p.max = 0.05, coverscale = TRUE, p.adjust = "none", pr.min = 1, criterion = c("fidelity", "character", "differential", "tsiripidis"), plot.size = c("plsx", "plsy")) {
	stopifnot(inherits(obj, "VegsoupPartitionFidelity"))
	if (!is.ordinal(obj) & coverscale) coverscale <- FALSE
	
	obj <- synoptic(obj, stat.min = stat.min, p.max = p.max, coverscale = coverscale, p.adjust = p.adjust, pr.min = pr.min, criterion = criterion, plot.size = plot.size)
	#	split by cluster and retain only the species that occur in that cluster
	r <- sapply(1:nc(obj), function (x) {
		obj[ oc(obj)[ , x ]	]
	}, simplify = FALSE)
	
	#	retain only values for the given cluster
	for (i in 1:length(r)) {
		ri <- r[[ i ]]
		
		ri <- sapply(ri, function (y) {
			#	ft.c is an index to clusters, not a value for each cluster
			j <- lengths(y) > 1 & names(y) != "ft.c"
			y[ j ] <- lapply(y[ j ], "[", i)
			y
		}, simplify = FALSE)
		r[[ i ]] <- ri
	}
	
	names(r) <- 1:length(r)
	#	monoptic has to come first, otherwise as.data.frame dispatches on list
	class(r) <- c("monoptic", "list")
	return(r)
}

print.monoptic <- function (x, ...) {
	stopifnot(inherits(x, "monoptic"))
	
	if (inherits(x, "list") & inherits(x, "monoptic")) {
		cat("object of class  :", class(x),"\n")
		cat("clusters         :", length(x),"\n")
	}
	
	if (!inherits(x, "list") & inherits(x, "monoptic")) {
		cat("object of class  :", class(x),"\n")
		cat("species          :", length(tt(x)),"\n")
		cat("sites            :", nc.n(x),"\n")		
	}	

}
