latex2 <- function (obj, file =  "foo.tex", faithful = TRUE, abundance = 0, taxa.width = 70, layer.width = NULL, col.width = NULL, unit = "mm", paper = "a3paper", warn = FALSE, fontsize = "10pt", lang = c("en", "de"), clusters = NULL, constancy = c("percent", "class"), label = "THELABEL") {
	UseMethod("latex2")
}

latex2.synoptic <- function (obj, file =  "foo.tex", faithful = TRUE, abundance = 0, taxa.width = 70, layer.width = NULL, col.width = NULL, unit = "mm", paper = "a3paper", warn = FALSE, fontsize = "10pt", lang = c("en", "de"), clusters = NULL, constancy = c("percent", "class"), label = "THELABEL") {
	stopifnot(inherits(obj, "synoptic"))
	lang <- match.arg(lang)
	constancy <- match.arg(constancy)
	#	not in a combination because ft.c is NA if not within p.max
	#	is.na(ft.c(rr0)) # use for tex commands

	#	rare species
	r0 <- obj[ fq(obj) <= abundance ]

	#	abundant species that are faithful
	rd <- obj[ fq(obj) > abundance & d(obj) ]

	#	the remaining non faithful species
	rr <- obj[ fq(obj) > abundance & !d(obj) ]
	
	if (faithful & length(rd) == 0) {
		stop("not a single diagnostic species, try to ",
			switch(criterion(obj),
				fidelity = "decrease stat.min or increase p.max",
				tsiripidis = "use another criterion",
				"increase p.max"))
	}
	if (!faithful & length(rr) == 0) {
		stop("no remaining species, try to ",
			switch(criterion(obj),
				fidelity = "increase stat.min or decrease p.max or abundance",
				tsiripidis = "decrease abundance",
				"decrease p.max or abundance"))
	}
	
	#	order
	if (faithful) {
		r <- fq.up(rd)
		r <- fm.up(r)
	} else {
		r <- fq.up(rr)
	}
	r <- ft.up(r, warn = warn)
	r <- ll.up(r)
	
	class(r) <- "synoptic" # we loose class somewhere
	
	tex <- template2(paper = paper, fontsize = fontsize, lang = lang)
	
	tex[[2]] <- longtable(r, r0, stat.min = stat.min(obj), nc = nc(obj), nc.n = nc.n(obj),
		col.width = col.width, what = "cluster", abundance = abundance, taxa.width = taxa.width, layer.width = layer.width,
		unit = unit, lang = lang, clusters = clusters, constancy = constancy, label = label)
		
	tex <- unlist(tex)
	con <- file(file)
		writeLines(glyphs(tex), con)
	close(con)
}

latex2.monoptic <- function (obj, file =  "foo.tex", faithful = TRUE, abundance = 0, taxa.width = 70, layer.width = NULL, col.width = NULL, unit = "mm", paper = "a3paper", warn = FALSE, fontsize = "10pt", lang = c("en", "de"), clusters = NULL, constancy = c("percent", "class"), label = "THELABEL") {
	if (!inherits(obj, "list") & !inherits(obj, "monoptic")) {
		stop("please supply a list of monoptic objects")
	}
	if (missing(abundance)) {
		estimate.abundance <- TRUE
	} else {
		estimate.abundance <- FALSE
	}
	
	lang <- match.arg(lang)
	constancy <- match.arg(constancy)
	k <- length(obj)
	clusters <- .clusters(clusters, k)
	
	r <- vector("list", length = k)
	for (i in 1:k) {
		ri <- obj[[ i ]]
		
		if (estimate.abundance) {
			abundance <- ceiling(nc.n(ri) * 0.1) #	limit = 10%
			message("estimated threshold abundance for rare species in partition ", i, ": ", abundance)			
		}
		
		#	do not drop all species, e.g. if there is only a single plot
		ai <- abundance
		if (all(fq(ri) <= ai)) {
			ai <- 0
			message("no species above threshold abundance in partition ", i, ", show all species")
		}
		
		#	rare species
		ri0 <- ri[ fq(ri) <= ai ]

		#	abundant species
		ri  <- ri[ fq(ri) > ai ]
		
		#	order
		ri <- fm.up(ri)
		ri <- fq.up(ri)
		ri <- ll.up(ri)

		r[[ i ]] <- c(
			paste("% cluster", i),
				longtable(x = ri, y = ri0, stat.min = stat.min(obj), k = i, abundance = ai, taxa.width = taxa.width, layer.width = layer.width,
					col.width = col.width, unit = unit, lang = lang, clusters = clusters[ i ], constancy = constancy,
					#	labels have to be unique
					label = paste(label, i, sep = "-")),
				"% pagebreak",
				"\\newpage")
	}

	#	the table is wide, use narrow margins
	tex <- template2(paper = paper, fontsize = fontsize, lang = lang, margin = "15mm")
	
	tex[[2]] <- unlist(r)
	
	tex <- unlist(tex)
	con <- file(file)
		writeLines(glyphs(tex), con)
	close(con)
}

#	latex standard triplet
latex2triplet <- function (obj, stat.min = 0.4, p.max = 0.05, paper = c("a4paper", "a4paper", "a4paper"), taxa.width = c(70, 70, 70), fontsize = c("10pt", "10pt", "10pt"), file = c("faithful.tex","remaining.tex","monoptic.tex"), path = tempdir(), suffix = NULL, p.adjust = "none", pr.min = 1, criterion = c("fidelity", "character", "differential", "tsiripidis"), plot.size = c("plsx", "plsy"), ...) {
	stopifnot(inherits(obj, "VegsoupPartitionFidelity"))
	stopifnot(length(file) == 3)
	
	if (missing(path)) {
		message("write files to ", path)		
	}
	
	#if (length(paper) == 3) {		
	#}
	
	criterion <- match.arg(criterion)
	file <- file.path(path, paste0(suffix, file))
	x <- synoptic(obj, stat.min = stat.min, p.max = p.max, p.adjust = p.adjust, pr.min = pr.min, criterion = criterion, plot.size = plot.size)
	
	if (any(d(x))) {
		latex2(x,
		file = file[ 1 ],
		taxa.width = taxa.width[ 1 ],
		fontsize = fontsize[ 1 ],
		paper = paper[ 1 ], ...)
	} else {
		warning("not a single diagnostic species, skip file ", file[ 1 ], call. = FALSE)
	}

	if (!all(d(x))) {
		latex2(x,
		file = file[ 2 ], faithful = FALSE,
		taxa.width = taxa.width[ 2 ],
		fontsize = fontsize[ 2 ],
		paper = paper[ 2 ], ...)
	} else {
		warning("no remaining species, skip file ", file[ 2 ], call. = FALSE)
	}

	latex2(monoptic(obj, stat.min = stat.min, p.max = p.max, coverscale = TRUE, p.adjust = p.adjust, pr.min = pr.min, criterion = criterion, plot.size = plot.size),
	file = file[ 3 ],
	faithful = FALSE,
	taxa.width = taxa.width[ 3 ],
	fontsize = fontsize[ 3 ],
	paper = paper[ 3 ], ...)
}