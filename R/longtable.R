#	clean glyphs to accomodate latex demands
glyphs <- function (x) {
	#	MULTIPLICATION X
	x <- gsub("\u2715", "$\\times$", x, fixed = TRUE)
	#	MULTIPLICATION SIGN
	x <- gsub("\u00D7", "$\\times$", x, fixed = TRUE)
	#	UNDERSCORE
	# x <- gsub("_", ".", x, fixed = TRUE)
	#	WHAT ELSE?
	return(x)
}

#	latex template with column types
template2 <- function (paper = "a4paper", color = "lightgray", fontsize = "10pt", margin = NULL, lang = "en") {
	if (!is.null(margin)) paper <- paste0(paper, ",margin=", margin)
	r <- list(
		c(
			"\\documentclass[", fontsize, "]{article}",
			paste0("\\usepackage[", paper, "]{geometry}"),
			"\\usepackage[T1]{fontenc}",
			paste0("\\usepackage[", .text(lang)$babel, "]{babel}"),
			"\\usepackage{array, dcolumn, booktabs, longtable}",
			"\\usepackage{multicol}",
			"\\usepackage{xcolor,colortbl}",
			#"\\usepackage{cmbright}",			
			"",
			paste0("\\newcommand{\\cc}{\\cellcolor{", color, "}}"),
			"\\newcolumntype{P}[1]{>{\\raggedright\\arraybackslash}p{#1}}",
			"\\newcolumntype{X}[1]{D{+}{\\,}{#1}}",# to align super- and subscripts
			"\\DeclareMathAlphabet{\\mathbfit}{T1}{cmr}{bx}{it}", # bold italic numbers
			"\\newcolumntype{d}[1]{D{.}{.}{#1}}",  # traditional dcolumns			
			"",
			"\\begin{document}"
		),
		NULL, # the table body
		c(
		"\\end{document}"
		) )
	#r[[ 1 ]][ 2 ] <- gsub("paper", paste0(paper, "paper"), r[[ 1 ]][ 2 ], fixed = TRUE)
	return(r)
}

#	construct multicolumn markup
multicolumn <- function (text = "NULL", format = "c", number = 1, newline = FALSE, textbf = FALSE) {
	if (textbf) text <- paste("\\textbf{", text, "}")
	r <- "\\multicolumn{NUMBER}{FORMAT}{TEXT}"
	r <- gsub("FORMAT", format, r, fixed = TRUE)
	r <- gsub("NUMBER", number, r, fixed = TRUE)	
	r <- gsub("TEXT", text, r, fixed = TRUE)
	if (newline) r <- paste0(r, "\\tabularnewline")
	return(r)	
}

#	construct column types markup	
begin.longtable <- function (width = 0, columntype = "p", unit = "mm") {
	r <- vector("character", length(columntype))
	for (i in seq_along(columntype)){
		if (columntype[ i ] == "p")
			r[ i ] <- paste0(columntype[ i ], "{", width[ i ], unit, "}")
		if (columntype[ i ] == "X")
			r[ i ] <- paste0(columntype[ i ], "{", width[ i ], "}")
		if (columntype[ i ] == "d")
			r[ i ] <- paste0(columntype[ i ], "{", width[ i ], "}")
		if (columntype[ i ] != "p" & columntype[ i ] != "d" & columntype[ i ] != "X")
			r[ i ] <- columntype[ i ]
	} 
	r <- paste0("\\begin{longtable}", "{", paste0(r, collapse = ""), "}")
	return(r)	
}

#	set a minimum width in a table cell, text wider than that is not affected
minwidth <- function (text, width = NULL, unit = "mm") {
	if (is.null(width)) return(text)
	paste0("\\makebox[\\ifdim\\width<", width, unit, " ", width, unit, "\\else\\width\\fi]{", text, "}")
}

#	construct caption markup
caption <- function (stat.min = NULL, what = c("synoptic", "monoptic"), nc.n = NULL, sp = NULL, k = NULL, p.method = "none", stat.method = NULL, p.max = NULL, pr.min = 1, lang = "en", criterion = "fidelity", nc.ps = NA, nc.rn = NA) {
	what <- match.arg(what)
	txt <- .text(lang)

	if (what == "synoptic") {
		r <- sprintf(txt$synoptic, length(nc.n))
	} else {
		r <- sprintf(txt$monoptic, k, nc.n, sp)
	}
	if (!is.null(stat.method)) r <- c(r, sprintf(txt$stat.method, escape.tex(stat.method)))
	if (criterion == "fidelity") {
		r <- c(r, sprintf(txt$stat.min, format(stat.min * 100)))
	} else {
		r <- c(r, txt$criterion[[ criterion ]])
		#	typeface of constancy values
		if (criterion == "tsiripidis" & what == "synoptic") r <- c(r, txt$typeface)
	}
	if (!is.null(p.max)) r <- c(r, sprintf(txt$p.max, format(p.max)))
	if (p.method != "none") r <- c(r, sprintf(txt$p.method, p.method))
	if (what == "synoptic") {
		r <- c(r, sprintf(txt$total, sum(nc.n), sp))
		if (any(!is.na(nc.ps))) r <- c(r, txt$size.head)
		if (any(!is.na(nc.rn))) r <- c(r, txt$richness.head)
	} else {
		if (!is.na(nc.ps)) r <- c(r, sprintf(txt$size.caption, .size(nc.ps)))
		if (!is.na(nc.rn)) r <- c(r, sprintf(txt$richness.caption, .richness(nc.rn)))
		r <- c(r, if (criterion == "tsiripidis") txt$legend.tsiripidis else txt$legend, if (pr.min > 1) sprintf(txt$private.min, pr.min) else txt$private)
	}

	r <- paste0("\\caption{", paste(r, collapse = " "), "}")
	return(r)
}

#	format plot size and species richness, a dot if not available
.size <- function (x) ifelse(is.na(x), ".", sapply(x, format, digits = 3, scientific = FALSE))
.richness <- function (x) ifelse(is.na(x), ".", sprintf("%.1f", x))

#	create generic
list2tex <- function (x, seperate, what, constancy = "percent") {
	UseMethod("list2tex")
}	

#	convert list object to tex commands for objects of class synoptic
list2tex.synoptic <- function (x, seperate = TRUE, what = "cluster", constancy = "percent") {

	stopifnot(is.logical(seperate))	
	WHAT <- c("layer", "cluster")
	what <- match.arg(what, WHAT, several.ok = FALSE)
	
	r <- cbind(escape.tex(tt(x)), ll(x), nc.c.tex(x, constancy = constancy))
	r <- apply(r, 1, function (x) paste(paste(x, collapse = " & "), "\\tabularnewline"))

	if (seperate) {
		if (what == "layer") n <- rle(ll.o(x))
		if (what == "cluster" & any(.grouped(x))) {
			n <- rle(ft.nc.c(x))
			i1 <- cumsum(n$lengths)[ -length(n$values) ] # omit last
			i2 <- sort(c(i1, 1:length(x)))
			r <- r[ i2 ]	
			r[ i1 + (1:length(i1)) ] <- "\\tabularnewline"
		}	
	}
	return(r)
}

#	convert list object to tex commands for objects of class monoptic
list2tex.monoptic <- function (x, seperate, what, constancy = "percent") {
	
	r <- cbind(tt.tex(x), ll(x), ct.tex.d(x, constancy = constancy), round(c(fm(x)), 2) * 100, q.tex(x))
	r <- apply(r, 1, function (x) paste(paste(x, collapse = " & "), "\\tabularnewline"))

	return(r)
}

#	convert list into species list and warp into tex multicols environment 
footer <- function (x, columns = 2, abundance, lang = "en", clusters = NULL) {
	txt <- .text(lang)
	if (inherits(x, "synoptic")) {
		if (length(x) > 0) {
			r <- tb.0(x)
			r[ ] <- rep(.clusters(clusters, ncol(r)), each = nrow(r))
			r[ ] <- paste(r, ct(x), sep = ":")
			r[ ct(x) == 0 ] <- ""
			r <- apply(r, 1, function (x) paste(x[ x != "" ], collapse = ","))
			r <- cbind(escape.tex(tt(x)), ll(x), ll.o(x), r)
			r <- r[ order(r[ ,1 ], r[ ,3 ]), -3 ]

			r <- paste(apply(r, 1, paste, collapse = " "), collapse = ", ")
			r <- gsub("  ", " ", r, fixed = TRUE)

			r <- paste(r, collapse = ";")
	
			r <- c(paste0("\\begin{multicols}{", columns, "}"),
				"\\footnotesize{",
				paste0(txt$rare, " ", abundance, ": "),
				r,
				"}",
				"\\end{multicols}")
			} else {
				r <- "% no footer appended"
			}
	} else {
		r <- escape.tex(tt(x))
		i <- pr(x)
		
		if (any(i)) {
			r1 <- r[  i ]
			r2 <- r[ !i ]

			r1 <- r1[ order(r1) ]
			r2 <- r2[ order(r2) ]
									
			r1 <- paste(paste0("\\textbf{", r1, "}"), collapse = ", ")

			r2 <- paste(r2, collapse = ", ")
	
			r <- c(paste0("\\begin{multicols}{", columns, "}"),
				"\\footnotesize{",
				paste0(txt$rare.private, " ", abundance, ": "),
				r1,
				". \\newline\\indent",
				paste0(txt$rare.remaining, ": "),
				r2,
				".",
				"}",
				"\\end{multicols}")		
		} else {
			r <- r[ order(r) ]
			r <- paste(r, collapse = ", ")
	
			r <- c(paste0("\\begin{multicols}{", columns, "}"),
				"\\footnotesize{",
				paste0(txt$rare, " ", abundance, ". "),
				paste0(txt$rare.marked, " "),
				r,
				"}",
				"\\end{multicols}")			
			}
	}	
	return(r)
}

longtable <- function (x, y, stat.min = NULL, taxa.width = 70, layer.width = NULL, col.width = NULL, columntype = "p", unit = "mm", nc = NULL, nc.n = NULL, k, seperate = TRUE, what = "layer", abundance = 0, columns = 2, lang = "en", clusters = NULL, constancy = "percent", label = "THELABEL") {
	UseMethod("longtable")
}

longtable.synoptic <- function (x, y, stat.min = NULL, taxa.width = 70, layer.width = NULL, col.width = NULL, columntype = "p", unit = "mm", nc = NULL, nc.n = NULL, k, seperate = TRUE, what = "layer", abundance = 0, columns = 2, lang = "en", clusters = NULL, constancy = "percent", label = "THELABEL") {
	
	txt <- .text(lang)
	if (is.null(nc)) nc <- nc(x)
	if (is.null(nc.n)) nc.n <- nc.n(x)
	if (is.null(stat.min)) stat.min <- stat.min(x)
	
	clusters <- .clusters(clusters, nc)

	#	append a table footer
	if (missing(y)) {
		y <- x[ 0 ] # no footer
		sp <- length(unique(tt(x)))
	} else {
		sp <- length(unique(tt(x))) + length(unique(tt(y)))
	}
	
	r <- list(
		c(
			"\\setlongtables"
		),	
		NULL, # \begin{longtable}
		NULL, # \caption{}
		c(
			paste0("\\label{", label, "}"),
			"\\tabularnewline",
			"\\toprule"
		),
		NULL, # first head (\multicolumn{})
		c(
			"\\tabularnewline",
			"\\midrule",
			paste0("\\endfirsthead\\caption[]{\\em (", txt$continued, ")}"),
			"\\tabularnewline",
			"\\midrule"
		),
		NULL, # table header (\multicolumn{})
		c(
			"\\tabularnewline",
			"\\midrule",
			"\\endhead",
			"\\midrule"
		),
		NULL, # table foot (\multicolumn{})
		c(
			"\\tabularnewline",
			"\\midrule",
			"\\tabularnewline",	
			"\\endfoot"
		),
		NULL, # table body
		c(
			"\\tabularnewline"
		),		
		NULL, # table body
		c(
			"\\bottomrule",
			"\\end{longtable}"
		),
		NULL # table footer
		)

	#	column names, the layer column gives the meaning of the head rows
	cell <- function (first, layer, x) {
		x <- c(first, minwidth(layer, layer.width, unit), minwidth(x, col.width, unit))
		paste(sapply(x, multicolumn, format = "c"), collapse = "&")
	}
	bold <- paste0("\\textbf{", clusters, "}")
	head1 <- cell(txt$taxon, txt$cluster, bold)
	head2 <- cell("", txt$releves, paste0("\\textit{", nc.n, "}"))
	foot <- cell("", "", bold)

	head <- c(head1, "\\tabularnewline", head2)
	#	only if known for at least one cluster
	ps <- nc.ps(x)
	rn <- nc.rn(x)
	if (any(!is.na(ps))) head <- c(head, "\\tabularnewline", cell("", txt$size, .size(ps)))
	if (any(!is.na(rn))) head <- c(head, "\\tabularnewline", cell("", txt$richness, .richness(rn)))
	r[[  2 ]] <- begin.longtable(width = c(taxa.width, NA, rep(3.2, nc)), unit = unit,
								columntype = c("p", "c", rep("X", nc)) )
	r[[  3 ]] <- caption(stat.min = stat.min, what = "synoptic", nc.n = nc.n, sp = sp, p.method = p.method(x),
		stat.method = stat.method(x), p.max = p.max(x), lang = lang,
		criterion = criterion(x), nc.ps = ps, nc.rn = rn)
	r[[  5 ]] <- head
	r[[  7 ]] <- head
	r[[  9 ]] <- foot
	r[[ 11 ]] <- list2tex(x, seperate = seperate, what = what, constancy = constancy)
	r[[ 15 ]] <- footer(y, columns = columns, abundance = abundance, lang = lang, clusters = clusters)
	
	return(unlist(r))
}

longtable.monoptic <- function (x, y, stat.min = NULL, taxa.width = 70, layer.width = NULL, col.width = NULL, columntype = "p", unit = "mm", nc, nc.n = NULL, k = NULL, seperate, what, abundance = 0, columns = 2, lang = "en", clusters = NULL, constancy = "percent", label = "THELABEL") {

	txt <- .text(lang)
	if (is.null(nc.n)) nc.n <- nc.n(x)
	if (is.null(stat.min)) stat.min <- stat.min(x)
	#	name of the cluster, defaults to its number
	if (!is.null(clusters)) k <- .clusters(clusters, 1)
	if (missing(y)) y <- x[ 0 ]

	r <- list(
		c(
			"\\setlongtables"
		),	
		NULL, # \begin{longtable}
		NULL, # \caption{}
		c(
			paste0("\\label{", label, "}"),
			"\\tabularnewline",
			"\\toprule"
		),
		NULL, # first head (\multicolumn{})
		c(
			"\\tabularnewline",
			"\\midrule",
			paste0("\\endfirsthead\\caption[]{\\em (", txt$continued, ")}"),
			"\\tabularnewline",
			"\\midrule"
		),
		NULL, # table header (\multicolumn{})
		c(
			"\\tabularnewline",
			"\\midrule",
			"\\endhead"#,
		#	"\\midrule"
		),
		NULL, # table foot (\multicolumn{})
		c(
			"%\\tabularnewline",
			"\\midrule",
			"%\\tabularnewline",
			"\\endfoot"
		),
		NULL, # table body
		c(
			"\\tabularnewline"
		),		
		NULL, # table body
		c(
			"\\bottomrule",
			"\\end{longtable}"
		),
		NULL # table footer
		)

	head <- c(txt$taxon, minwidth(txt$layer, layer.width, unit),
		minwidth(c(txt$constancy, txt$statistic, txt$quantiles), col.width, unit))
	head <- paste(sapply(head, multicolumn, format = "c"), collapse = "&")
	foot <- "%"
	
	#	format quantile columns accoring to coverscale d vs. c columns
	if (all(qs(x))) {
		columntypes <- begin.longtable(width = c(taxa.width, NA, 3.2, 3.2, rep(NA, 5)), unit = unit,
								columntype = c("p", "c", "X", "d", rep("c", 5)) )
	} else {
		columntypes <- begin.longtable(width = c(taxa.width, NA, rep(3.2, 7)), unit = unit,
								columntype = c("p", "c", "X", rep("d", 6)) )
	}
	r[[  2 ]] <- columntypes
	r[[  3 ]] <- caption(stat.min = stat.min, what = "monoptic", k = k, sp = length(unique(c(tt(x), tt(y)))), nc.n = nc.n, p.method = p.method(x),
		stat.method = stat.method(x), p.max = p.max(x), pr.min = pr.min(x), lang = lang,
		criterion = criterion(x), nc.ps = nc.ps(x), nc.rn = nc.rn(x))
	r[[  5 ]] <- head
	r[[  7 ]] <- head
	r[[  9 ]] <- foot
	r[[ 11 ]] <- list2tex(x, constancy = constancy)
	r[[ 15 ]] <- footer(y, columns = columns, abundance = abundance, lang = lang)
	
	return(unlist(r))

}	