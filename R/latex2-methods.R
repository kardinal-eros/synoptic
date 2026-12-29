###	section of Latex typesetting function
#	for acronyms see the naming scheme in synoptic-methods.R
#	.tex = returns LaTeX markup of what is named in front
#	.tex.d = the same prepared for dcolumns, .d is not d (diagnostic species)
#	latex utility function to escape special characters in taxon names
#	characters already escaped with a backslash are left as they are
escape.tex <- function (x) {
	gsub("(?<!\\\\)([&%_#])", "\\\\\\1", x, perl = TRUE)
}

#	class synoptic
#	latex utility function to warp fisher test sig. symbols in math superscript
ft.tex <- function (x) {
	i <- ft.s.ij(x)
	r <- r1 <- r2 <- tb.0(x)
	r[] <- paste0(r1[] <- "^{", ft.s(x), r2[] <- "}")
	r[!i] <- "" # erase where not sig.
	return(r)
}
#	latex utility function to prepare constancy values
cs.tex <- function (x) {
	r <- cs(x)
	r[ r == 0 ] <- "."
	return(r)
}
#	constancy as percentage or class, the latter upright as dcolumns are in math mode
.cs.tex <- function (x, constancy = c("percent", "class")) {
	constancy <- match.arg(constancy)
	if (constancy == "percent") return(cs(x))
	r <- cs.class(x)
	r[] <- paste0("\\mathrm{", r, "}")
	return(r)
}
#	typeface for differential species as in Tsiripidis et al. (2009)
.typeface <- function (r, x) {
	i <- match(sp.t(x), c("p", "n", "pn"))
	j <- !is.na(i)
	r[ j ] <- paste0(c("\\mathbf{", "\\mathit{", "\\mathbfit{")[ i[ j ] ],
		gsub("\\mathrm", "", r[ j ], fixed = TRUE), "}")
	return(r)
}
#	latex utility function to prepare constancy values for dcolumns
cs.tex.d <- function (x, align = "+", constancy = "percent") {
	r <- .cs.tex(x, constancy)
	if (criterion(x) == "tsiripidis") r <- .typeface(r, x)
	r[ cs(x) == 0 ] <- "."
	r[] <- paste0(r, align)
	r 
}
#	latex utility function to warp fidelity values in math subscript
fm.tex <- function (x, round = 2, ns = TRUE, threshold = 50, sign = TRUE) {
	ij <- ft.s.ij(x)
	r <- r1 <- r2 <- tb.0(x)
	fm.r <- round(fm(x), 2) * 100
	if (sign) {
		i0 <- tb.0(x)
		i0[ fm.r >= 0 ] <- "+"
		i0[] <- paste0(i0, fm.r)
		fm.r <- i0
	}
	r[] <- paste0(r1[] <- "_{", fm.r, r2[] <- "}")
	if (ns) ij <- ij | cs(x) > threshold
	r[ !ij ] <- "" # erase what is not in scope (not sig. and below threshold)
	return(r)	
}
#	latex utility function to paste ft.tex() and fm.tex()
ft.fm.tex <- function (x, math = FALSE) {
	i <- ft.s.ij(x)	
	r <- tb.0(x)
	r[] <- paste0(ft.tex(x), fm.tex(x))
	if (math) r[ i ] <- paste0("$", r[ i ], "$")
	return(r)
}
#	nc.c.tex = cluster numbers, used to color the cells of these clusters (LaTeX command \\cc)
#	latex utility function to highlight species by cluster groups
nc.c.tex <- function (x, command = "\\cc", constancy = "percent") {
	r <- tb.0(x)
	ri <- cs.tex.d(x, constancy = constancy)
	r[] <- paste0(ri, ft.fm.tex(x))
	ij <- .blocks(x)
	for (i in 1:length(ij)) {
		if ( !any(is.na(ij[[ i ]])) ) { # NA if fisher test is not sig.
			ri <- r[ i, ij[[ i ]] ]
			ii <- ij[[ i ]]
			ri <- apply(cbind(ri, ii), 1, function (x) paste(command, x[ 1 ]) )
			r[ i, ii ] <- ri
		}
	}
	return(r)
}

#	class monoptic
#	latex utility function to warp contingency values in math subscript
ct.tex <- function (x) {
	r <- paste0(c(cs(x)), "_{", c(ct(x)), "}")
	return(r)
}
#	latex utility function to warp contingency values in math subscript prepared for dcolumns
ct.tex.d <- function (x, align = "+", constancy = "percent") {
	r <- paste0(c(.cs.tex(x, constancy)), align, "_{", c(ct(x)), "}")
	return(r)
}

#	latex utility function to generalize calls for quantiles
q.tex <- function (x) {
		r <- matrix(c(q0(x), q0.25(x), q0.5(x), q0.75(x), q1(x)), ncol = 5)
		if (mode(r) == "numeric") r <- round(r, 1)
		return(r)
}
#	latex utility function to highlight faithful and private species
tt.tex <- function (x) {
	r <- escape.tex(tt(x))

	#	faithful in this particular partition: bold
	i1 <- dc(x) & ft.t(x)	
	#	faithful in any partition: bold-italic
	i2 <- d(x) & ft.t(x)
	i2[ i1 ] <- FALSE
	#	not faithful in this particular partition but in another: italic
	i3 <- d(x) & !ft.t(x)
	if (criterion(x) == "tsiripidis") {
		#	positive, positive-negative and negative in this particular partition
		i1 <- c(sp.t(x)) == "p"
		i2 <- c(sp.t(x)) == "pn"
		i3 <- c(sp.t(x)) == "n"
	}
	#	private species
	i4 <- pr(x)
		
	r[ i4 ] <- paste0("! ", r[ i4 ])
	r[ i3 ] <- paste0("\\textit{** ", r[ i3 ], "}")
	r[ i2 ] <- paste0("\\textit{\\textbf{* ", r[ i2 ], "}}")	
	r[ i1 ] <- paste0("\\textbf{", r[ i1 ], "}")
	
	return(r)
}