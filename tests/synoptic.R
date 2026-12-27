library(vegsoup)
library(synoptic)

data(windsfeld)
set.seed(1)
obj <- fidelity(VegsoupPartition(updateVegsoup(windsfeld), k = 3), verbose = FALSE)
p <- FisherTest(obj)

###	adjust p-values
x0 <- synoptic(obj)
x1 <- synoptic(obj, p.adjust = "BH")

#	no adjustment by default
stopifnot(identical(x0, synoptic(obj, p.adjust = "none")))
stopifnot(p.method(x0) == "none", p.method(x1) == "BH")
stopifnot(identical(ft.s.ij(x0), t(sapply(x0, "[[", "ft")) <= 0.05))

#	all tests are adjusted together
q <- matrix(p.adjust(p, "BH"), nrow(p))
stopifnot(all.equal(unname(t(sapply(x1, "[[", "ft"))), q))
stopifnot(identical(ft.t(x1), rowSums(q <= 0.05) > 0))
stopifnot(sum(d(x1)) < sum(d(x0)))
stopifnot(inherits(try(synoptic(obj, p.adjust = "foo"), silent = TRUE), "try-error"))

m0 <- monoptic(obj)
m1 <- monoptic(obj, p.adjust = "BH")
stopifnot(p.method(m1) == "BH", p.method(m1[[ 2 ]]) == "BH")

###	data.frame
w <- as.data.frame(x1)
stopifnot(nrow(w) == length(x1), identical(w$taxon, tt(x1)))
stopifnot(all.equal(unname(as.matrix(w[ paste0("constancy.", 1:3) ])), unname(cs(x1))))
stopifnot(all.equal(unname(as.matrix(w[ paste0("p.value.", 1:3) ])), q))
stopifnot(all(w$frequency == fq(x1)), identical(w$faithful, d(x1)))

l <- as.data.frame(x1, long = TRUE)
stopifnot(nrow(l) == length(x1) * nc(x1))
stopifnot(all.equal(l$fidelity, as.vector(t(fm(x1)))))
stopifnot(identical(as.vector(tapply(l$faithful, factor(l$abbr, names(x1)), any)), d(x1)))

#	monoptic objects hold the species present in the cluster
m <- as.data.frame(m1)
i <- l$contingency > 0
key <- function (x) paste(x$cluster, x$abbr)
stopifnot(setequal(key(m), key(l[ i, ])))
l <- l[ match(key(m), key(l)), ]
row.names(l) <- NULL
stopifnot(all.equal(m, l))
stopifnot(nrow(as.data.frame(m1[[ 2 ]])) == length(m1[[ 2 ]]))

#	survives a CSV file
f <- tempfile()
write.csv(w, f, row.names = FALSE)
#	taxon names may hold non ASCII characters, which depend on the locale
stopifnot(all.equal(read.csv(f)[ -2 ], w[ -2 ]))

###	escape special characters
stopifnot(identical(escape.tex(c("A & B", "50% x_y #1", "A \\& B", "Carex")),
	c("A \\& B", "50\\% x\\_y \\#1", "A \\& B", "Carex")))

bad <- "Aus & bus 50% x_y #1"
good <- "Aus \\& bus 50\\% x\\_y \\#1"

#	in table body and footer
rename <- function (x, i) {
	x[[ i ]]$tt <- bad
	x
}
check <- function (x, ...) {
	f <- tempfile()
	latex2(x, file = f, ...)
	r <- readLines(f)
	stopifnot(any(grepl(good, r, fixed = TRUE)), !any(grepl(bad, r, fixed = TRUE)))
	invisible(r)
}
r <- check(rename(x1, which(d(x1))[ 1 ]))
stopifnot(any(grepl("adjusted for multiple testing (BH)", r, fixed = TRUE)))
check(rename(x0, which(!d(x0))[ 1 ]), faithful = FALSE)
r <- check(rename(x0, which(fq(x0) == 1)[ 1 ]), abundance = 1)
stopifnot(!any(grepl("adjusted", r)))

m <- m0
class(m) <- NULL
m[[ 1 ]] <- rename(m0[[ 1 ]], which.max(fq(m0[[ 1 ]])))
m[[ 2 ]] <- rename(m0[[ 2 ]], which.min(fq(m0[[ 2 ]])))
class(m) <- class(m0)
r <- check(m, abundance = 1)
stopifnot(sum(grepl(good, r, fixed = TRUE)) == 2)

#	all three tables at once
p <- tempfile()
dir.create(p)
latex2triplet(obj, path = p, p.adjust = "BH")
stopifnot(length(dir(p)) == 3)
for (i in dir(p, full.names = TRUE)) stopifnot(any(grepl("(BH)", readLines(i), fixed = TRUE)))

###	captions, language, cluster names and constancy classes
tex <- function (x, ...) {
	f <- tempfile()
	latex2(x, file = f, ...)
	readLines(f)
}
cap <- function (r) grep("\\caption{", r, fixed = TRUE, value = TRUE)
has <- function (r, x) any(grepl(x, r, fixed = TRUE))

stopifnot(stat.method(x0) == "r.g", stat.method(m0) == "r.g")
r <- cap(tex(x0))
stopifnot(has(r, "Fidelity measure: r.g."), has(r, "Fisher test: 0.05."))

r <- tex(x0, lang = "de", clusters = c("A & B", "C", "D"), abundance = 3)
stopifnot(has(r, "[ngerman]"), has(cap(r), "Synoptische Tabelle mit 3 Gruppen"))
stopifnot(has(r, "\\textbf{A \\& B}"), has(r, "A \\& B:1"))
stopifnot(inherits(try(tex(x0, clusters = "A"), silent = TRUE), "try-error"))

p <- ct(x0) / rep(nc.n(x0), each = length(x0))
i <- cs.class(x0)
stopifnot(identical(i == "", p == 0), all(p[ i == "I" ] <= 0.2), all(p[ i == "V" ] > 0.8))
stopifnot(all(p[ i == "III" ] > 0.4 & p[ i == "III" ] <= 0.6))
stopifnot(has(tex(x0, constancy = "class"), "\\mathrm{V}"))
stopifnot(has(tex(m0, constancy = "class", abundance = 1), "\\mathrm{V}"))

#	unique labels, cluster names in captions
r <- tex(m0, abundance = 1, clusters = c("A", "B", "C"), lang = "de")
stopifnot(identical(grep("\\label", r, fixed = TRUE, value = TRUE), paste0("\\label{THELABEL-", 1:3, "}")))
stopifnot(has(cap(r)[ 2 ], "Gruppe \\textbf{B}"))

#	width and unit are applied
r <- tex(x0, taxa.width = 5, col.width = 1.5, unit = "cm")
stopifnot(has(r, "p{5cm}"), has(r, "\\ifdim\\width<1.5cm 1.5cm"))
stopifnot(!has(tex(x0), "\\makebox"))

###	private species
m2 <- monoptic(obj, pr.min = 2)
stopifnot(pr.min(m0) == 1, pr.min(m2) == 2)
for (i in 1:3) stopifnot(identical(pr(m2[[ i ]]), pr(m0[[ i ]]) & c(ct(m0[[ i ]])) >= 2))
stopifnot(has(cap(tex(m2, abundance = 1)), "with at least 2 occurrences"))

###	same defaults
stopifnot(formals(latex2triplet)$stat.min == formals(synoptic)$stat.min)
p <- tempfile()
dir.create(p)
latex2triplet(obj, path = p, lang = "de", pr.min = 2)
for (i in dir(p, full.names = TRUE)) stopifnot(has(readLines(i), "[ngerman]"))

###	constancy criterion
xc <- synoptic(obj, criterion = "character")
xd <- synoptic(obj, criterion = "differential")
stopifnot(criterion(x0) == "fidelity", criterion(xc) == "character")
stopifnot(inherits(try(synoptic(obj, criterion = "foo"), silent = TRUE), "try-error"))

#	compare with a plain implementation
n <- nc.n(x0)
p <- ct(x0) / rep(n, each = length(x0)) * 100
sig <- FisherTest(obj) <= 0.05
for (i in 1:3) {
	o <- pmax(p[ , -i ][ , 1 ], p[ , -i ][ , 2 ])
	a <- p[ , i ] > 0 & round(p[ , i ] - 2 * o, 6) >= 0 & sig[ , i ]
	stopifnot(all(sp.c(x0)[ , i ] == a))
	stopifnot(all(sp.d(x0)[ , i ] == (a & round(p[ , i ] - o, 6) >= 10 & round(o, 6) <= 20)))
}
stopifnot(identical(d(xc), unname(rowSums(sp.c(x0)) > 0)), identical(d(xd), unname(rowSums(sp.d(x0)) > 0)))
stopifnot(any(d(xd)), sum(d(xd)) < sum(d(xc)))

#	thresholds are inclusive: twice, 10 points more, 20 percent elsewhere
ratio <- synoptic:::.ratio
stopifnot(identical(ratio(cbind(2, 1), c(3, 3))[ 1, ], c(TRUE, FALSE)))
stopifnot(identical(ratio(cbind(2, 1), c(6, 6))[ 1, ], c(TRUE, FALSE)))
stopifnot(ratio(cbind(4, 2), c(10, 10), strict = TRUE)[ 1 ], ratio(cbind(2, 1), c(10, 10), strict = TRUE)[ 1 ])
stopifnot(!ratio(cbind(6, 3), c(10, 10), strict = TRUE)[ 1 ], !ratio(cbind(9, 4), c(100, 100), strict = TRUE)[ 1 ])
stopifnot(!any(ratio(cbind(0, 0), c(3, 3))), !any(ratio(cbind(3), 3)))

l <- as.data.frame(xc, long = TRUE)
stopifnot(identical(l$faithful, l$character), sum(l$differential) == sum(sp.d(x0)))
stopifnot(identical(as.data.frame(x0)$character.2, unname(sp.c(x0)[ , 2 ])))

mc <- monoptic(obj, criterion = "character")
for (i in 1:3) stopifnot(identical(tt(mc[[ i ]])[ dc(mc[[ i ]]) ], tt(xc)[ sp.c(xc)[ , i ] ]))

#	only the cluster a species is faithful to is shaded
r <- tex(xc)
stopifnot(has(cap(r), "Character species have"), !has(cap(r), "Statistics threshold"))
stopifnot(sum(lengths(regmatches(r, gregexpr("\\cc ", r, fixed = TRUE)))) == sum(d(xc)))
stopifnot(has(cap(tex(xd, lang = "de")), "Trennarten sind"), has(cap(tex(mc, abundance = 1)), "Character species have"))
invisible(tex(xc, faithful = FALSE))

###	differential species according to Tsiripidis et al. (2009)
xt <- synoptic(obj, criterion = "tsiripidis")
z <- differential(obj, min.size = 0)
stopifnot(identical(unname(sp.t(xt)), unname(z$differential)), identical(sp.t(x0), sp.t(xt)))
stopifnot(identical(d(xt), unname(z$type != "none")), criterion(xt) == "tsiripidis")
#	includes species of several clusters and species without sig. fisher test
stopifnot(any(rowSums(sp.t(xt) == "p") > 1), any(d(xt) & !ft.t(xt)))

#	all positively differentiated clusters are shaded, typeface gives the type
count <- function (r, x) sum(lengths(regmatches(r, gregexpr(x, r, fixed = TRUE))))
b <- tex(xt)
b <- b[ (grep("\\endfoot", b, fixed = TRUE) + 1):length(b) ]
stopifnot(count(b, "\\cc ") == sum(sp.t(xt) == "p"), count(b, "\\mathbf{") == sum(sp.t(xt) == "p"))
stopifnot(count(b, "\\mathit{") == sum(sp.t(xt) == "n" & cs(xt) > 0))
stopifnot(count(b, "\\mathbfit{") == sum(sp.t(xt) == "pn"))
stopifnot(!has(tex(x0), "\\mathbf{"), has(tex(xt, constancy = "class"), "\\mathbf{{"))
r <- cap(tex(xt, lang = "de"))
stopifnot(has(r, "Tsiripidis"), has(r, "fett-kursiv"), !has(r, "Treuema{\\ss}es"))
invisible(tex(xt, faithful = FALSE))

mt <- monoptic(obj, criterion = "tsiripidis")
for (i in 1:3) {
	j <- match(names(mt[[ i ]]), names(xt))
	stopifnot(identical(dc(mt[[ i ]]), unname(sp.t(xt)[ j, i ] == "p")))
	stopifnot(identical(grepl("\\textit{**", tt.tex(mt[[ i ]]), fixed = TRUE), unname(sp.t(xt)[ j, i ] == "n")))
}
stopifnot(has(cap(tex(mt, abundance = 1)), "positively differentiating for this particular partition"))
stopifnot(identical(as.data.frame(xt)$tsiripidis.2, unname(sp.t(xt)[ , 2 ])))
p <- tempfile()
dir.create(p)
latex2triplet(obj, path = p, criterion = "tsiripidis")
stopifnot(length(dir(p)) == 3)

###	plot size and species richness
part <- partitioning(obj)
stopifnot(all.equal(nc.rn(x0), as.vector(tapply(richness(obj, "sample")[ names(part) ], part, mean))))
s <- sites(obj)
stopifnot(all.equal(nc.ps(x0), as.vector(tapply((s$plsx * s$plsy), part[ rownames(s) ], median))))
stopifnot(all.equal(nc.ps(synoptic(obj, plot.size = "plsx")), as.vector(tapply(s$plsx, part[ rownames(s) ], median))))
stopifnot(all(is.na(nc.ps(synoptic(obj, plot.size = NULL)))))
stopifnot(inherits(try(synoptic(obj, plot.size = "foo"), silent = TRUE), "try-error"))
r <- tex(x0)
stopifnot(has(r, "Plot size"), has(r, sprintf("%.1f", nc.rn(x0)[ 1 ])))
r <- tex(synoptic(obj, plot.size = NULL))
stopifnot(!has(r, "Plot size"), has(r, "{Species}"))
stopifnot(has(cap(tex(m0, abundance = 1, lang = "de")), "Mittlere Artenzahl"))

###	sufficiently characterised
s <- sufficient(x0)
stopifnot(all(s$character >= s$differential), !any(s$central), all(s$sufficient == (s$cs.sum >= 100 & s$cs.max >= 20)))
#	each threshold can fail, only a single failing cluster is central
i <- which.min(s$cs.sum)
s1 <- sufficient(x0, sum.min = min(s$cs.sum) + 1)
stopifnot(!s1$sufficient[ i ], identical(which(s1$central), i))
stopifnot(!any(sufficient(x0, sum.min = Inf)$central), !any(sufficient(x0, cs.min = 101)$sufficient))
#	clusters without character species
s0 <- sufficient(x0[ rowSums(sp.c(x0)) == 0 ])
stopifnot(all(s0$cs.sum == 0), all(s0$cs.max == 0), !any(s0$sufficient))

###	objects created before 0.1-9
old <- x0
class(old) <- NULL
old <- lapply(old, function (x) x[ !names(x) %in% c("sp.c", "sp.d", "sp.t", "nc.ps", "nc.rn", "criterion") ])
class(old) <- "synoptic"
stopifnot(identical(d(old), d(x0)), criterion(old) == "fidelity", !has(tex(old), "Plot size"))
stopifnot(inherits(try(sufficient(old), silent = TRUE), "try-error"))
