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
