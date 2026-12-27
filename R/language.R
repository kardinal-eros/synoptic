#	text used in tables, umlauts are given as LaTeX commands to keep the code ASCII
.text <- function (lang = c("en", "de")) {
	lang <- match.arg(lang)
	switch(lang,
	en = list(
		babel = "english",
		continued = "continued",
		taxon = "Taxon",
		cluster = "Cluster",
		releves = "Relevees",
		size = "Plot size",
		richness = "Species",
		layer = "Layer",
		constancy = "Constancy",
		statistic = "Statistic",
		quantiles = c("Min", "Lower", "Median", "Upper", "Max"),
		synoptic = "Synoptic table for %s partitions.",
		monoptic = "Summary table for partition \\textbf{%s} with %s plots and %s species.",
		stat.method = "Fidelity measure: %s.",
		criterion = list(
			character = "Character species have at least twice the constancy of any other cluster.",
			differential = paste("Differential species have at least twice the constancy of any other cluster,",
				"differ by at least 10 percentage points and do not exceed 20 percent elsewhere."),
			tsiripidis = "Differential species according to the algorithm of Tsiripidis et al. (2009)."),
		typeface = "Constancy is in bold face if a species is positively differentiating, in italics if negatively and in bold italics if positively-negatively.",
		size.head = "Plot size is the median in square metres.",
		size.caption = "Median plot size: %s square metres.",
		richness.head = "Species is the mean number of species per plot.",
		richness.caption = "Mean number of species per plot: %s.",
		stat.min = "Statistics threshold (multiplied by 100): %s.",
		p.max = "Significance threshold of Fisher test: %s.",
		p.method = "P-values of Fisher test adjusted for multiple testing (%s).",
		total = "Total number of relevees: %s. Number of species in table: %s.",
		legend = paste(
			"Faithful species for this particular partition are depicted in bold face;",
			"those being faithful to another partition, not this particular one, are highlighted with an asterisk and in bold-italic.",
			"Further, species that are faithful to any partition but do not achieve a significant",
			"Fisher test (negatively associated with this particular cluster) are marked with two asterisks and in italic typeface."),
		legend.tsiripidis = paste(
			"Species that are positively differentiating for this particular partition are depicted in bold face,",
			"positively-negatively differentiating species are highlighted with an asterisk and in bold-italic,",
			"negatively differentiating species are marked with two asterisks and in italic typeface."),
		private = "Finally, private species to this cluster are labeled with exclamation mark.",
		private.min = "Finally, private species to this cluster with at least %s occurrences are labeled with exclamation mark.",
		rare = "Species below abundance threshold",
		rare.private = "Private species below abundance threshold",
		rare.remaining = "Remaining species within threshold",
		rare.marked = "Private species are marked with !."
	),
	de = list(
		babel = "ngerman",
		continued = "Fortsetzung",
		taxon = "Taxon",
		cluster = "Gruppe",
		releves = "Aufnahmen",
		size = "Fl\\\"ache",
		richness = "Artenzahl",
		layer = "Schicht",
		constancy = "Stetigkeit",
		statistic = "Treue",
		quantiles = c("Min", "Q25", "Median", "Q75", "Max"),
		synoptic = "Synoptische Tabelle mit %s Gruppen.",
		monoptic = "\\\"Ubersicht f\\\"ur Gruppe \\textbf{%s} mit %s Aufnahmen und %s Arten.",
		stat.method = "Treuema{\\ss}: %s.",
		criterion = list(
			character = "Kennarten sind in einer Gruppe mindestens doppelt so stet wie in jeder anderen.",
			differential = paste("Trennarten sind in einer Gruppe mindestens doppelt so stet wie in jeder anderen,",
				"mit mindestens 10 Prozentpunkten Abstand und h\\\"ochstens 20 Prozent Stetigkeit in den anderen Gruppen."),
			tsiripidis = "Trennarten nach dem Algorithmus von Tsiripidis et al. (2009)."),
		typeface = "Die Stetigkeit ist fett gesetzt, wenn eine Art positiv differenziert, kursiv, wenn negativ, und fett-kursiv, wenn positiv-negativ.",
		size.head = "Fl\\\"ache: Median in Quadratmetern.",
		size.caption = "Mediane Aufnahmefl\\\"ache: %s Quadratmeter.",
		richness.head = "Artenzahl: Mittelwert je Aufnahme.",
		richness.caption = "Mittlere Artenzahl je Aufnahme: %s.",
		stat.min = "Schwellenwert des Treuema{\\ss}es (mit 100 multipliziert): %s.",
		p.max = "Signifikanzschwelle des Fisher-Tests: %s.",
		p.method = "P-Werte des Fisher-Tests f\\\"ur multiples Testen korrigiert (%s).",
		total = "Aufnahmen insgesamt: %s. Arten in der Tabelle: %s.",
		legend = paste(
			"Treue Arten dieser Gruppe sind fett gesetzt;",
			"Arten, die einer anderen Gruppe treu sind, sind mit einem Stern markiert und fett-kursiv gesetzt.",
			"Arten, die einer anderen Gruppe treu sind, in dieser Gruppe aber keinen signifikanten",
			"Fisher-Test erreichen, sind mit zwei Sternen markiert und kursiv gesetzt."),
		legend.tsiripidis = paste(
			"Arten, die diese Gruppe positiv differenzieren, sind fett gesetzt,",
			"positiv-negativ differenzierende Arten sind mit einem Stern markiert und fett-kursiv gesetzt,",
			"negativ differenzierende Arten sind mit zwei Sternen markiert und kursiv gesetzt."),
		private = "Arten, die nur in dieser Gruppe vorkommen, sind mit einem Rufzeichen markiert.",
		private.min = "Arten, die nur in dieser Gruppe und dort mindestens %s-mal vorkommen, sind mit einem Rufzeichen markiert.",
		rare = "Arten bis zum H\\\"aufigkeitsschwellenwert",
		rare.private = "Nur in dieser Gruppe vorkommende Arten bis zum H\\\"aufigkeitsschwellenwert",
		rare.remaining = "\\\"Ubrige Arten bis zum Schwellenwert",
		rare.marked = "Nur in dieser Gruppe vorkommende Arten sind mit ! markiert."
	))
}

#	names of clusters for use in LaTeX, defaults to cluster numbers
.clusters <- function (clusters = NULL, k) {
	if (is.null(clusters)) return(as.character(1:k))
	if (length(clusters) != k) {
		stop("clusters must give one name for each of the ", k, " clusters", call. = FALSE)
	}
	return(escape.tex(as.character(clusters)))
}
