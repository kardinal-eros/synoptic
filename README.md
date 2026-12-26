synoptic
========

Build status
------------

[![R-CMD-check](https://github.com/kardinal-eros/synoptic/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/kardinal-eros/synoptic/actions/workflows/R-CMD-check.yaml)
<!-- [![CRAN_Status_Badge](http://www.r-pkg.org/badges/version/synoptic)](http://cran.r-project.org/package=synoptic) -->

A drop-in replacement for the Latex method in package [vegsoup](https://github.com/kardinal-eros/vegsoup).

Installation
------------

You may directly install the package from GitHub using the below set of commands.

```R
# if not already installed
install.packages("devtools")

library(devtools)

#	optpart is needed by vegsoup, but is no longer available from CRAN
install_github("cran/optpart")

#	install dependency vegsoup from github
install_github("kardinal-eros/vegsoup/pkg")

install_github("kardinal-eros/synoptic")

library(synoptic)
```

Usage
-----

```R
data(windsfeld)
x <- fidelity(VegsoupPartition(updateVegsoup(windsfeld), k = 3))

# all clusters in a single table
as.data.frame(synoptic(x))

# write LaTeX files
latex2triplet(x, path = tempdir())
```

See `vignette("synoptic")` for an introduction (install with `build_vignettes = TRUE`).
