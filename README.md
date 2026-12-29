
<!-- README.md is generated from README.Rmd. Please edit that file -->

# ECoMAPr

<!-- badges: start -->

<!-- badges: end -->

Repository containing the documentation and workflow code related to
work package 2 of the [ECoMAP
project](https://betweenthefjords.w.uib.no/ecomap/).

## Installation

You can install the development version of ECoMAPr from
[GitHub](https://github.com/NINAnor/ECoMAPr) with the following code:

``` r
# Install the optional INLA dependency for the inlabru backbone. INLA itself has
# some dependencies on Bioconductor packages
# that have their own package manager.
if(!requireNamespace("BiocManager", quietly = TRUE)) {
  install.packages("BiocManager")
}
BiocManager::install(c("graph", "Rgraphviz"), dep = TRUE)
install.packages("INLA", repos = c(getOption("repos"), INLA="https://inla.r-inla-download.org/R/stable"), dep = TRUE)
# Optional: install inlabru for ECoMAP_bruBackbone()
pak::pak("inlabru")
# Install the ECoMAPr package
pak::pak("NINAnor/ECoMAPr")
```

Install the R dependencies with:

``` sh
Rscript scripts/install-r-dependencies.R
```

## Optional Pixi development environment

If you use Pixi on Linux (`linux-64`), you can additionally set up its locked
development environment:

``` sh
pixi install
pixi run setup-pixi-r-dependencies
```

This supplements, rather than replaces, the standard R installation above. The
Pixi task installs only the modelling packages that are not supplied by Pixi. It
pins INLA 25.10.19 and the other R-only packages, using frozen Posit Package
Manager CRAN (2026-12-19) and Bioconductor 3.22 repositories. Shared packages,
including `terra`, `sf`, and `ggplot2`, remain governed by `pixi.lock`.
