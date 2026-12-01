
<!-- README.md is generated from README.Rmd. Please edit that file -->

# ECoMAPr

<!-- badges: start -->

<!-- badges: end -->

Repository containing the documentation and workflow code related to
work package 2 of the [ECoMAP
project](https://betweenthefjords.w.uib.no/ecomap/).

## Installation

You can install the development version of ECoMAPr from
[GitHub](https://github.com/) with the following code:

``` r
# Install the INLA dependancy for the ECoMAPr package (we are working to remove
# this dependancy).  INLA itself has some dependencies on Bioconductor packages
# that have their own package manager.
if(!requireNamespace("BiocManager", quietly = TRUE)) {
  install.packages("BiocManager")
}
BiocManager::install(c("graph", "Rgraphviz"), dep = TRUE)
install.packages("INLA", repos = c(getOption("repos"), INLA="https://inla.r-inla-download.org/R/stable"), dep = TRUE)
# Install the ECoMAPr package
pak::pak("NINAnor/ECoMAPr")
```
