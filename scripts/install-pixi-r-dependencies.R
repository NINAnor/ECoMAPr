# Install the R-only modelling dependencies used by the Pixi environment.
# Shared R and system packages (including terra, sf, and ggplot2) come from
# pixi.lock. Frozen repositories provide stable sources for the pinned
# CRAN/Bioconductor packages; INLA is pinned separately because it is not on CRAN.
cran_repo <- "https://packagemanager.posit.co/cran/2026-12-19"
bioc_repo <- "https://packagemanager.posit.co/bioconductor/packages/3.22/bioc"
inla_repo <- "https://inla.r-inla-download.org/R/stable"
library_path <- .libPaths()[1]

if (!requireNamespace("remotes", quietly = TRUE)) {
  stop("the 'remotes' package is required; run 'pixi install' before this script")
}

cran_repos <- c(CRAN = cran_repo)
bioc_repos <- c(CRAN = cran_repo, Bioconductor = bioc_repo)

pinned_packages <- list(
  BiocGenerics = list(version = "0.56.0", repos = bioc_repos),
  BiocVersion = list(version = "3.22.0", repos = bioc_repos),
  graph = list(version = "1.88.1", repos = bioc_repos),
  Rgraphviz = list(version = "2.54.0", repos = bioc_repos),
  MatrixModels = list(version = "0.5-4", repos = cran_repos),
  sp = list(version = "2.2-4", repos = cran_repos),
  splancs = list(version = "2.01-45", repos = cran_repos),
  tidyr = list(version = "1.3.2", repos = cran_repos),
  fmesher = list(version = "0.8.0", repos = cran_repos),
  inlabru = list(version = "2.15.0", repos = cran_repos),
  iso8601 = list(version = "0.1.2", repos = cran_repos),
  tidyterra = list(version = "1.3.1", repos = cran_repos),
  INLA = list(
    version = "25.10.19",
    repos = c(CRAN = cran_repo, INLA = inla_repo)
  )
)

install_pinned <- function(package, version, repos) {
  installed_version <- tryCatch(
    packageVersion(package, lib.loc = library_path),
    error = function(err) NULL
  )
  if (!is.null(installed_version) && installed_version == package_version(version)) {
    return(invisible())
  }

  remotes::install_version(
    package,
    version = version,
    lib = library_path,
    repos = repos,
    dependencies = FALSE,
    upgrade = "never",
    force = TRUE
  )
  actual_version <- packageVersion(package, lib.loc = library_path)
  if (actual_version != package_version(version)) {
    stop(
      "installed ", package, " ", as.character(actual_version),
      " instead of ", version
    )
  }
  invisible()
}

for (package in names(pinned_packages)) {
  spec <- pinned_packages[[package]]
  install_pinned(package, spec$version, spec$repos)
}
