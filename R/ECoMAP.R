# 1.1 ====  ECoMAP Implementation Function (version 1) ====
#' Call the ECoMAP (v1) Model that Uses the inlabru Backbone
#' 
#' @description ECoMAP Version 1 uses the inlabru backbone to generate fitted
#' model objects
ECoMAP_bruBackbone <- function(components, occData, covarSpec = NULL, outloc, numCores, ..., options = list(), .envir = parent.frame()) {
  # 1.1.1 ---- Process the input arguments ----
  inoptions <- options
  if(!is.null(numCores) && is.null(inoptions$num.threads)) {
    if(is.character(numCores)) {
      inoptions$num.threads <- numCores
    } else {
      inoptions$num.threads <- tryCatch(as.character(as.interger(numCores)), error = function(err) {
        stop("error encountered processing the number of cores argument:", err)
      })
    }
    inoptions$num.threads <- paste(inoptions$num.threads, collapse = ":")
  }
  # Helper function to sanity check model formulas
  formParam <- function(inA) {
    inForm <- tryCatch(as.formula(inA), error = function(err) {
      stop("invalid model formulation: ", err)
    })
    inForm
  }
}