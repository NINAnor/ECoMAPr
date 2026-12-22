# 1.1 ====  ECoMAP Implementation Function (version 1) ====
#' Call the ECoMAP (v1) Model that Uses the inlabru Backbone
#' 
#' @description ECoMAP Version 1 uses the inlabru backbone to generate fitted
#' model objects. Covariate specifications are extracted at occurrence locations
#' before fitting, and the fitted model can be saved as \code{model.rds} in
#' \code{outloc}.
#'
#' @param components An inlabru model components formula or a list of components.
#' @param occData An \code{sf} object containing occurrence data and a response
#' column required by \code{components}.
#' @param covarSpec An optional \code{covariateSpecList} whose values are appended
#' to the effective modelling data before fitting. This is \code{occData}, or an
#' explicit \code{data} argument supplied through \code{...}. It cannot be
#' combined with prebuilt observation models; those models must already contain
#' augmented data.
#' @param outloc A directory in which to save the fitted model as
#' \code{model.rds}. If \code{NULL}, no model file is written.
#' @param numCores An optional integer vector controlling inlabru thread counts.
#' @param ... Additional arguments passed to \code{\link[inlabru]{bru}}. These
#' can be observation models created with \code{inlabru::bru_obs()}, or the
#' named arguments for a single observation model. Prebuilt observation models
#' must contain their own data (or response data); \code{occData} is used for
#' named formula/data calls.
#' @param options A list of inlabru options. An explicitly supplied
#' \code{num.threads} value takes precedence over \code{numCores}.
#' @param .envir The environment used to evaluate model components.
#'
#' @return The fitted \code{inlabru} model object.
#' @export
ECoMAP_bruBackbone <- function(components, occData, covarSpec = NULL, outloc = NULL, numCores = NULL, ..., options = list(), .envir = parent.frame()) {
  # With optional parameters before `...`, unnamed bru_obs objects can be
  # matched to covarSpec, outloc, or numCores. Recover those objects so calls
  # such as bru(components = ..., lik1, lik2) retain the inlabru interface.
  isObservationModel <- function(x) {
    inherits(x, "bru_obs") || inherits(x, "bru_obs_list")
  }
  positionalModels <- list()
  if(isObservationModel(covarSpec)) {
    positionalModels <- c(positionalModels, list(covarSpec))
    covarSpec <- NULL
  }
  if(isObservationModel(outloc)) {
    positionalModels <- c(positionalModels, list(outloc))
    outloc <- NULL
  }
  if(isObservationModel(numCores)) {
    positionalModels <- c(positionalModels, list(numCores))
    numCores <- NULL
  }
  # 1.1.1 ---- Process the input arguments ----
  inoptions <- options
  if(!is.null(numCores) && is.null(inoptions$num.threads)) {
    threadSpec <- is.character(numCores) && length(numCores) == 1 &&
      grepl("^[0-9]+(:[0-9]+)*$", numCores)
    cores <- tryCatch({
      if(threadSpec) {
        as.integer(strsplit(numCores, ":", fixed = TRUE)[[1]])
      } else {
        suppressWarnings(as.integer(numCores))
      }
    }, error = function(err) {
      stop("error encountered processing the number of cores argument: ", err)
    })
    validCores <- length(cores) > 0 && !anyNA(cores) && all(cores > 0)
    if(!threadSpec && validCores) {
      validCores <- all(suppressWarnings(as.numeric(numCores)) == cores)
    }
    if(!isTRUE(validCores)) {
      stop("numCores must contain positive integers")
    }
    inoptions$num.threads <- if(threadSpec) numCores else paste(cores, collapse = ":")
  }
  # Helper function to sanity check model formulas
  formParam <- function(inA) {
    inForm <- tryCatch(stats::as.formula(inA), error = function(err) {
      stop("invalid model formulation: ", err)
    })
    inForm
  }
  if(is.character(components) && length(components) == 1) {
    components <- formParam(components)
  }
  extraArgs <- c(positionalModels, list(...))
  hasObservationModel <- any(vapply(extraArgs, isObservationModel, logical(1)))
  if(!is.null(covarSpec) && hasObservationModel) {
    stop("covarSpec cannot be combined with prebuilt observation models; supply covariate-augmented data in those models")
  }
  if(!requireNamespace("inlabru", quietly = TRUE)) {
    stop("the 'inlabru' package is required to fit an ECoMAP backbone model")
  }
  # `bru()` uses either backwards-compatible named observation arguments or
  # prebuilt bru_obs objects, but not a mixture of the two. Do not add or modify
  # `data` when prebuilt observation models are supplied; they already contain it.
  if(!hasObservationModel) {
    if(is.null(extraArgs$data)) {
      extraArgs$data <- occData
    }
    if(!is.null(covarSpec)) {
      # Apply the specification to the data actually used by bru(), including
      # an explicit data argument supplied through `...`.
      extraArgs$data <- appendCovariateInformation(extraArgs$data, covarSpec)
    }
  }
  modelArgs <- c(list(
    components = components, options = inoptions, .envir = .envir
  ), extraArgs)
  model <- do.call(inlabru::bru, modelArgs)
  if(!is.null(outloc)) {
    if(!dir.exists(outloc) && !dir.create(outloc, recursive = TRUE)) {
      stop("unable to create model output directory: ", outloc)
    }
    saveRDS(model, file.path(outloc, "model.rds"))
  }
  model
}