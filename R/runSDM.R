# 1.1 ====  runSDM Function ====
#' Run a distribution model
#'
#' @description
#' This function runs a single species distribution model (or series of species
#' distribution models if the \code{group} parameter is not \code{NULL}).
#' The function is also responsible for collating the relevant metadata for the
#' analysis.
#'
#' @param sdmFunc A function that runs the species distribution model.
#' @param occData An \code{\link[sf]{sf}} object containing the occurrence data
#' of the taxa to be modelled.
#' @param group A character scalar that is used identify the column name in
#' \code{occData} that is used to assign the different batches that the species
#' distribution model is going to be applied.  If \code{NULL} (the default),
#' then only a single SDM is run on the entire occurrence data. If a valid
#' column name is given then a separate SDM is run for each subset of the
#' occurrence data based on unique values in that column.
#' @param outLoc A character scalar containing the location to store the output
#' model objects. If \code{group} is \code{NULL} then the model outputs are
#' stored directly in the directory specified. Otherwise, a sub-folder is
#' created for each SDM.
#' @param numCores Integer vector containing the number of processes to be run
#' simultaneously. If \code{group} is not \code{NULL} then the first element of
#' the integer vector is used to divide resources for processing each of the
#' SDMs for the groups.  All unused elements of the integer vector are passed to
#' \code{sdmFunc} (and may be used there to control parallelisation within the
#' SDM function). If \code{NULL}, then defaults to the number of cores
#' available.
#' @param ... Named arguments to be passed to \code{sdmFunc}.
#'
#' @return A named vector containing the exit status or output location returned
#' by each model function.
#'
#' @author Joseph D. Chipperfield, \email{joechip90@@googlemail.com}
#' @seealso \code{\link[terra]{sds}}, \code{\link[terra]{rast}},
#' \code{\link[base]{strptime}}
#' @export
#'
runSDM <- function(sdmFunc, occData, group = NULL, outLoc = tempdir(), numCores = NULL, ...) {
  # 1.1.1 ---- Process the input arguments ----
  # Process the output location parameter
  parOutLoc <- tryCatch(as.character(outLoc), error = function(err) {
    stop("error encountered processing the ouput location argument: ", err)
  })
  if(is.null(parOutLoc) || length(parOutLoc) <= 0) {
    parOutLoc <- tempdir()
  } else if(length(parOutLoc) > 1) {
    warning("output location has a length greater than one: only the first element will be used")
    parOutLoc <- parOutLoc[1]
  }
  if(is.na(parOutLoc)) {
    parOutLoc <- tempdir()
  }
  # Process the occurrence data
  parOccData <- tryCatch(sf::st_as_sf(occData), error = function(err) {
    stop("error encountered processing the occurrence data argument: ", err)
  })
  # Process the grouping parameter
  parGroup <- tryCatch(as.character(group), error = function(err) {
    stop("error encountered processing the grouping argument: ", err)
  })
  isUngrouped <- is.null(parGroup) || length(parGroup) <= 0
  if(isUngrouped) {
    # Keep the requested output directory intact. In particular, the default
    # tempdir() must not be recursively deleted before an ungrouped model run.
    groupVals <- rep(basename(parOutLoc), nrow(parOccData))
  } else if(length(parGroup) == 1 && parGroup %in% names(parOccData)) {
    groupVals <- tryCatch(as.character(parOccData[[parGroup]]), error = function(err) {
      stop("error encountered processing the grouping argument: unable to convert selected column to character vector(", err, ")")
    })
  } else {
    groupVals <- parGroup[0:(nrow(parOccData) - 1) %% length(parGroup) + 1]
  }
  if(anyNA(groupVals)) {
    warning("NA values found in grouping variable: associated occurrence rows will be ignored")
    parOccData <- parOccData[!is.na(groupVals), ]
    groupVals <- groupVals[!is.na(groupVals)]
  }
  uniqueGroups <- unique(groupVals)
  if(isUngrouped) {
    groupOutLocs <- stats::setNames(parOutLoc, uniqueGroups)
  } else {
    # Group values become directory names. Reject empty, relative, absolute,
    # wildcard, and parent-directory components before any recursive deletion.
    validateGroup <- function(group) {
      if(length(group) != 1 || is.na(group) || !nzchar(group) ||
         group %in% c(".", "..") || grepl("[/\\\\]", group) ||
         grepl("^[A-Za-z]:", group) || grepl("*", group, fixed = TRUE) ||
         grepl("?", group, fixed = TRUE) || grepl("[", group, fixed = TRUE) ||
         grepl("]", group, fixed = TRUE)) {
        stop("invalid grouping value: group names must be non-empty path components")
      }
    }
    invisible(lapply(uniqueGroups, validateGroup))
    outputRoot <- normalizePath(parOutLoc, mustWork = FALSE)
    groupOutLocs <- stats::setNames(file.path(parOutLoc, uniqueGroups), uniqueGroups)
    # Construct the containment check from the normalized parent so a
    # first-time relative output path is handled consistently.
    normalizedGroupOutLocs <- normalizePath(
      file.path(outputRoot, uniqueGroups), mustWork = FALSE
    )
    if(any(dirname(normalizedGroupOutLocs) != outputRoot)) {
      stop("invalid grouping value: output directory escapes the output location")
    }
  }
  # Process the number of cores parameter
  if(is.null(numCores) || length(numCores) <= 0) {
    parNumCores <- parallelly::availableCores()
  } else {
    parNumCores <- tryCatch(as.integer(numCores), error = function(err) {
      stop("error encountered processing the number of cores argument: ", err)
    })
    if(length(parNumCores) <= 0 || is.na(parNumCores[1]) || parNumCores[1] <= 0) {
      warning("invalid number of cores provided as argument: setting cores to 1")
      parNumCores[1] <- 1
    }
  }
  # Collect together the other parameters
  otherParams <- eval(substitute(alist(...)))
  # 1.1.2 ---- Initialise parallelisation ----
  parNumCores[1] <- min(parNumCores[1], length(uniqueGroups))
  # Distribute the groups to process between the cores
  groupsInCores <- lapply(1:parNumCores[1], FUN = function(coreNum, uniqueGroups, totCores) {
    uniqueGroups[0:(length(uniqueGroups) - 1) %% totCores + 1 == coreNum]
  }, uniqueGroups = uniqueGroups, totCores = parNumCores[1])
  # 1.1.3 ---- Function to process groups ----
  runGroups <- function(groupsToProc, parOutLoc, parOccData, groupVals, otherParams, sdmFunc, numCores, requiredPackages, groupOutLocs) {
    # Create a future to run the group block
    future::future({
      # Iterate over each group and run the SDM on each group in turn
      stats::setNames(sapply(X = groupsToProc, FUN = function(curGroup, parOutLoc, parOccData, groupVals, otherParams, sdmFunc, numCores, groupOutLocs) {
        # Filter out the occurrence data entries that belong in the current group
        curOccData <- parOccData[groupVals == curGroup, , drop = FALSE]
        # Create an output folder to store the model outputs
        curOutLoc <- groupOutLocs[[curGroup]]
        # Grouped outputs are deleted once above with expand = FALSE. Never
        # recursively delete an ungrouped output directory here.
        if(!dir.exists(curOutLoc) && !dir.create(curOutLoc, recursive = TRUE)) {
          stop("unable to create output folder at ", curOutLoc)
        }
        # Redirect the output and message to a log file
        outConnec <- file(file.path(curOutLoc, "log.txt"), open = "a+")
        sink(outConnec, append = TRUE, type = "output")
        sink(outConnec, append = TRUE, type = "message")
        on.exit({
          sink(type = "output")
          sink(type = "message")
          close(outConnec)
        }, add = TRUE)
        # Create a new set of parameters for the currently processed group
        allParams <- append(otherParams, list(
          occData = curOccData,
          outLoc = curOutLoc,
          numCores = numCores
        ))
        # Call the SDM function using the aggregated parameter set
        do.call(sdmFunc, allParams)
      }, parOutLoc = parOutLoc, parOccData = parOccData, groupVals = groupVals, otherParams = otherParams, sdmFunc = sdmFunc, numCores = numCores, groupOutLocs = groupOutLocs), groupsToProc)
    }, packages = requiredPackages, seed = TRUE, conditions = structure("condition", exclude = "message"), globals = list(
      groupsToProc = groupsToProc, parOutLoc = parOutLoc, parOccData = parOccData, groupVals = groupVals, otherParams = otherParams, sdmFunc = sdmFunc, numCores = numCores, groupOutLocs = groupOutLocs
    ))
  }
  # 1.1.4 ---- Process each of the groups in parallel ----
  # Set the amount of parallelisation that will go on within each of the model run scripts
  if(length(groupsInCores) <= 1) {
    coreToUse <- parNumCores
  } else if(length(parNumCores) > 1) {
    coreToUse <- parNumCores[2:length(parNumCores)]
  } else {
    coreToUse <- 1
  }
  # Retrieve a list of packages that are required for the parallel runs
  requiredPackages <- gsub(
    "\\s*\\(.*$",
    "",
    unlist(strsplit(unlist(utils::packageDescription("ECoMAPr", fields = c("Imports", "Enhances", "Depends"))), "\\s*,\\s*", perl = TRUE)),
    perl = TRUE)
  requiredPackages <- unique(c(requiredPackages[requiredPackages != "R" & sapply(X = requiredPackages, FUN = function(curName) {
    length(find.package(curName, quiet = TRUE)) > 0
  })], loadedNamespaces()))
  # Delete only literal grouped output directories. Ungrouped output directories
  # are preserved, and wildcard expansion must never be enabled here.
  if(!isUngrouped) {
    unlink(groupOutLocs, recursive = TRUE, expand = FALSE)
  }
  # Start the processes
  futureVec <- lapply(X = groupsInCores, FUN = runGroups, parOutLoc = parOutLoc, parOccData = parOccData, groupVals = groupVals, otherParams = otherParams, sdmFunc = sdmFunc, numCores = coreToUse, requiredPackages = requiredPackages, groupOutLocs = groupOutLocs)
  statusTextLength <- 0
  while(!all(future::resolved(futureVec))) {
    # Delete previous status message
    if(statusTextLength > 0) {
      message(rep(c("\b", " ", "\b"), rep(statusTextLength, 3)), appendLF = FALSE)
    }
    # Create a new status message about the processes
    statusText <- paste("Process ", 1:length(groupsInCores), ": ", sapply(X = groupsInCores, FUN = function(groupVals, groupOutLocs) {
      outText <- "initialising"
      hasProcessed <- dir.exists(groupOutLocs[groupVals])
      if(any(hasProcessed)) {
        curgroupIndx <- max(which(hasProcessed), na.rm = TRUE)
        outText <- paste("processing group ", groupVals[curgroupIndx], " (group ", curgroupIndx, " out of ", length(groupVals), ")", sep = "")
      }
    }, groupOutLocs = groupOutLocs), sep = "", collapse = "\n")
    statusTextLength <- nchar(statusText)
    message(statusText, appendLF = FALSE)
    utils::flush.console()
    # Sleep for a minute before querying whether the processes are complete again
    Sys.sleep(60)
  }
  # Retrieve the model object locations from the completed futures
  outObLocs <- unlist(lapply(X = futureVec, FUN = future::value))
  if(any(is.na(outObLocs))) {
    failedGroups <- names(outObLocs)[is.na(outObLocs)]
    outText <- paste("\tGroup", failedGroups, "- see", file.path(parOutLoc, failedGroups, "log.txt"), "for details", sep = " ", collapse = "\n")
    warning("at least one group encountered an error when creating the model object:\n", outText)
  }
  outObLocs
}
