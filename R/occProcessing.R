### 1.1 ==== Classify Occurrence Data ====
#' @title Classify Occurrence Data
#'
#' @description Function to take species occurrence data and classify it into
#' categories of 'presence only', 'presence/absence', or 'density'.
#'
#' @param occData A data frame (or object that inherits from a data frame)
#' containing the occurrence data to classify.
#' @param datasetIDCol A character vector containing the name of the column
#' containing a the dataset ID grouping variable.
#' @param occurrenceStatusCol A character vector containing the name of the
#' column(s) containing the occurrence status (marked as \code{"PRESENT"} or
#' \code{"ABSENT"}).
#' @param densityCol A character vector containing the name of the column(s)
#' containing the density data.
#' @param timeCol A character vector containing the column(s) containing the
#' information on the collection date/time.  This is assumed to take the format
#' of the ISO 8601-1:2019 standard (see this
#' [technical note](https://techdocs.gbif.org/en/data-processing/temporal-interpretation)
#' for more information).  If \code{NULL} then no temporal information is
#' processed.
#' @param occurrenceOutColName A character scalar giving the name for the extra
#' column that will be appended to the occurrence data that will store the
#' combined occurrence information.
#' @param densityOutColName A character scalar giving the name for the extra
#' column that will be appended to the density data that will store the combined
#' density information.
#' @param timeOutColName A character vector giving the name for the extra
#' column(s) that will be appended to each of the sorted data frames that will
#' store the collection date and time (as a \code{POSIXct} vector) after
#' processing the time stamps provided in \code{timeCol}.  If the information in
#' \code{timeCol} represents a range of dates then, if \code{timeOutColName} is
#' length 1. only the latter date is retained. If \code{timeOutColName} is
#' length 2 then the start date/time is placed in the column given by the first
#' element in the end date/time is placed in the column given by the second
#' element.
#'
#' @return A list with class \code{classifiedOccupancyData} with the following
#' elements:
#' \describe{
#'  \item{\code{presenceOnly}}{A data frame containing the rows that have been
#'  classified as having data that only contains presence records with no
#'  information on sampling effort ("presence only data").}
#'  \item{\code{presenceAbsence}}{A data frame containing the rows that have
#'  been classified as having data that contains presences or absences
#'  ("presence/absence data"). An extra column is appended to the data frame
#'  with a name specified by \code{occurrenceOutColName}.}
#'  \item{\code{density}}{A data frame containing the rows that have been
#'  classified as having data that contains some form of density information
#'  ("density data").  An extra column is appended to the data frame with a name
#'  specified by \code{densityOutColName}.}
#' }
#' Each of the constituent data frames may also have extra columns appended to
#' them containing processed collection date/time information depending on the
#' specification given in the \code{timeOutColName} argument.
#'
#' @author Joseph D. Chipperfield, \email{joechip90@@googlemail.com}
#' @seealso \code{\link[base]{as.POSIXct}}
#' @export
classifyOccDataType <- function(occData, datasetIDCol = "datasetKey", occurrenceStatusCol = "occurrenceStatus", densityCol = c("individualCount", "organismQuantity"), timeCol = "eventDate", occurrenceOutColName = "occValues", densityOutColName = "densityValues", timeOutColName = paste("collectionTimestamp", c("start", "end"), sep = "_")) {
  # Values that can be used to represent an absence in the collection data
  absenceVals <- c("ABSENT", "ABSENCE", "0", "FALSE")
  # Sanity check the occurrence data
  inOccData <- occData
  if(!inherits(inOccData, "data.frame")) {
    inOccData <- tryCatch(as.data.frame(inOccData), error = function(err) {
      stop("invalid occurrence data structure: ", err)
    })
  }
  # Function to test whether the input column names are present in the target data
  hasCols <- function(inColName, inData) {
    sapply(X = inColName, FUN = function(curColName, inData) {
      !is.null(inData[[curColName]])
    }, inData = inData)
  }
  # Sanity check the dataset ID column
  inDatasetIDCol <- tryCatch(as.character(datasetIDCol), error = function(err) {
    stop("invalid entry for the dataset ID column: ", err)
  })
  datasetColPres <- hasCols(inDatasetIDCol, inOccData)
  if(any(!datasetColPres)) {
    warning("the following dataset ID column names were not  found in the occurrence dataset (and will therefore be ignored): ", paste(inDatasetIDCol[!datasetColPres], collapse = ", "))
    inDatasetIDCol <- inDatasetIDCol[datasetColPres]
  }
  # Sanity check the occurrence status column
  inOccurrenceStatusCol <- tryCatch(as.character(occurrenceStatusCol), error = function(err) {
    stop("invalid entry for occurrence status column: ", err)
  })
  occurrenceStatusColPres <- hasCols(inOccurrenceStatusCol, inOccData)
  if(any(!occurrenceStatusColPres)) {
    warning("the following occurrence status column names were not found in the occurrence dataset (and will therefore be ignored): ", paste(inOccurrenceStatusCol[!occurrenceStatusColPres], collapse = ", "))
    inOccurrenceStatusCol <- inOccurrenceStatusCol[occurrenceStatusColPres]
  }
  # Sanity check the collection date/time column
  inTimeCol <- tryCatch(as.character(timeCol), error = function(err) {
    stop("invalid entry for collection date/time column: ", err)
  })
  timeColPres <- hasCols(inTimeCol, inOccData)
  if(any(!timeColPres)) {
    warning("the following collection time column names were not found in the occurrence dataset (and will therefore be ignored): ", paste(inTimeCol[!timeColPres], collapse = ", "))
    inTimeCol <- inTimeCol[timeColPres]
  }
  # Sanity check the density column
  inDensityCol <- tryCatch(as.character(densityCol), error = function(err) {
    stop("invalid entry for the density column: ", err)
  })
  densityColPres <- hasCols(inDensityCol, inOccData)
  if(any(!densityColPres)) {
    warning("the following density specification column names were not found in the occurrence dataset (and will therefore be ignored): ", paste(inDensityCol[!densityColPres], collapse = ", "))
    inDensityCol <- inDensityCol[densityColPres]
  }
  # Sanity check the occurrence output column name
  inOccurrenceOutColName <- tryCatch(as.character(occurrenceOutColName), error = function(err) {
    stop("invalid entry for the density column output name: ", err)
  })
  if(length(inOccurrenceOutColName) == 0) {
    stop("invalid entry for the density column output name: input vector has zero length")
  } else if(length(inOccurrenceOutColName) > 1) {
    warning("density column output name has length greater than one: only the first element will be used")
    inOccurrenceOutColName <- inOccurrenceOutColName[1]
  }
  # Sanity check the density output column name
  inDensityOutColName <- tryCatch(as.character(densityOutColName), error = function(err) {
    stop("invalid entry for the density column output name: ", err)
  })
  if(length(inDensityOutColName) == 0) {
    stop("invalid entry for the density column output name: input vector has zero length")
  } else if(length(inDensityOutColName) > 1) {
    warning("density column output name has length greater than one: only the first element will be used")
    inDensityOutColName <- inDensityOutColName[1]
  }
  # Sanity check the collection time output column name
  inTimeOutColName <- character()
  if(length(inTimeCol) > 0) {
    inTimeOutColName <- tryCatch(as.character(timeOutColName), error = function(err) {
      stop("invalid entry for the collection date/time column output name: ", err)
    })
    if(length(inTimeOutColName) > 2) {
      warning("collection date/time column output name has length greater than two: only the first two elements will be used")
      inTimeOutColName <- inTimeOutColName[1:2]
    } else if(length(inTimeOutColName) == 1) {
      inTimeOutColName <- c(inTimeOutColName, NA)
    }
  }
  # Empty inputs need the same output schema without running row-wise apply()
  # and timestamp parsers, which do not handle zero-row matrices consistently.
  if(nrow(inOccData) == 0) {
    if(length(inTimeCol) > 0 && length(inTimeOutColName) > 0) {
      timeNames <- inTimeOutColName[!is.na(inTimeOutColName)]
      inOccData[timeNames] <- rep(list(character()), length(timeNames))
    }
    outClassList <- list(
      presenceOnly = inOccData[0, , drop = FALSE],
      presenceAbsence = inOccData[0, , drop = FALSE],
      density = inOccData[0, , drop = FALSE]
    )
    outClassList$presenceAbsence[[inOccurrenceOutColName]] <- logical()
    outClassList$density[[inDensityOutColName]] <- numeric()
    attr(outClassList, "datasetIDCol") <- inDatasetIDCol
    attr(outClassList, "occurrenceStatusCol") <- inOccurrenceStatusCol
    attr(outClassList, "densityCol") <- inDensityCol
    attr(outClassList, "outputColumns") <- stats::setNames(c(inOccurrenceOutColName, inDensityOutColName), c("occurrence", "density"))
    attr(outClassList, "timeCol") <- if(length(inTimeCol) > 0 && length(inTimeOutColName) > 0) inTimeOutColName else as.character(c(NA, NA))
    class(outClassList) <- c("classifiedOccupancyData", class(outClassList))
    return(outClassList)
  }
  # Initialise an output vector of data classification types
  dataType <- rep("presenceOnly", nrow(inOccData))
  # Combine the dataset ID columns to create a unique key. If no ID column is
  # available, treat the input as one dataset rather than silently ignoring all
  # occurrence-status and density information.
  if(length(inDatasetIDCol) > 0) {
    datasetComb <- apply(X = as.matrix(as.data.frame(inOccData)[, inDatasetIDCol, drop = FALSE]), FUN = paste, collapse = "\r", MARGIN = 1)
  } else {
    datasetComb <- rep("", nrow(inOccData))
  }
  occVal <- rep(NA, nrow(inOccData))
  statusOccVal <- rep(NA, nrow(inOccData))
  if(length(inOccurrenceStatusCol) > 0) {
    statusData <- as.data.frame(inOccData)[, inOccurrenceStatusCol, drop = FALSE]
    statusMatrix <- toupper(as.character(as.matrix(statusData)))
    dim(statusMatrix) <- dim(statusData)
    isAbsence <- !is.na(statusMatrix) & statusMatrix %in% absenceVals
    isPresence <- !is.na(statusMatrix) & !(statusMatrix %in% absenceVals)
    # An absence anywhere in a dataset makes the whole dataset presence/absence
    # data. Missing statuses are not treated as presences.
    rowHasAbsence <- apply(isAbsence, MARGIN = 1, FUN = any)
    hasAbsence <- unique(datasetComb[rowHasAbsence])
    presAbsElement <- datasetComb %in% hasAbsence
    dataType[presAbsElement] <- "presenceAbsence"
    statusOccVal <- apply(isPresence, MARGIN = 1, FUN = any)
    statusOccVal[rowSums(!is.na(statusMatrix)) == 0] <- NA
    occVal <- statusOccVal
    occVal[!presAbsElement] <- NA
  }
  densVal <- rep(NA_real_, nrow(inOccData))
  if(length(inDensityCol) > 0) {
    # Use the first available numeric density value for each record.
    densityData <- as.data.frame(inOccData)[, inDensityCol, drop = FALSE]
    densVal <- apply(densityData, MARGIN = 1, FUN = function(curRow) {
      inRow <- suppressWarnings(as.numeric(as.character(curRow)))
      inRow <- inRow[!is.na(inRow)]
      if(length(inRow) == 0) NA_real_ else inRow[1]
    })
    dataType[!is.na(densVal)] <- "density"
    # If a dataset only has 0 or 1 for the density values then the dataset is
    # probably presence/absence data. Missing density values do not prevent
    # classification of the other records in that dataset.
    for(curDataSet in unique(datasetComb[dataType == "density"])) {
      isCurDataSet <- datasetComb == curDataSet
      currentDensity <- densVal[isCurDataSet]
      knownDensity <- currentDensity[!is.na(currentDensity)]
      if(length(knownDensity) > 0 && all(knownDensity %in% 0:1)) {
        binaryRows <- isCurDataSet & !is.na(densVal)
        statusFallbackRows <- isCurDataSet & is.na(densVal) & !is.na(statusOccVal)
        occVal[binaryRows] <- as.logical(densVal[binaryRows])
        occVal[statusFallbackRows] <- statusOccVal[statusFallbackRows]
        densVal[isCurDataSet] <- NA
        dataType[isCurDataSet] <- "presenceAbsence"
      }
    }
  }
  if(any(dataType == "presenceAbsence")) {
    # Revisit all presence/absence datasets, including binary density-only data.
    for(curDataSet in unique(datasetComb[dataType == "presenceAbsence"])) {
      isCurDataSet <- datasetComb == curDataSet
      currentOcc <- occVal[isCurDataSet]
      # Do not make a presence-only or absence-only decision while any response
      # in the dataset is unknown.
      if(all(!is.na(currentOcc))) {
        if(all(currentOcc)) {
          occVal[isCurDataSet] <- NA
          dataType[isCurDataSet] <- "presenceOnly"
        } else if(all(!currentOcc)) {
          occVal[isCurDataSet] <- NA
          dataType[isCurDataSet] <- "unknown"
        }
      }
    }
  }
  # Add in the timestamp information if it has been asked for
  if(length(inTimeCol) > 0 && length(inTimeOutColName) > 0) {
    importisodatetime <- function(instrings, inTimeOutColName) {
      sapply(X = instrings, FUN = function(curstring, inTimeOutColName) {
        outvals <- stats::setNames(as.character(c(NA, NA)), c(inTimeOutColName[1], ifelse(is.na(inTimeOutColName[2]), "unused", inTimeOutColName[2])))
        if(!is.na(curstring)) {
          # Retrieve the formatted date/time strings
          formstrings <- sapply(X = strsplit(curstring, "/", fixed = TRUE)[[1]], FUN = function(curelement) {
            outval <- NA
            if(grepl("^T", curelement, perl = TRUE)) {
              outval <- iso8601::iso8601totime(curelement)
            } else if(grepl("T", curelement, perl = TRUE)) {
              outval <- iso8601::iso8601todatetime(curelement)
            } else {
              outval <- iso8601::iso8601todate(curelement)
            }
            as.character(outval)
          })
          formstrings <- formstrings[!is.na(formstrings)]
          if(length(formstrings) > 0) {
            # With one output column retain the end of the interval, as
            # documented; with two columns retain both endpoints.
            if(!is.na(inTimeOutColName[2])) {
              outvals[1] <- formstrings[1]
              outvals[2] <- formstrings[length(formstrings)]
            } else {
              outvals[1] <- formstrings[length(formstrings)]
            }
          }
        }
        outvals
      }, inTimeOutColName = inTimeOutColName)
    }
    timeColumns <- as.data.frame(t(apply(X = as.matrix(as.data.frame(inOccData)[, inTimeCol, drop = FALSE]), FUN = function(curRow, inTimeOutColName) {
      # Import the date time information from the relevant column
      curdatetimes <- importisodatetime(curRow, inTimeOutColName)
      successIndeces <- which(apply(X = curdatetimes, FUN = function(curvals) { !is.na(curvals[1]) }, MARGIN = 2))
      outVals <- stats::setNames(c(NA, NA), c(inTimeOutColName[1], ifelse(is.na(inTimeOutColName[2]), "unused", inTimeOutColName[2])))
      if(length(successIndeces) > 0) {
        outVals[1:2] <- curdatetimes[, successIndeces[1]]
      }
      outVals
    }, MARGIN = 1, inTimeOutColName = inTimeOutColName)))
    if(is.na(inTimeOutColName[2])) {
      timeColumns <- timeColumns[, 1, drop = FALSE]
    }
    inOccData <- cbind(inOccData, timeColumns)
  }
  # Split up the different data types into a list of data frames
  outClassList <- list(
    presenceOnly = inOccData[dataType == "presenceOnly", , drop = FALSE],
    presenceAbsence = inOccData[dataType == "presenceAbsence", , drop = FALSE],
    density = inOccData[dataType == "density", , drop = FALSE])
  outClassList$presenceAbsence[[inOccurrenceOutColName]] <- occVal[dataType == "presenceAbsence"]
  outClassList$density[[inDensityOutColName]] <- densVal[dataType == "density"]
  attr(outClassList, "datasetIDCol") <- inDatasetIDCol
  attr(outClassList, "occurrenceStatusCol") <- inOccurrenceStatusCol
  attr(outClassList, "densityCol") <- inDensityCol
  attr(outClassList, "outputColumns") <- stats::setNames(c(inOccurrenceOutColName, inDensityOutColName), c("occurrence", "density"))
  attr(outClassList, "timeCol") <- as.character(c(NA, NA))
  if(length(inTimeCol) > 0 && length(inTimeOutColName) > 0) {
    attr(outClassList, "timeCol") <- inTimeOutColName
  }
  class(outClassList) <- c("classifiedOccupancyData", class(outClassList))
  outClassList
}

### 1.2 ==== Append Covariate Information ====
#' @title Add Covariate Information to Occurrence Data
#'
#' @description Function to retrieve covariate information stored in geospatial
#' rasters and append them to a spatially-referenced data set of occurrence
#' records.
#'
#' @param occData An \code{sf} object containing georeferenced occurrence
#' points, or a \code{classifiedOccupancyData} object containing such points in
#' each of its data-type components.
#' @param covSpecList A \code{covariateSpecList} object (as created by
#' \code{\link{createCovariateSpecList}}).
#' @param timeCol A character scalar containing the column with collection
#' date/time information. If \code{NULL}, the \code{timeCol} attribute is used.
#' For dated covariate specifications, the most recent layer not later than each
#' occurrence is selected. Without temporal matching, the latest dated layer
#' (or the last supplied layer when dates are unavailable) is used.
#'
#' @return An \code{sf} or \code{classifiedOccupancyData} object (corresponding
#' to the type that \code{occData} is) with one or more columns appended for the
#' extracted covariate values.
#'
#' @author Joseph D. Chipperfield, \email{joechip90@@googlemail.com}
#' @seealso \code{\link[base]{as.POSIXct}} \code{\link{createCovariateSpecList}}
#' @export
appendCovariateInformation <- function(occData, covSpecList, timeCol = NULL) {
  # Sanity check the covariate specification list
  if(!inherits(covSpecList, "covariateSpecList")) {
    stop("invalid covariate specification list input")
  }
  inTimeCol <- timeCol
  if(is.null(inTimeCol)) {
    inTimeCol <- attr(occData, "timeCol")
  }
  if(!is.null(inTimeCol)) {
    inTimeCol <- tryCatch(as.character(inTimeCol), error = function(err) {
      stop("error encountered processing the time column argument: ", err)
    })
    if(length(inTimeCol) <= 0) {
      inTimeCol <- NULL
    } else if(length(inTimeCol) > 1) {
      inTimeCol <- inTimeCol[length(inTimeCol)]
    }
    if(is.na(inTimeCol)) {
      inTimeCol <- NULL
    }
  }
  # Sanity check the covariate specification list
  inCovSpecList <- covSpecList
  if(!inherits(inCovSpecList, "")) {
    stop("invalid covariate specification list input")
  }
  # Function that processes an sf object
  dataProcess <- function(occData, covSpecList, timeCol) {
    # Sanity check the occurrence data
    inOccData <- occData
    if(inherits(inoccData, "sf")) {
      inOccData <- tryCatch(sf::st_as_sf(inOccData), error = function(err) {
        stop("error encountered processing the occupancy data: ", err)
      })
    }
    timeVals <- NULL
    if(!is.null(timeCol)) {
      #
    }
    # Go through each of the covariate specification entries and retrieve
    # the relevant index to draw information for each occurrence record
    covTimeIndeces <- sapply(X = inCovSpecList, FUN = function(curCovSpec, inOccData, inTimeCol) {
      # Sanity check the relevant element of the covariate specification
      inCovSpec <- curCovSpec
      if(!inherits(inCovSpec, "list")) {
        inCovSpec <- as.list(inCovSpec)
      }
      outIndeces <- rep(length(inCovSpec), nrow(inOccData))
      #
    }, inOccData = inOccData, inTimeCol = inTimeCol)
  }
}