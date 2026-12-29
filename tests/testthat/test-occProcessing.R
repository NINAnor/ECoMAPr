test_that("occurrence data are classified into modelling types", {
  occurrences <- data.frame(
    datasetKey = c("a", "a", "b", "b", "c"),
    occurrenceStatus = c("PRESENT", "ABSENT", "PRESENT", "PRESENT", NA),
    individualCount = c(NA, NA, NA, NA, 2),
    organismQuantity = NA_real_,
    eventDate = c("2020-01-01", "2020-01-02", "2020-01-03", "2020-01-04", "2020-01-05")
  )
  classified <- classifyOccDataType(occurrences)
  expect_s3_class(classified, "classifiedOccupancyData")
  expect_equal(nrow(classified$presenceOnly), 2)
  expect_equal(nrow(classified$presenceAbsence), 2)
  expect_equal(nrow(classified$density), 1)
  expect_equal(classified$presenceAbsence$occValues, c(TRUE, FALSE))
  expect_equal(classified$density$densityValues, 2)
})

test_that("missing optional occurrence columns do not cause errors", {
  classified <- suppressWarnings(classifyOccDataType(
    data.frame(occurrenceStatus = "PRESENT"), timeCol = NULL
  ))
  expect_s3_class(classified, "classifiedOccupancyData")
  expect_equal(nrow(classified$presenceOnly), 1)
  expect_equal(length(attr(classified, "datasetIDCol")), 0)
})

test_that("covariate values are extracted at occurrence points", {
  filename <- tempfile(fileext = ".tif")
  on.exit(unlink(filename), add = TRUE)
  raster <- terra::rast(
    nrows = 2, ncols = 2, nlyrs = 1,
    xmin = 0, xmax = 2, ymin = 0, ymax = 2,
    crs = "EPSG:4326", names = "elevation"
  )
  terra::values(raster) <- 1:4
  terra::writeRaster(raster, filename)
  points <- sf::st_as_sf(
    data.frame(x = c(1, 1), y = c(1, 1)),
    coords = c("x", "y"), crs = "EPSG:4326"
  )
  specifications <- createCovariateSpecList(
    elevation = specifyCovariate(filename, desc = "elevation", units = "m")
  )
  augmented <- appendCovariateInformation(points, specifications)
  expect_s3_class(augmented, "sf")
  expect_equal(augmented$elevation, c(4, 4))
})

test_that("dated covariate layers are selected by occurrence time", {
  filenames <- c(tempfile(fileext = ".tif"), tempfile(fileext = ".tif"))
  on.exit(unlink(filenames), add = TRUE)
  for(index in seq_along(filenames)) {
    raster <- terra::rast(
      nrows = 2, ncols = 2, nlyrs = 1,
      xmin = 0, xmax = 2, ymin = 0, ymax = 2,
      crs = "EPSG:4326", names = "elevation"
    )
    terra::values(raster) <- (index - 1) * 10 + 1:4
    terra::writeRaster(raster, filenames[index])
  }
  specification <- specifyCovariate(
    filenames, lyrDate = c("2020-01-01", "2021-01-01"),
    desc = "elevation", units = "m"
  )
  points <- sf::st_as_sf(
    data.frame(x = 1, y = 1, date = c("not-a-date", "2020-06-01", "2022-01-01")),
    coords = c("x", "y"), crs = "EPSG:4326"
  )
  augmented <- appendCovariateInformation(
    points, createCovariateSpecList(elevation = specification), timeCol = "date"
  )
  # Invalid or missing dates use the latest layer; valid historical dates must
  # still select the earlier layer rather than being masked by one bad value.
  expect_equal(augmented$elevation, c(14, 4, 14))
})

test_that("classification does not require a dataset ID column", {
  occurrences <- data.frame(
    occurrenceStatus = c("PRESENT", "ABSENT"),
    individualCount = NA_real_, organismQuantity = NA_real_,
    eventDate = c("2020-01-01", "2020-01-02")
  )
  classified <- suppressWarnings(classifyOccDataType(occurrences))
  expect_equal(nrow(classified$presenceAbsence), 2)
  expect_equal(classified$presenceAbsence$occValues, c(TRUE, FALSE))
  expect_equal(nrow(classified$presenceOnly), 0)

  densityOnly <- data.frame(
    individualCount = c(2, 3), organismQuantity = NA_real_
  )
  densityClassified <- suppressWarnings(classifyOccDataType(
    densityOnly, timeCol = NULL
  ))
  expect_equal(nrow(densityClassified$density), 2)
  expect_equal(densityClassified$density$densityValues, c(2, 3))
})

test_that("binary density-only datasets are revisited", {
  occurrences <- data.frame(
    individualCount = c(0, 1), organismQuantity = NA_real_
  )
  classified <- suppressWarnings(classifyOccDataType(
    occurrences, timeCol = NULL
  ))
  expect_equal(nrow(classified$presenceAbsence), 2)
  expect_equal(classified$presenceAbsence$occValues, c(FALSE, TRUE))
  expect_equal(nrow(classified$density), 0)
})

test_that("missing occurrence statuses remain missing", {
  occurrences <- data.frame(
    datasetKey = "a",
    occurrenceStatus = c("PRESENT", NA, "ABSENT"),
    individualCount = NA_real_, organismQuantity = NA_real_
  )
  classified <- suppressWarnings(classifyOccDataType(occurrences, timeCol = NULL))
  expect_equal(nrow(classified$presenceAbsence), 3)
  expect_equal(classified$presenceAbsence$occValues, c(TRUE, NA, FALSE))
})

test_that("dated layers are selected by date rather than input order", {
  filenames <- c(tempfile(fileext = ".tif"), tempfile(fileext = ".tif"))
  on.exit(unlink(filenames), add = TRUE)
  for(index in seq_along(filenames)) {
    raster <- terra::rast(
      nrows = 2, ncols = 2, nlyrs = 1,
      xmin = 0, xmax = 2, ymin = 0, ymax = 2,
      crs = "EPSG:4326", names = "elevation"
    )
    terra::values(raster) <- (index - 1) * 10 + 1:4
    terra::writeRaster(raster, filenames[index])
  }
  # The first file is newer than the second, despite being supplied first.
  specification <- specifyCovariate(
    filenames, lyrDate = c("2021-01-01", "2020-01-01"),
    desc = "elevation", units = "m"
  )
  points <- sf::st_as_sf(
    data.frame(x = 1, y = 1, date = c("2020-06-01", "2022-01-01")),
    coords = c("x", "y"), crs = "EPSG:4326"
  )
  augmented <- appendCovariateInformation(
    points, createCovariateSpecList(elevation = specification), timeCol = "date"
  )
  expect_equal(augmented$elevation, c(14, 4))
})

test_that("single timestamp outputs and pre-first-layer dates are handled", {
  filenames <- c(tempfile(fileext = ".tif"), tempfile(fileext = ".tif"))
  on.exit(unlink(filenames), add = TRUE)
  for(index in seq_along(filenames)) {
    raster <- terra::rast(
      nrows = 2, ncols = 2, nlyrs = 1,
      xmin = 0, xmax = 2, ymin = 0, ymax = 2,
      crs = "EPSG:4326", names = "elevation"
    )
    terra::values(raster) <- (index - 1) * 10 + 1:4
    terra::writeRaster(raster, filenames[index])
  }
  specification <- specifyCovariate(
    filenames, lyrDate = c("2020-01-01", "2021-01-01"),
    desc = "elevation", units = "m"
  )
  occurrences <- data.frame(
    datasetKey = "synthetic",
    occurrenceStatus = c("PRESENT", "ABSENT", "PRESENT"),
    x = 1, y = 1,
    individualCount = NA_real_, organismQuantity = NA_real_,
    eventDate = c("2020-06-01", "2022-01-01", "2019-01-01")
  )
  points <- sf::st_as_sf(occurrences, coords = c("x", "y"), crs = "EPSG:4326")
  classified <- classifyOccDataType(points, timeOutColName = "collectionTimestamp")
  augmented <- appendCovariateInformation(
    classified, createCovariateSpecList(elevation = specification)
  )
  expect_equal(augmented$presenceAbsence$elevation, c(4, 14, NA))

  singleLayer <- specifyCovariate(
    filenames[1], lyrDate = "2020-01-01", desc = "elevation", units = "m"
  )
  singleLayerAugmented <- appendCovariateInformation(
    points[3, ], createCovariateSpecList(elevation = singleLayer),
    timeCol = "eventDate"
  )
  expect_true(is.na(singleLayerAugmented$elevation))
})

test_that("binary densities retain known occurrence statuses", {
  occurrences <- data.frame(
    datasetKey = "a",
    occurrenceStatus = c("PRESENT", "PRESENT"),
    individualCount = c(0, NA), organismQuantity = NA_real_
  )
  classified <- suppressWarnings(classifyOccDataType(
    occurrences, timeCol = NULL
  ))
  expect_equal(nrow(classified$presenceAbsence), 2)
  expect_equal(classified$presenceAbsence$occValues, c(FALSE, TRUE))

  allPresent <- occurrences
  allPresent$individualCount <- c(1, NA)
  classifiedAllPresent <- suppressWarnings(classifyOccDataType(
    allPresent, timeCol = NULL
  ))
  expect_equal(nrow(classifiedAllPresent$presenceOnly), 2)
  expect_equal(nrow(classifiedAllPresent$presenceAbsence), 0)
})

test_that("single timestamp output retains the interval end", {
  occurrences <- data.frame(
    datasetKey = "a", occurrenceStatus = "PRESENT",
    individualCount = NA_real_, organismQuantity = NA_real_,
    eventDate = "2020-01-01/2020-01-31"
  )
  single <- classifyOccDataType(
    occurrences, timeOutColName = "collectionTimestamp"
  )
  expect_equal(single$presenceOnly$collectionTimestamp, "2020-01-31")

  paired <- classifyOccDataType(
    occurrences, timeOutColName = c("start", "end")
  )
  expect_equal(paired$presenceOnly$start, "2020-01-01")
  expect_equal(paired$presenceOnly$end, "2020-01-31")
})
