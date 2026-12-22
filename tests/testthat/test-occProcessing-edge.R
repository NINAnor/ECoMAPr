test_that("empty occurrence inputs retain the classified schema", {
  occurrences <- data.frame(
    datasetKey = character(), occurrenceStatus = character(),
    individualCount = numeric(), organismQuantity = numeric(),
    eventDate = character()
  )
  classified <- suppressWarnings(classifyOccDataType(occurrences))
  expect_s3_class(classified, "classifiedOccupancyData")
  expect_equal(unname(vapply(classified, nrow, integer(1))), c(0L, 0L, 0L))
  expect_true(all(c(
    "collectionTimestamp_start", "collectionTimestamp_end", "occValues", "densityValues"
  ) %in% unlist(lapply(classified, names))))
})

test_that("empty and classified sf inputs can be augmented", {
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
    data.frame(x = 1, y = 1), coords = c("x", "y"), crs = "EPSG:4326"
  )
  specifications <- createCovariateSpecList(
    elevation = specifyCovariate(filename, desc = "elevation", units = "m")
  )

  empty <- appendCovariateInformation(points[0, ], specifications)
  expect_s3_class(empty, "sf")
  expect_equal(nrow(empty), 0)
  expect_true("elevation" %in% names(empty))

  classified <- structure(
    list(presenceOnly = points, presenceAbsence = points[0, ], density = points),
    class = c("classifiedOccupancyData", "list")
  )
  augmented <- appendCovariateInformation(classified, specifications)
  expect_s3_class(augmented, "classifiedOccupancyData")
  expect_equal(augmented$presenceOnly$elevation, 4)
  expect_equal(nrow(augmented$presenceAbsence), 0)
  expect_true("elevation" %in% names(augmented$presenceAbsence))
})

test_that("multi-layer rasters produce one covariate column per layer", {
  filename <- tempfile(fileext = ".tif")
  on.exit(unlink(filename), add = TRUE)
  raster <- terra::rast(
    nrows = 2, ncols = 2, nlyrs = 2,
    xmin = 0, xmax = 2, ymin = 0, ymax = 2,
    crs = "EPSG:4326", names = c("a", "b")
  )
  terra::values(raster) <- 1:8
  terra::writeRaster(raster, filename)
  points <- sf::st_as_sf(
    data.frame(x = 1, y = 1), coords = c("x", "y"), crs = "EPSG:4326"
  )
  layerCall <- call("getCovariateLayer", x = filename, lyrs = 1:2)
  specification <- structure(
    list(layerCall), class = c("covariateSpec", "list")
  )
  augmented <- appendCovariateInformation(
    points, createCovariateSpecList(multi = specification)
  )
  expect_equal(augmented$multi_a, 4)
  expect_equal(augmented$multi_b, 8)
})

test_that("occurrence coordinates are transformed to the raster CRS", {
  sourceFile <- tempfile(fileext = ".tif")
  projectedFile <- tempfile(fileext = ".tif")
  on.exit(unlink(c(sourceFile, projectedFile)), add = TRUE)
  raster <- terra::rast(
    nrows = 2, ncols = 2, nlyrs = 1,
    xmin = 0, xmax = 2, ymin = 0, ymax = 2,
    crs = "EPSG:4326", names = "elevation"
  )
  terra::values(raster) <- 1:4
  terra::writeRaster(raster, sourceFile)
  projected <- terra::project(raster, "EPSG:3857")
  terra::writeRaster(projected, projectedFile)
  points <- sf::st_as_sf(
    data.frame(x = 1, y = 1), coords = c("x", "y"), crs = "EPSG:4326"
  )
  specifications <- createCovariateSpecList(
    elevation = specifyCovariate(projectedFile, desc = "elevation", units = "m")
  )
  augmented <- appendCovariateInformation(points, specifications)
  expect_equal(augmented$elevation, terra::extract(projected, matrix(c(111319.49, 111325.14), ncol = 2))[[1]])
})
