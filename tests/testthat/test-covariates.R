test_that("numeric raster windows limit reads", {
  filename <- tempfile(fileext = ".tif")
  on.exit(unlink(filename), add = TRUE)
  raster <- terra::rast(
    nrows = 4, ncols = 4, nlyrs = 1,
    xmin = 0, xmax = 4, ymin = 0, ymax = 4,
    crs = "EPSG:4326"
  )
  terra::values(raster) <- 1:16
  terra::writeRaster(raster, filename)

  windowed <- getCovariateLayer(filename, win = c(0, 2, 2, 4))
  expect_equal(c(terra::nrow(windowed), terra::ncol(windowed)), c(2, 2))
  expect_equal(c(terra::xmin(windowed), terra::xmax(windowed)), c(0, 2))
  expect_equal(c(terra::ymin(windowed), terra::ymax(windowed)), c(2, 4))
})

test_that("a single specification can be aligned as a list", {
  filename <- tempfile(fileext = ".tif")
  output <- tempfile(fileext = ".tif")
  on.exit(unlink(c(filename, output)), add = TRUE)
  raster <- terra::rast(
    nrows = 2, ncols = 2, nlyrs = 1,
    xmin = 0, xmax = 2, ymin = 0, ymax = 2,
    crs = "EPSG:4326"
  )
  terra::values(raster) <- 1:4
  terra::writeRaster(raster, filename)

  spec <- specifyCovariate(filename, desc = "elevation", units = "m")
  aligned <- align(
    createCovariateSpecList(elevation = spec),
    forceAlign = TRUE, filename = output
  )
  expect_s3_class(aligned, "covariateSpecList")
  expect_length(aligned, 1)
  alignedRaster <- eval(aligned[[1]][[1]], envir = asNamespace("ECoMAPr"))
  expect_s4_class(alignedRaster, "SpatRaster")
  expect_equal(terra::nlyr(alignedRaster), 1)
})

test_that("nominal metadata recycles category colours", {
  metadata <- nominalCovMetadata(
    desc = "land cover", catdesc = c("forest", "water"),
    catval = c(1, 2), catcol = c("green", "blue")
  )
  expect_equal(nrow(metadata$catinfo), 2)
  expect_equal(metadata$catinfo$col.desc, c("forest", "water"))
  expect_equal(metadata$catinfo$col.col, c("green", "blue"))
})
