test_that("backbone validates core specifications", {
  occurrences <- data.frame(y = c(1, 2), x = c(0, 1))

  expect_error(
    ECoMAP_bruBackbone(y ~ x, occurrences, numCores = 0),
    "positive integers"
  )
  expect_error(
    ECoMAP_bruBackbone(y ~ x, occurrences, numCores = c(1, 2.5)),
    "positive integers"
  )
  expect_error(
    ECoMAP_bruBackbone(y ~ x, occurrences, numCores = "1:0"),
    "positive integers"
  )
})

test_that("backbone forwards named and prebuilt observation models", {
  skip_if_not_installed("inlabru")
  skip_if_not_installed("INLA")

  occurrences <- data.frame(y = c(1, 2, 3, 4), x = c(0, 1, 2, 3))
  noSolve <- list(bru_run = FALSE)

  output <- tempfile("ecomapr-backbone-")
  on.exit(unlink(output, recursive = TRUE), add = TRUE)
  namedFit <- ECoMAP_bruBackbone(
    components = y ~ x + Intercept(1), occData = occurrences,
    outloc = output, numCores = 1, options = noSolve
  )
  expect_s3_class(namedFit, "bru")
  expect_true(file.exists(file.path(output, "model.rds")))

  formulaFit <- ECoMAP_bruBackbone(
    components = ~x + Intercept(1), occData = occurrences,
    formula = y ~ x, family = "gaussian", options = noSolve
  )
  expect_s3_class(formulaFit, "bru")

  likelihood1 <- inlabru::bru_obs(
    formula = y ~ x, data = occurrences, family = "gaussian"
  )
  likelihood2 <- inlabru::bru_obs(
    formula = y ~ x, data = occurrences, family = "gaussian"
  )
  prebuiltFit <- ECoMAP_bruBackbone(
    components = ~x + Intercept(1), occData = occurrences,
    likelihood1, likelihood2, options = noSolve
  )
  expect_s3_class(prebuiltFit, "bru")

  covariates <- createCovariateSpecList(
    elevation = specifyCovariate("synthetic.tif", desc = "elevation", units = "m")
  )
  expect_error(
    ECoMAP_bruBackbone(
      components = ~x + Intercept(1), occData = occurrences,
      covarSpec = covariates, likelihood1, options = noSolve
    ),
    "cannot be combined with prebuilt observation models"
  )
})

test_that("runSDM rejects unsafe group directory names before deletion", {
  work <- tempfile("ecomapr-run-sdm-safety-")
  dir.create(work)
  on.exit(unlink(work, recursive = TRUE), add = TRUE)
  output <- file.path(work, "models")
  dir.create(output)
  sentinel <- file.path(work, "keep.txt")
  outputSentinel <- file.path(output, "keep.txt")
  writeLines("keep", sentinel)
  writeLines("keep", outputSentinel)

  for(unsafeGroup in c("", "..", "nested/group", "*", "?", "[")) {
    occurrences <- sf::st_as_sf(
      data.frame(x = 1, y = 1, group = unsafeGroup),
      coords = c("x", "y"), crs = "EPSG:4326"
    )
    expect_error(
      runSDM(
        function(occData, outLoc, numCores, ...) TRUE,
        occurrences, group = "group", outLoc = output, numCores = 1
      ),
      "invalid grouping value"
    )
    expect_true(file.exists(sentinel))
    expect_true(file.exists(outputSentinel))
    expect_true(dir.exists(output))
  }
})

test_that("ungrouped runSDM preserves existing output files", {
  oldPlan <- future::plan()
  on.exit(future::plan(oldPlan), add = TRUE)
  future::plan(future::sequential)
  work <- tempfile("ecomapr-ungrouped-output-")
  dir.create(work)
  on.exit(unlink(work, recursive = TRUE), add = TRUE)
  output <- file.path(work, "models")
  dir.create(output)
  sentinel <- file.path(output, "keep.txt")
  writeLines("keep", sentinel)
  occurrences <- sf::st_as_sf(
    data.frame(x = 1, y = 1), coords = c("x", "y"), crs = "EPSG:4326"
  )

  status <- runSDM(
    function(occData, outLoc, numCores, ...) TRUE,
    occurrences, group = NULL, outLoc = output, numCores = 1
  )
  expect_true(all(status))
  expect_true(file.exists(sentinel))
})

test_that("grouped runSDM creates first-time relative output directories", {
  oldPlan <- future::plan()
  on.exit(future::plan(oldPlan), add = TRUE)
  future::plan(future::sequential)
  work <- tempfile("ecomapr-relative-output-")
  dir.create(work)
  oldWd <- setwd(work)
  on.exit({
    setwd(oldWd)
    unlink(work, recursive = TRUE)
  }, add = TRUE)
  occurrences <- sf::st_as_sf(
    data.frame(x = 1, y = 1, group = "a"),
    coords = c("x", "y"), crs = "EPSG:4326"
  )

  status <- runSDM(
    function(occData, outLoc, numCores, ...) TRUE,
    occurrences, group = "group", outLoc = "models", numCores = 1
  )
  expect_true(all(status))
  expect_true(dir.exists(file.path(work, "models", "a")))
})
