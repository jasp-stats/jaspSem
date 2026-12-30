context("SEM regression")

test_that("A covariance matrix whose rows do not line up with its columns gives an error", {
  options <- jaspTools::analysisOptions("SEM")
  options$dataType        <- "varianceCovariance"
  options$sampleSize      <- 75
  options$samplingWeights <- ""
  options$models <- list(list(name = "Model1", syntax = list(modelOriginal = "F =~ y1 + y2 + y3",
                                                             columns = c("y1", "y2", "y3"))))

  # jaspTools sorts the columns by name, so rows in file order (y before x) do not match them
  data <- as.data.frame(cov(read.csv(testthat::test_path("poldem_grouped.csv"))))
  results <- jaspTools::runAnalysis("SEM", data, options, makeTests = FALSE, view = FALSE)

  testthat::expect_identical(results[["status"]], "validationError")
  testthat::expect_match(results[["results"]][["errorMessage"]], "not a symmetric covariance matrix")
})

test_that("A covariance matrix ignores a column with variable names", {
  options <- jaspTools::analysisOptions("SEM")
  options$dataType        <- "varianceCovariance"
  options$sampleSize      <- 75
  options$samplingWeights <- ""
  options$models <- list(list(name = "Model1", syntax = list(modelOriginal = "F =~ x1 + x3 + y1",
                                                             columns = c("x1", "x3", "y1"))))

  data <- as.data.frame(cov(read.csv(testthat::test_path("poldem_grouped.csv"))))
  columnOrder <- order(names(data), method = "radix")
  data <- data[columnOrder, columnOrder]
  data <- cbind(variable = names(data), data)

  results <- jaspTools::runAnalysis("SEM", data, options, makeTests = FALSE, view = FALSE)
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_fittab"]][["data"]]

  # AIC of lavaan::sem() on the matching rows and columns
  testthat::expect_equal(table[[1]][["AIC"]], 707.5701483)
})

test_that("A covariance matrix with an extra column gives an error", {
  options <- jaspTools::analysisOptions("SEM")
  options$dataType        <- "varianceCovariance"
  options$sampleSize      <- 75
  options$samplingWeights <- ""
  options$models <- list(list(name = "Model1", syntax = list(modelOriginal = "F =~ x1 + x3 + y1",
                                                             columns = c("x1", "x3", "y1"))))

  data <- as.data.frame(cov(read.csv(testthat::test_path("poldem_grouped.csv"))))
  columnOrder <- order(names(data), method = "radix")
  data <- data[columnOrder, columnOrder]
  # an id column in front of the matrix shifts every row by one
  data <- cbind(a = seq_len(nrow(data)), data)

  results <- jaspTools::runAnalysis("SEM", data, options, makeTests = FALSE, view = FALSE)

  testthat::expect_identical(results[["status"]], "validationError")
  testthat::expect_match(results[["results"]][["errorMessage"]], "not a symmetric covariance matrix")
})

test_that("WLSMV bootstraps the indirect effect through a binary ordinal mediator (jasp-issues#4001)", {
  set.seed(12)
  x <- rnorm(300)
  m <- ordered(as.integer(0.35 * x + rnorm(300) > 0))
  data <- data.frame(x, m, y = 0.35 * as.numeric(m) + rnorm(300))

  # The headless importer guesses nominal for two levels. Mirror setting m to ordinal in Desktop.
  readData <- jaspSem:::.semReadData
  testthat::local_mocked_bindings(.semReadData = function(dataset, options) {
    dataset <- readData(dataset, options)
    mediator <- jaspBase::decodeColNames(names(dataset)) == "m"
    dataset[mediator] <- lapply(dataset[mediator], ordered)
    dataset
  }, .package = "jaspSem")

  options <- jaspTools::analysisOptions("SEM")
  options$models <- list(list(name = "Model 1", syntax = list(
    modelOriginal = "m ~ x\ny ~ m + x", columns = names(data))))
  options$estimator <- "wlsmv"
  options$errorCalculationMethod <- "bootstrap"
  options$exogenousCovariateConditional <- FALSE
  options$bootstrapSamples <- 20L
  options$bootstrapCiType <- "percentile"
  options$userGaveSeed <- TRUE
  options$bootSeed <- 1L
  options$naAction <- "listwise"
  options$group <- options$samplingWeights <- ""

  results <- suppressWarnings(jaspTools::runAnalysis("SEM", data, options, view = FALSE))
  expect_identical(results$status, "complete")
  tables <- results$results$modelContainer$collection
  expect_null(tables$modelContainer_fittab$error)
  indirect <- tables$modelContainer_params$collection$modelContainer_params_indeff$data[[1]]
  expect_equal(indirect$path, "x \u2192 m \u2192 y")
  fit <- Filter(function(state) inherits(state[[1]], "lavaan"), results$state$other)[[1]][[1]]
  expect_equal(fit@Options$estimator.orig, "WLSMV")
  expect_length(lavaan::lavNames(fit, "ov.ord"), 1L)
  draws <- lavaan::lavInspect(fit, "boot")
  # The first two regressions are x -> m and m -> y.
  expect_equal(indirect$se, stats::sd(draws[, 1] * draws[, 2]))
  expect_lt(indirect$ci.lower, indirect$ci.upper)

  # The seed in the form must determine the resamples independently of R's ambient RNG.
  set.seed(110)
  repeated <- suppressWarnings(jaspTools::runAnalysis("SEM", data, options, view = FALSE))
  refit <- Filter(function(state) inherits(state[[1]], "lavaan"), repeated$state$other)[[1]][[1]]
  expect_identical(lavaan::lavInspect(refit, "boot"), draws)

  options$bootstrapSamples <- 1L
  results <- suppressWarnings(jaspTools::runAnalysis("SEM", data, options, view = FALSE))
  error <- results$results$modelContainer$collection$modelContainer_fittab$error
  expect_match(error$errorMessage, "at least two", ignore.case = TRUE)

  data$x[1] <- NA
  options$naAction <- "fiml"
  results <- jaspTools::runAnalysis("SEM", data, options, view = FALSE)
  error <- results$results$modelContainer$collection$modelContainer_fittab$error
  expect_match(error$errorMessage, "Listwise deletion")
})

test_that("Unstable bias correction preserves bootstrap estimates and SEs (jasp-issues#4001)", {
  set.seed(42)
  data <- data.frame(x = rnorm(200), m = rnorm(200), y = rnorm(200))
  options <- jaspTools::analysisOptions("SEM")
  options$models <- list(list(name = "Model 1", syntax = list(
    modelOriginal = "m ~ a*x\ny ~ b*m + x\nindirect := a*b", columns = names(data))))
  options$group <- options$samplingWeights <- ""
  options$errorCalculationMethod <- "bootstrap"
  options$bootstrapSamples <- 2L
  options$bootstrapCiType <- "percentileBiasCorrected"
  options$userGaveSeed <- TRUE
  options$bootSeed <- 1L

  results <- suppressWarnings(jaspTools::runAnalysis("SEM", data, options, view = FALSE))
  expect_identical(results$status, "complete")
  params <- results$results$modelContainer$collection$modelContainer_params$collection
  defined <- params$modelContainer_params_def
  fit <- Filter(function(state) inherits(state[[1]], "lavaan"), results$state$other)[[1]][[1]]
  draws <- lavaan::lavInspect(fit, "boot")
  expect_equal(defined$data[[1]]$se, stats::sd(draws[, "a"] * draws[, "b"]))
  expect_true(is.finite(defined$data[[1]]$est))
  # Some lavaan versions can return intervals even at an extreme bootstrap quantile.
  if (!is.numeric(defined$data[[1]]$ci.lower))
    expect_match(defined$footnotes[[1]]$text, "Bias-corrected confidence intervals")
})
