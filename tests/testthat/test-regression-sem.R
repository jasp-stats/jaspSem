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

test_that("SEM separates total and hierarchical omega for each second-order score (jasp-issues#4777)", {
  # Two nine-item scales. Each has three subscales of three items with loadings .8.
  # The subscales load .75 on A and .5 on B. Match the population covariance exactly.
  scaleCov <- function(loading) {
    s <- matrix((.8 * loading)^2, 9, 9)
    subscale <- rep(1:3, each = 3)
    s[outer(subscale, subscale, "==")] <- .8^2
    diag(s) <- 1
    s
  }
  set.seed(4777)
  z <- qr.Q(qr(cbind(1, matrix(rnorm(300 * 19), 300))))[, -1] * sqrt(299)
  data <- as.data.frame(cbind(z[, 1:9] %*% chol(scaleCov(.75)), z[, 10:18] %*% chol(scaleCov(.5))))
  names(data) <- paste0("x", 1:18)
  model <- "a1 =~ x1 + x2 + x3
            a2 =~ x4 + x5 + x6
            a3 =~ x7 + x8 + x9
            A =~ a1 + a2 + a3
            b1 =~ x10 + x11 + x12
            b2 =~ x13 + x14 + x15
            b3 =~ x16 + x17 + x18
            B =~ b1 + b2 + b3"
  options <- jaspTools::analysisOptions("SEM")
  options$models <- list(list(name = "Model", syntax = list(modelOriginal = model, columns = names(data))))
  options$reliability <- TRUE

  results <- jaspTools::runAnalysis("SEM", data, options, view = FALSE)
  table <- results$results$modelContainer$collection$modelContainer_reliability
  expect_null(table$error)
  rows <- table$data
  names(rows) <- vapply(rows, function(row) row$factor, "")
  expect_setequal(names(rows), c("a1", "a2", "a3", "b1", "b2", "b3", "A", "B"))
  expect_equal(rows$a1$reliabilityOmega, 9 * .8^2 / (3 + 6 * .8^2), tolerance = 1e-5)
  for (factor in c("A", "B")) {
    loading <- if (factor == "A") .75 else .5
    variance <- sum(scaleCov(loading))
    expect_equal(rows[[factor]]$reliabilityOmega, 1 - 9 * (1 - .8^2) / variance, tolerance = 1e-5)
    expect_equal(rows[[factor]]$reliabilityOmegaH, (9 * .8 * loading)^2 / variance, tolerance = 1e-5)
  }

  # Item x1 also loads .3 on b1. B has a direct item x19 (loading .6), so
  # its unsupported composite must not suppress the estimates for A.
  s <- diag(19)
  s[1:9, 1:9] <- scaleCov(.75)
  s[10:18, 10:18] <- scaleCov(.5)
  s[1, 10:18] <- .3 * .8 * c(rep(1, 3), rep(.5^2, 6))
  s[10:18, 19] <- .8 * .5 * .6
  s[1, 19] <- .3 * .5 * .6
  s[lower.tri(s)] <- t(s)[lower.tri(s)]
  data <- as.data.frame(z %*% chol(s))
  names(data) <- paste0("x", 1:19)
  options$models[[1]]$syntax <- list(modelOriginal = paste(model, "b1 =~ x1", "B =~ x19", sep = "\n"),
                                     columns = names(data))
  results <- jaspTools::runAnalysis("SEM", data, options, view = FALSE)
  table <- results$results$modelContainer$collection$modelContainer_reliability
  expect_null(table$error)
  expect_true(any(vapply(table$footnotes, function(note) grepl("B", note$text), logical(1))))
  row <- Filter(function(row) row$factor == "A", table$data)[[1]]
  variance <- sum(scaleCov(.75))
  expect_equal(row$reliabilityOmega, 1 - (9 * (1 - .8^2) - .3^2) / variance, tolerance = 1e-5)
  expect_equal(row$reliabilityOmegaH, (9 * .8 * .75)^2 / variance, tolerance = 1e-5)
})

test_that("SEM matches omega by model, factor and group (jasp-issues#4777)", {
  data <- lavaan::HolzingerSwineford1939[c("school", paste0("x", 1:9))]
  data$school <- as.character(data$school)
  first <- "visual =~ x1 + x2 + x3
            textual =~ x4 + x5 + x6
            speed =~ x7 + x8 + x9"
  second <- paste(first, "ability =~ visual + textual + speed", sep = "\n")
  model <- function(name, syntax) {
    list(name = name, syntax = list(modelOriginal = syntax, columns = paste0("x", 1:9)))
  }
  options <- jaspTools::analysisOptions("SEM")
  options$models <- list(model("Correlated", first), model("Hierarchical", second))
  options$group <- "school"
  options$reliability <- TRUE

  results <- jaspTools::runAnalysis("SEM", data, options, view = FALSE)
  table <- results$results$modelContainer$collection$modelContainer_reliability
  expect_null(table$error)
  rows <- Filter(function(row) row$factor == "ability", table$data)
  expect_length(rows, 2L)
  # Reference from the common covariance of the nine items, using all three
  # first-order factors for total omega and only ability for hierarchical omega.
  for (row in rows) {
    expect_null(row$reliabilityOmegaH_1)
    expect_equal(row$reliabilityOmega_1, "")
    expected <- switch(row$group, Pasteur = c(.8361992, .5624036), "Grant-White" = c(.8686164, .6213155))
    expect_equal(c(row$reliabilityOmega_2, row$reliabilityOmegaH_2), expected, tolerance = 1e-5)
  }
})
