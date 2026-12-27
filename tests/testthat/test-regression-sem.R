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
