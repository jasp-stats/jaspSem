context("MIMIC regression")

test_that("A binary MIMIC predictor matches explicit 0/1 coding (jasp-issues#4733)", {
  data <- read.csv(testthat::test_path("poldem_grouped.csv"))
  data$binary <- factor(data$x1 > median(data$x1), labels = c("low", "high"))
  data$dummy  <- as.numeric(data$x1 > median(data$x1))

  options <- jaspTools::analysisOptions("MIMIC")
  options$indicators       <- paste0("y", 1:6)
  options$indicators.types <- rep("scale", 6)

  fit <- function(predictor, type) {
    options$predictors       <- predictor
    options$predictors.types <- type
    set.seed(1)
    result <- jaspTools::runAnalysis("MIMIC", data, options, view = FALSE)
    model  <- result[["results"]][["modelContainer"]][["collection"]]
    fitTable <- model[["modelContainer_fittab"]]
    betas    <- model[["modelContainer_parest"]][["collection"]][["modelContainer_parest_bet"]]
    testthat::expect_null(fitTable[["error"]])
    c(chisq = fitTable[["data"]][[2]][["chisq"]], beta = betas[["data"]][[1]][["est"]])
  }

  reference <- fit("dummy", "scale")
  testthat::expect_true(length(reference) == 2L && all(is.finite(reference)))
  testthat::expect_equal(fit("binary", "nominal"), reference)
})
