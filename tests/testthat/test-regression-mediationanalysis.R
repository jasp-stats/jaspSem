context("Mediation analysis regression")

test_that("Mediation reports the lavaan estimation error (jasp-issues#4296)", {
  options <- jaspTools::analysisOptions("MediationAnalysis")
  options$predictors             <- "contcor1"
  options$mediators              <- "contcor2"
  options$outcomes               <- "contNormal"
  options$emulation              <- "lavaan"
  options$estimator              <- "ml"
  options$errorCalculationMethod <- "standard"
  options$naAction               <- "fiml"

  # the outcome is not in the data, so lavaan cannot estimate the model (whatever the lavaan version)
  dataset <- data.frame(contcor1 = c(0.5, -1.2, 0.3, 1.1, -0.4, 0.8, -0.9, 0.2),
                        contcor2 = c(0.1, -0.7, 0.9, 0.4, -1.3, 0.6, -0.2, 1.0))
  errors <- character()
  modelContainer <- list(setError = function(message) errors <<- c(errors, message))

  result <- jaspSem:::.medComputeResults(modelContainer, dataset, options, TRUE)

  expect_s3_class(result, "try-error")
  expect_length(errors, 1)
  expect_match(errors, "Estimation failed")
  expect_match(errors, "contNormal", fixed = TRUE)
})

test_that("Mediation reports two-stage estimation only when lavaan uses it", {
  options <- jaspTools::analysisOptions("MediationAnalysis")
  options$predictors             <- "contcor1"
  options$mediators              <- "contcor2"
  options$outcomes               <- "debMiss30"
  options$emulation              <- "lavaan"
  options$errorCalculationMethod <- "standard"
  options$ciLevel                <- 0.95

  checkFit <- function(estimator, naAction, twoStage) {
    options$estimator <- estimator
    options$naAction  <- naAction
    results <- jaspTools::runAnalysis("MediationAnalysis", "test.csv", options, makeTests = FALSE, view = FALSE)
    expect_identical(results[["status"]], "complete")
    estimates <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_parest"]]
    direct <- estimates[["collection"]][["modelContainer_parest_dir"]]

    # Before 0.7-2, lavaan rejected FIML for GLS, WLS and ULS instead of switching to two-stage estimation.
    if (twoStage && utils::packageVersion("lavaan") < "0.7-2") {
      expect_length(direct[["data"]], 0)
      message <- direct[["error"]][["errorMessage"]]
      expect_match(message, "^Estimation failed")
      expect_match(message, paste0("missing=.+ml.+is not allowed for estimator .", toupper(estimator)))
      return(invisible(NULL))
    }

    expect_equal(direct[["data"]][[1]][["est"]], -4.212345, tolerance = 1e-6)
    notes <- vapply(direct[["footnotes"]], `[[`, "", "text")
    expect_identical(any(grepl("two-stage estimation", notes, fixed = TRUE)), twoStage)
  }

  for (estimator in c("gls", "wls", "uls"))
    checkFit(estimator, "fiml", TRUE)
  checkFit("gls", "listwise", FALSE)
  checkFit("ml", "fiml", FALSE)
})
