context("Mediation Analysis")

test_that("Simple mediation analysis works", {
  options <- jaspTools::analysisOptions("MediationAnalysis")
  options$predictors             <- "contcor1"
  options$mediators              <- "contcor2"
  options$outcomes               <- "contNormal"
  options$emulation              <- "lavaan"
  options$estimator              <- "ml"
  options$errorCalculationMethod <- "standard"
  options$ciLevel                <- 0.95
  options$naAction               <- "fiml"
  results <- jaspTools::runAnalysis("MediationAnalysis", "test.csv", options)

  dir_tab <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_parest"]][["collection"]][["modelContainer_parest_dir"]][["data"]]
  ind_tab <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_parest"]][["collection"]][["modelContainer_parest_ind"]][["data"]]
  tot_tab <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_parest"]][["collection"]][["modelContainer_parest_tot"]][["data"]]
  path_tab <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_parest"]][["collection"]][["modelContainer_parest_path"]][["data"]]

  expect_equal_tables(dir_tab, list(
    -0.00931725107194831, 0.524832903921214, 0.257757826424633, "contcor1",
    "<unicode><unicode><unicode>", 0.0585458735974023, "contNormal",
    0.136265298547951, 1.89158816787041
  ))

  expect_equal_tables(ind_tab, list(
    -0.265930503999881, 0.0873033053757795, -0.0893135993120506, "contcor2",
    "<unicode><unicode><unicode>", "<unicode><unicode><unicode>",
    0.321618995211592, 0.0901123214921099, "contcor1", "contNormal",
    -0.991136371066311
  ))
  expect_equal_tables(tot_tab, list(
    -0.0338982391107447, 0.37078669333591, 0.168444227112582, "contcor1",
    "<unicode><unicode><unicode>", 0.10276101683937, "contNormal",
    0.103237849174464, 1.63161309984214
  ))
  expect_equal_tables(path_tab, list(
    -0.406100650114518, 0.132139773510376, -0.136980438302071, "contcor2",
    "<unicode><unicode><unicode>", 0.318469030743472, "contNormal", 0.137308753597124,
    -0.997608926696571, -0.00931723177310873, 0.524832919891481,
    0.257757844059186, "contcor1", "<unicode><unicode><unicode>", 0.0585458547695155,
    "contNormal", 0.136265297698809, 1.89158830907129, 0.505381961413432,
    0.798652473013195, 0.652017217213314, "contcor1", "<unicode><unicode><unicode>",
    0, "contcor2", 0.0748152807686884, 8.71502733818777
  ))
})

test_that("Categorical confounders work", {
  options <- jaspTools::analysisOptions("MediationAnalysis")
  options$predictors     <- "contcor1"
  options$mediators      <- "contcor2"
  options$outcomes       <- "contNormal"
  options$confounds      <- c("facGender", "facExperim")
  options$emulation      <- "lavaan"
  options$estimator      <- "ml"
  options$errorCalculationMethod <- "standard"
  options$ciLevel                <- 0.95
  options$naAction       <- "fiml"
  results <- jaspTools::runAnalysis("MediationAnalysis","test.csv", options)

  ind_tab <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_parest"]][["collection"]][["modelContainer_parest_ind"]]

  jaspTools::expect_snapshot_table(ind_tab, "categorical-confounders-work")
})

test_that("Multiple mediation with missing values works", {
  options <- jaspTools::analysisOptions("MediationAnalysis")
  options$predictors     <- c("contcor1", "contOutlier")
  options$mediators      <- c("contcor2", "debMiss1")
  options$outcomes       <- c("contNormal", "debMiss30")
  options$emulation      <- "lavaan"
  options$estimator      <- "ml"
  options$errorCalculationMethod <- "standard"
  options$ciLevel                <- 0.95
  options$naAction       <- "fiml"
  results <- jaspTools::runAnalysis("MediationAnalysis","test.csv", options)

  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_parest"]][["collection"]][["modelContainer_parest_dir"]]
  dir_tab <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "multiple-mediation-with-missing-values-works-parest-dir")

  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_parest"]][["collection"]][["modelContainer_parest_ind"]]
  ind_tab <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "multiple-mediation-with-missing-values-works-parest-ind")

  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_parest"]][["collection"]][["modelContainer_parest_tot"]]
  tot_tab <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "multiple-mediation-with-missing-values-works-parest-tot")

  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_parest"]][["collection"]][["modelContainer_parest_tti"]]
  tti_tab <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "multiple-mediation-with-missing-values-works-parest-tti")
  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_parest"]][["collection"]][["modelContainer_parest_path"]]
  path_tab <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "multiple-mediation-with-missing-values-works-parest-path")
})


# bootstrapped mediation analysis works
options                  <- jaspTools::analysisOptions("MediationAnalysis")
options$predictors       <- "contcor1"
options$mediators        <- "contcor2"
options$outcomes         <- "contNormal"
options$emulation        <- "lavaan"
options$estimator        <- "ml"
options$errorCalculationMethod   <- "bootstrap"
options$ciLevel                <- 0.95
options$bootstrapSamples <- 200
options$bootstrapCiType  <- "percentileBiasCorrected"
options$naAction         <- "fiml"

results <- withSemBootstrapSeed(1, jaspTools::runAnalysis("MediationAnalysis", "test.csv", options, makeTests = F))

test_that("Direct effects table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_parest"]][["collection"]][["modelContainer_parest_dir"]]
  jaspTools::expect_snapshot_table(table, "direct-effects")
})

test_that("Indirect effects table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_parest"]][["collection"]][["modelContainer_parest_ind"]]
  # The BCa upper endpoint differs by 1.55e-9 between Windows and Ubuntu.
  jaspTools::expect_snapshot_table(table, "indirect-effects", columns = list(ci.upper = list(rtol = 2.5e-8)))
})

test_that("Path coefficients table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_parest"]][["collection"]][["modelContainer_parest_path"]]
  jaspTools::expect_snapshot_table(table, "path-coefficients")
})

test_that("Total effects table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_parest"]][["collection"]][["modelContainer_parest_tot"]]
  jaspTools::expect_snapshot_table(table, "total-effects")
})


# bootstrapped mediation analysis works with standardized CI
options                  <- jaspTools::analysisOptions("MediationAnalysis")
options$predictors       <- "contcor1"
options$mediators        <- "contcor2"
options$outcomes         <- "contNormal"
options$standardizedEstimate <- TRUE
options$standardizedEstimateType <- "all"
options$emulation        <- "lavaan"
options$estimator        <- "ml"
options$errorCalculationMethod   <- "bootstrap"
options$bootstrapSamples <- 200
options$bootstrapCiType  <- "percentile"
options$ciLevel                <- 0.95
options$naAction         <- "fiml"

results <- withSemBootstrapSeed(1, jaspTools::runAnalysis("MediationAnalysis", "test.csv", options, makeTests = F))

test_that("Direct effects table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_parest"]][["collection"]][["modelContainer_parest_dir"]]
  jaspTools::expect_snapshot_table(table, "direct-effects-2")
})

test_that("Indirect effects table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_parest"]][["collection"]][["modelContainer_parest_ind"]]
  jaspTools::expect_snapshot_table(table, "indirect-effects-2")
})

test_that("Path coefficients table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_parest"]][["collection"]][["modelContainer_parest_path"]]
  jaspTools::expect_snapshot_table(table, "path-coefficients-2")
})

test_that("Total effects table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_parest"]][["collection"]][["modelContainer_parest_tot"]]
  jaspTools::expect_snapshot_table(table, "total-effects-2", columns = list(ci.lower = list(rtol = 2e-8)))
})


test_that("R-squared is unaffected by bootstrapped standardized estimates", {
  options <- jaspTools::analysisOptions("MediationAnalysis")
  options$predictors               <- "contcor1"
  options$mediators                <- "contcor2"
  options$outcomes                 <- "contNormal"
  options$emulation                <- "lavaan"
  options$estimator                <- "ml"
  options$errorCalculationMethod   <- "bootstrap"
  options$bootstrapSamples         <- 200
  options$bootstrapCiType          <- "percentile"
  options$standardizedEstimate     <- TRUE
  options$standardizedEstimateType <- "all"
  options$ciLevel                  <- 0.95
  options$naAction                 <- "fiml"
  options$rSquared                 <- TRUE

  set.seed(1)
  results <- jaspTools::runAnalysis("MediationAnalysis", "test.csv", options, makeTests = FALSE)

  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_rsquared"]]
  jaspTools::expect_snapshot_table(table, "r-squared-is-unaffected-by-bootstrapped-standardized-estimates")
})

# R-squared, path plot, syntax
test_that("R-squared, path plot, and syntax work", {
  options <- jaspTools::analysisOptions("MediationAnalysis")
  options$predictors             <- "contcor1"
  options$mediators              <- "contcor2"
  options$outcomes               <- "contNormal"
  options$emulation              <- "lavaan"
  options$estimator              <- "ml"
  options$errorCalculationMethod <- "standard"
  options$ciLevel                <- 0.95
  options$naAction               <- "fiml"
  options$rSquared               <- TRUE
  options$pathPlot               <- TRUE
  options$syntax                 <- TRUE

  set.seed(1)
  results <- jaspTools::runAnalysis("MediationAnalysis", "test.csv", options, makeTests = FALSE)

  # R-squared table
  snapshotTableNode_ <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_rsquared"]]
  table <- snapshotTableNode_[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode_, "r-squared-path-plot-and-syntax-work")

  # Path plot
  expect_true(!is.null(results[["results"]][["modelContainer"]][["collection"]][["modelContainer_plot"]][["data"]]))

  # Model syntax
  syntax <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_syntax"]]
  expect_true(!is.null(syntax))
  expect_equal(syntax[["title"]], "Model syntax")
})

test_that("Estimation errors from lavaan are reported as an error message", {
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
})

test_that("FIML with the GLS, WLS, or ULS estimator gives a validation message", {
  options <- jaspTools::analysisOptions("MediationAnalysis")
  options$predictors             <- "contcor1"
  options$mediators              <- "contcor2"
  options$outcomes               <- "debMiss30"
  options$emulation              <- "lavaan"
  options$errorCalculationMethod <- "standard"
  options$ciLevel                <- 0.95
  options$naAction               <- "fiml"

  for (estimator in c("gls", "wls", "uls")) {
    options$estimator <- estimator
    results <- jaspTools::runAnalysis("MediationAnalysis", "test.csv", options, makeTests = FALSE)
    expect_identical(results[["status"]], "validationError")
    expect_match(results[["results"]][["errorMessage"]],
                 paste0("FIML missing value handling is not available for the ", toupper(estimator), " estimator"), fixed = TRUE)
  }

  # listwise deletion is available for these estimators
  options$estimator <- "gls"
  options$naAction  <- "listwise"
  results <- jaspTools::runAnalysis("MediationAnalysis", "test.csv", options, makeTests = FALSE)
  expect_identical(results[["status"]], "complete")
  expect_false(is.null(results[["results"]][["modelContainer"]][["collection"]][["modelContainer_parest"]]))
})
