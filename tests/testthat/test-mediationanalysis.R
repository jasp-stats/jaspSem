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
options$bootstrapSamples <- 100
options$bootstrapCiType  <- "percentileBiasCorrected"
options$naAction         <- "fiml"

set.seed(1)
results <- jaspTools::runAnalysis("MediationAnalysis", "test.csv", options, makeTests = F)

test_that("Direct effects table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_parest"]][["collection"]][["modelContainer_parest_dir"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.0761400418471621, 0.67144328199062, 0.257757843176866, "contcor1",
                                      "<unicode>", 0.0602005168476014, "contNormal", 0.137154686851546,
                                      1.87932216604351))
})

test_that("Indirect effects table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_parest"]][["collection"]][["modelContainer_parest_ind"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(-0.299720820153127, 0.0732936772629952, -0.0893136104463748, "contcor2",
                                      "<unicode>", "<unicode>", 0.321618931631225, 0.0901123208860908,
                                      "contcor1", "contNormal", -0.991136501292364))
})

test_that("Path coefficients table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_parest"]][["collection"]][["modelContainer_parest_path"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(-0.475862350312371, 0.11058551725881, -0.136980447123533, "contcor2",
                                      "<unicode>", 0.309092736100577, "contNormal", 0.1346738091268,
                                      -1.01712759156134, 0.0761400418471621, 0.67144328199062, 0.257757843176866,
                                      "contcor1", "<unicode>", 0.0602005168476014, "contNormal", 0.137154686851546,
                                      1.87932216604351, 0.481651772564286, 0.75463988878285, 0.652017220865318,
                                      "contcor1", "<unicode>", 0, "contcor2", 0.0654581731453709,
                                      9.960822148478))
})

test_that("Total effects table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_parest"]][["collection"]][["modelContainer_parest_tot"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(-0.00126713143815475, 0.440665080659029, 0.168444232730491, "contcor1",
                                      "<unicode>", 0.102761008340492, "contNormal", 0.103237850066545,
                                      1.63161314016047))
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
options$bootstrapSamples <- 100
options$bootstrapCiType  <- "percentile"
options$ciLevel                <- 0.95
options$naAction         <- "fiml"

set.seed(1)
results <- jaspTools::runAnalysis("MediationAnalysis", "test.csv", options, makeTests = F)

test_that("Direct effects table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_parest"]][["collection"]][["modelContainer_parest_dir"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.00199972978415685, 0.507013814969438, 0.246415337277754, "contcor1",
                                      "<unicode>", 0.0468922517340504, "contNormal", 0.123996777945369,
                                      1.98727209981473))
})

test_that("Indirect effects table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_parest"]][["collection"]][["modelContainer_parest_ind"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(-0.291761049102628, 0.077145133775399, -0.0853834093674347, "contcor2",
                                      "<unicode>", "<unicode>", 0.327810547743048, 0.0872565040567844,
                                      "contcor1", "contNormal", -0.978533466248766))
})

test_that("Path coefficients table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_parest"]][["collection"]][["modelContainer_parest_path"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(-0.414163309323928, 0.12431149578601, -0.129957536548202, "contcor2",
                                      "<unicode>", 0.303430302457657, "contNormal", 0.126282087152938,
                                      -1.02910507323824, 0.00199972978415685, 0.507013814969438, 0.246415337277754,
                                      "contcor1", "<unicode>", 0.0468922517340504, "contNormal", 0.123996777945369,
                                      1.98727209981473, 0.552952099539788, 0.782767982205505, 0.657010063712354,
                                      "contcor1", "<unicode>", 0, "contcor2", 0.0570818137821871,
                                      11.5099717437041))
})

test_that("Total effects table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_parest"]][["collection"]][["modelContainer_parest_tot"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(-0.0352345287443855, 0.337187300357418, 0.161031927910319, "contcor1",
                                      "<unicode>", 0.0999482490400043, "contNormal", 0.0978855272669042,
                                      1.64510456659475))
})


test_that("R-squared is unaffected by bootstrapped standardized estimates", {
  options <- jaspTools::analysisOptions("MediationAnalysis")
  options$predictors               <- "contcor1"
  options$mediators                <- "contcor2"
  options$outcomes                 <- "contNormal"
  options$emulation                <- "lavaan"
  options$estimator                <- "ml"
  options$errorCalculationMethod   <- "bootstrap"
  options$bootstrapSamples         <- 100
  options$bootstrapCiType          <- "percentile"
  options$standardizedEstimate     <- TRUE
  options$standardizedEstimateType <- "all"
  options$ciLevel                  <- 0.95
  options$naAction                 <- "fiml"
  options$rSquared                 <- TRUE

  set.seed(1)
  results <- jaspTools::runAnalysis("MediationAnalysis", "test.csv", options, makeTests = FALSE)

  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_rsquared"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("contNormal", 0.0355299165169844, "contcor2", 0.431662223819312))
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
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_rsquared"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("contNormal", 0.0355299165169844, "contcor2", 0.431662223819312))

  # Path plot
  expect_true(!is.null(results[["results"]][["modelContainer"]][["collection"]][["modelContainer_plot"]][["data"]]))

  # Model syntax
  syntax <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_syntax"]]
  expect_true(!is.null(syntax))
  expect_equal(syntax[["title"]], "Model syntax")
})
