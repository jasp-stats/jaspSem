context("MIMIC")

# basic MIMIC works
options <- list(
  .meta = list(
    indicators = list(
      hasTypes = TRUE,
      shouldEncode = TRUE
    ),
    predictors = list(
      hasTypes = TRUE,
      shouldEncode = TRUE
    )
  ),
  additionalFitMeasures = FALSE,
  bootstrapCiType = "percentileBiasCorrected",
  bootstrapSamples = 200,
  ciLevel = 0.95,
  emulation = "lavaan",
  errorCalculationMethod = "standard",
  estimator = "default",
  fixPredictorVariancesAndCovariances = TRUE,
  includePredictorCovariances = TRUE,
  indicators = c("y1", "y2", "y3", "y4", "y5", "y6"),
  indicators.types = c("scale", "scale", "scale", "scale", "scale", "scale"),
  naAction = "fiml",
  pathPlot = FALSE,
  pathPlotLegend = FALSE,
  pathPlotParameter = FALSE,
  plotHeight = 320,
  plotWidth = 480,
  predictors = c("x1", "x2", "x3"),
  predictors.types = c("scale", "scale", "scale"),
  rSquared = FALSE,
  standardizedEstimate = TRUE,
  standardizedEstimateType = "all",
  syntax = FALSE
)

set.seed(1)
results <- jaspTools::runAnalysis("MIMIC", testthat::test_path("poldem_grouped.csv"), options, makeTests = F)

test_that("Chi Square test table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_fittab"]]
  jaspTools::expect_snapshot_table(table, "chi-square-test")
})

test_that("Predictor coefficients table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_parest"]][["collection"]][["modelContainer_parest_bet"]]
  # Propagate the estimate and SE precision through the Wald statistics.
  for (row in table[["data"]]) {
    z <- row$est / row$se
    expect_equal(row$z, z, tolerance = 1e-12)
    expect_equal(row$pvalue, 2 * pnorm(-abs(z)), tolerance = 1e-12)
    expect_equal(c(row$ci.lower, row$ci.upper), row$est + qnorm(c(.025, .975)) * row$se,
                 tolerance = 1e-12)
  }
  jaspTools::expect_snapshot_table(table, "predictor-coefficients", columns = list(
    se = list(rtol = 2e-8), z = list(rtol = 3.1e-8), pvalue = list(rtol = 1.2e-7, atol = 0),
    ci.lower = list(rtol = 2.4e-7), ci.upper = list(rtol = 2.8e-8)
  ))
})

test_that("Indicator coefficients table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_parest"]][["collection"]][["modelContainer_parest_lam"]]
  # The standardized SEs and z values vary slightly across platforms with lavaan 0.6-21.
  jaspTools::expect_snapshot_table(table, "indicator-coefficients", columns = list(
    se = list(rtol = 8e-8), z = list(rtol = 8e-8)
  ))
})

test_that("Residual variances table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_parest"]][["collection"]][["modelContainer_parest_var"]]
  # Keep the p-value comparison relative so zero and small tail values remain distinct.
  # Standard error drift propagates to z and both Wald interval endpoints.
  jaspTools::expect_snapshot_table(table, "residual-variances", columns = list(
    se = list(rtol = 8e-8), z = list(rtol = 8e-8),
    ci.lower = list(rtol = 4e-8), ci.upper = list(rtol = 2.5e-8),
    pvalue = list(rtol = 4e-7, atol = 0)
  ))
})

test_that("Predictor covariances table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_parest"]][["collection"]][["modelContainer_parest_cov"]]
  # Drift in the standardized SE also affects z because z = estimate / SE.
  jaspTools::expect_snapshot_table(table, "predictor-covariances", columns = list(
    se = list(rtol = 1.25e-7), z = list(rtol = 1.25e-7)
  ))
})

# fixPredictorVariancesAndCovariances = FALSE: freely estimate predictor variances and covariances
options2         <- options
options2$fixPredictorVariancesAndCovariances  <- FALSE
options2$standardizedEstimate <- FALSE

set.seed(1)
results2 <- jaspTools::runAnalysis("MIMIC", testthat::test_path("poldem_grouped.csv"), options2, makeTests = FALSE)

test_that("Predictor covariances have SEs when fixPredictorVariancesAndCovariances is FALSE", {
  table <- results2[["results"]][["modelContainer"]][["collection"]][["modelContainer_parest"]][["collection"]][["modelContainer_parest_cov"]]
  jaspTools::expect_snapshot_table(table, "predictor-covariances-have-s-es-predictor-variances-and-covariances-is-false")
})

test_that("Residual variances have SEs for predictors when fixPredictorVariancesAndCovariances is FALSE", {
  table <- results2[["results"]][["modelContainer"]][["collection"]][["modelContainer_parest"]][["collection"]][["modelContainer_parest_var"]]
  jaspTools::expect_snapshot_table(table, "residual-variances-have-s-es-for-predictor-variances-and-covariances-is-false")
})
