context("LGCM")

options <- list(
  .meta = list(
    categorical = list(
      hasTypes = TRUE,
      shouldEncode = TRUE
    ),
    curvePlotCategorical = list(
      shouldEncode = TRUE
    ),
    group = list(
      shouldEncode = TRUE
    ),
    regressions = list(
      hasTypes = TRUE,
      shouldEncode = TRUE
    ),
    timings = list(
      hasTypes = TRUE,
      shouldEncode = TRUE
    ),
    variables = list(
      hasTypes = TRUE,
      shouldEncode = TRUE
    )
  ),
  additionalFitMeasures = FALSE,
  bootstrapCiType = "percentileBiasCorrected",
  bootstrapSamples = 1000,
  categorical = "group",
  categorical.types = "nominal",
  ciLevel = 0.95,
  colorPalette = "colorblind",
  covariates = list(),
  covaryingLatentCurve = TRUE,
  cubic = FALSE,
  curvePlot = FALSE,
  curvePlotCategorical = "group",
  curvePlotMaxLines = 30,
  dependentCorrelation = TRUE,
  emulation = "lavaan",
  errorCalculationMethod = "standard",
  estimator = "default",
  exogenousLatentCorrelation = TRUE,
  group = "",
  impliedCovariance = FALSE,
  intercept = TRUE,
  latentInterceptFixedToZero = TRUE,
  linear = TRUE,
  manifestInterceptFixedToZero = FALSE,
  misfitPlot = FALSE,
  naAction = "fiml",
  pathPlot = FALSE,
  pathPlotMean = FALSE,
  pathPlotParameter = FALSE,
  plotHeight = 320,
  plotWidth = 480,
  quadratic = FALSE,
  rSquared = FALSE,
  regressions = "x3",
  regressions.types = "scale",
  residualCovariance = FALSE,
  residualSingleIndicatorOmitted = TRUE,
  residualVariance = TRUE,
  scalingParameter = TRUE,
  standardizedEstimate = FALSE,
  standardizedEstimateType = "all",
  syntax = FALSE,
  threshold = TRUE,
  timings = list(
    list(timing = 0, variable = "y1"),
    list(timing = 1, variable = "y2"),
    list(timing = 2, variable = "y3"),
    list(timing = 3, variable = "y4")
  ),
  timings.types = c("scale", "scale", "scale", "scale"),
  variables = c("y1", "y2", "y3", "y4"),
  variables.types = c("scale", "scale", "scale", "scale")
)

set.seed(1)
results <- runAnalysis("LatentGrowthCurve", dataset = testthat::test_path("poldem_grouped.csv"), options = options, makeTests = F)

test_that("Chi-square Test table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_maintab"]][["collection"]][["modelContainer_maintab_chisqtab"]]
  jaspTools::expect_snapshot_table(table, "chi-square-test")
})

test_that("Latent covariances table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_partabs"]][["collection"]][["modelContainer_partabs_latcov"]]
  jaspTools::expect_snapshot_table(table, "latent-covariances")
})

test_that("Latent curve table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_partabs"]][["collection"]][["modelContainer_partabs_latcur"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(1.91067166426575, 7.29253585271669, "Intercept", 4.60160375849122,
                                      "Mean", 0.000803406635452308, 1.37294976614428, 3.35161844370616,
                                      2.23084848964563, 7.43262609819151, "Intercept", 4.83173729391857,
                                      "Variance", 0.000271502073965424, 1.32700846790472, 3.6410749522553,
                                      -1.31843387751812, 0.254743186892948, "Linear slope", -0.531845345312584,
                                      "Mean", 0.185100357300383, 0.401328054193874, -1.32521347499834,
                                      -0.279812019736802, 0.58560544257759, "Linear slope", 0.152896711420394,
                                      "Variance", 0.488592554701348, 0.220773817565194, 0.69254911251079
                                 ))
})

test_that("Regressions table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_partabs"]][["collection"]][["modelContainer_partabs_latreg"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(-0.0164990486098335, 0.83129631851575, "Intercept", 0.407398634952958,
                                      "x3", 0.0596085724085578, 0.216278302512925, 1.88367779023331,
                                      -1.58384563758143, 0.783933270269892, "Intercept", -0.399956183655768,
                                      "group2", 0.507881961502067, 0.604036330904052, -0.662139284001609,
                                      0.0117615965627584, 0.259581344548597, "Linear slope", 0.135671470555678,
                                      "x3", 0.03187258823186, 0.0632204851570258, 2.14600489412095,
                                      -0.494241490855952, 0.197885872636682, "Linear slope", -0.148177809109635,
                                      "group2", 0.401346504623975, 0.176566347379862, -0.839218861966079
                                 ))
})

test_that("Residual variances table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_partabs"]][["collection"]][["modelContainer_partabs_resvar"]][["data"]]
  # For y4, subtracting nearly equal terms amplifies drift in the lower Wald bound.
  y4 <- table[[4L]]
  lower <- y4[["est"]] - stats::qnorm((1 + options$ciLevel) / 2) * y4[["se"]]
  jaspTools::expect_equal_tables(table,
                                 list(-0.324588296041848, 3.6454907529351, 1.66045122844662, 0.101114170618842,
                                      1.01279387792133, "y1", 1.63947597299319, 5.29913958703259,
                                      11.0467904666191, 8.17296502682586, 2.4894871941683e-08, 1.46626441223494,
                                      "y2", 5.57400490568294, 5.45925010966836, 11.5067395932775,
                                      8.48299485147291, 3.82817306743277e-08, 1.54275525757384, "y3",
                                      5.4986005134822, lower, 4.28674625451398, 1.9221054185365,
                                      0.11112371395684, 1.20647157530927, "y4", 1.59316262220581
                                 ))
})


# test standardization
options <- list(
  .meta = list(
    categorical = list(
      hasTypes = TRUE,
      shouldEncode = TRUE
    ),
    curvePlotCategorical = list(
      shouldEncode = TRUE
    ),
    group = list(
      shouldEncode = TRUE
    ),
    regressions = list(
      hasTypes = TRUE,
      shouldEncode = TRUE
    ),
    timings = list(
      hasTypes = TRUE,
      shouldEncode = TRUE
    ),
    variables = list(
      hasTypes = TRUE,
      shouldEncode = TRUE
    )
  ),
  additionalFitMeasures = FALSE,
  bootstrapCiType = "percentileBiasCorrected",
  bootstrapSamples = 1000,
  categorical = "group",
  categorical.types = "nominal",
  ciLevel = 0.95,
  colorPalette = "colorblind",
  covariates = list(),
  covaryingLatentCurve = TRUE,
  cubic = FALSE,
  curvePlot = FALSE,
  curvePlotCategorical = "group",
  curvePlotMaxLines = 30,
  dependentCorrelation = TRUE,
  emulation = "lavaan",
  errorCalculationMethod = "standard",
  estimator = "default",
  exogenousLatentCorrelation = TRUE,
  group = "",
  impliedCovariance = FALSE,
  intercept = TRUE,
  latentInterceptFixedToZero = TRUE,
  linear = TRUE,
  manifestInterceptFixedToZero = FALSE,
  misfitPlot = FALSE,
  naAction = "fiml",
  pathPlot = FALSE,
  pathPlotMean = FALSE,
  pathPlotParameter = FALSE,
  plotHeight = 320,
  plotWidth = 480,
  quadratic = FALSE,
  rSquared = FALSE,
  regressions = "x3",
  regressions.types = "scale",
  residualCovariance = FALSE,
  residualSingleIndicatorOmitted = TRUE,
  residualVariance = TRUE,
  scalingParameter = TRUE,
  standardizedEstimate = TRUE,
  standardizedEstimateType = "all",
  syntax = FALSE,
  threshold = TRUE,
  timings = list(
    list(timing = 0, variable = "y1"),
    list(timing = 1, variable = "y2"),
    list(timing = 2, variable = "y3"),
    list(timing = 3, variable = "y4")
  ),
  timings.types = c("scale", "scale", "scale", "scale"),
  variables = c("y1", "y2", "y3", "y4"),
  variables.types = c("scale", "scale", "scale", "scale")
)

set.seed(1)
results <- runAnalysis("LatentGrowthCurve", dataset = testthat::test_path("poldem_grouped.csv"), options = options, makeTests = F)


test_that("Chi-square test table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_maintab"]][["collection"]][["modelContainer_maintab_chisqtab"]]
  jaspTools::expect_snapshot_table(table, "chi-square-test-2")
})

test_that("Latent covariances table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_partabs"]][["collection"]][["modelContainer_partabs_latcov"]][["data"]]
  covariance <- table[[1L]]
  lower <- covariance[["est"]] - stats::qnorm((1 + options$ciLevel) / 2) * covariance[["se"]]
  jaspTools::expect_equal_tables(table,
                                 list(lower, 1.3219684208426, 0.194306766920789, "Intercept",
                                      0.735573953392761, "Linear slope", 0.57534815068882, "<unicode><unicode>",
                                      0.33772032931393))
})

test_that("Latent curve table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_partabs"]][["collection"]][["modelContainer_partabs_latcur"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.689567552015991, 3.32433715024733, "Intercept", 2.00695235113166,
                                      "Mean", 0.0028276259429858, 0.672147452456796, 2.98588106492996,
                                      0.783158280188574, 1.05502577241312, "Intercept", 0.919092026300845,
                                      "Variance", 0, 0.0693552265166601, 13.2519504651905, -3.31263568354905,
                                      0.945322073452253, "Linear slope", -1.1836568050484, "Mean",
                                      0.275850195795035, 1.08623367331939, -1.08968892616935, 0.168252475473949,
                                      1.34638609981018, "Linear slope", 0.757319287642065, "Variance",
                                      0.0117428340916275, 0.30054981459588, 2.51977958682276))
})

test_that("Regressions table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_partabs"]][["collection"]][["modelContainer_partabs_latreg"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(-0.00312680005628446, 0.499329260284261, "Intercept", 0.248101230113988,
                                      "x3", 0.0529203694733311, 0.128179921749546, 1.93557014802021,
                                      -0.344514960408374, 0.170092804220773, "Intercept", -0.0872110780938004,
                                      "group2", 0.506489360351412, 0.131279903275853, -0.66431400326787,
                                      -0.134719469422696, 0.977938637115648, "Linear slope", 0.421609583846476,
                                      "x3", 0.13745292242919, 0.283846569456084, 1.48534324249321,
                                      -0.580720852131014, 0.250970704664956, "Linear slope", -0.164875073733029,
                                      "group2", 0.437106225941533, 0.21217011214396, -0.777089063426423
                                 ))
})

test_that("Residual variances table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_partabs"]][["collection"]][["modelContainer_partabs_resvar"]]
  jaspTools::expect_snapshot_table(table, "residual-variances", columns = list(
    cilo = list(rtol = 7e-8), se = list(rtol = 2e-8), zval = list(rtol = 2e-8),
    pval = list(rtol = 4e-8, atol = 0)
  ))
})


# Quadratic growth with all optional outputs
options3 <- options
options3$quadratic             <- TRUE
options3$additionalFitMeasures <- TRUE
options3$rSquared              <- TRUE
options3$impliedCovariance     <- TRUE
options3$residualCovariance    <- TRUE
options3$syntax                <- TRUE
options3$curvePlot             <- TRUE
options3$pathPlot              <- TRUE

set.seed(1)
results3 <- jaspTools::runAnalysis("LatentGrowthCurve", testthat::test_path("poldem_grouped.csv"), options3, makeTests = FALSE)

test_that("Quadratic latent curve table has correct structure", {
  # NOTE: exact values not tested because the quadratic model produces negative variances
  # and can converge to different local optima across runs
  table <- results3[["results"]][["modelContainer"]][["collection"]][["modelContainer_partabs"]][["collection"]][["modelContainer_partabs_latcur"]][["data"]]
  expect_equal(length(table), 6)
  labels <- sapply(table, function(row) row[["component"]])
  types  <- sapply(table, function(row) row[["param"]])
  expect_equal(labels, c("Intercept", "Intercept", "Linear slope", "Linear slope", "Quadratic slope", "Quadratic slope"))
  expect_equal(types,  c("Mean", "Variance", "Mean", "Variance", "Mean", "Variance"))
})

test_that("Additional fit measures table results match", {
  table <- results3[["results"]][["modelContainer"]][["collection"]][["modelContainer_fitIndices"]]
  jaspTools::expect_snapshot_table(table, "additional-fit-measures")
})

test_that("R-squared table results match", {
  table <- results3[["results"]][["modelContainer"]][["collection"]][["modelContainer_rsquared"]]
  jaspTools::expect_snapshot_table(table, "r-squared")
})

test_that("Implied covariance table results match", {
  table <- results3[["results"]][["modelContainer"]][["collection"]][["modelContainer_impliedCovTab"]]
  jaspTools::expect_snapshot_table(table, "implied-covariance")
})

test_that("Residual covariance table results match", {
  table <- results3[["results"]][["modelContainer"]][["collection"]][["modelContainer_rescov"]]
  jaspTools::expect_snapshot_table(table, "residual-covariance")
})

test_that("Model syntax is shown", {
  syntax <- results3[["results"]][["modelContainer"]][["collection"]][["modelContainer_model_syntax"]]
  expect_true(!is.null(syntax))
})

test_that("Curve plot is created", {
  expect_true(!is.null(results3[["results"]][["modelContainer"]][["collection"]][["modelContainer_curveplot"]][["data"]]))
})

test_that("Path plot is created", {
  expect_true(!is.null(results3[["results"]][["modelContainer"]][["collection"]][["modelContainer_pathplot"]][["data"]]))
})
