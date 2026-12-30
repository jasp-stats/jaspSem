context("PLS-SEM")

options <- jaspTools::analysisOptions("PLSSEM")
model <- "
  ind60 =~ x1 + x2 + x3
  dem60 =~ y1 + y2 + y3 + y4
  dem65 =~ y5 + y6 + y7 + y8
  dem60 ~ ind60
  dem65 ~ ind60 + dem60
"
options$models <- list(list(name = "Model1", syntax = list(modelOriginal = model, columns = c("x1", "x2", "x3", "y1", "y2", "y3", "y4", "y5", "y6", "y7", "y8"))))
options$group                     <- ""
options$innerWeightingScheme      <- "path"
options$convergenceCriterion      <- "absoluteDifference"
options$overallModelFit <- TRUE
options$setSeed <- TRUE
options$seed <- 123
results <- withSemBootstrapSeed(options$seed,
                               jaspTools::runAnalysis("PLSSEM", testthat::test_path("poldem_grouped.csv"), options, makeTests = F))

test_that("Model Fit table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_fittab"]]
  jaspTools::expect_snapshot_table(table, "model-fit")
})


test_that("Loadings table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_params"]][["collection"]][["modelContainer_params_loading"]]
  jaspTools::expect_snapshot_table(table, "loadings")
})


test_that("Total effects table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_params"]][["collection"]][["modelContainer_params_total"]]
  jaspTools::expect_snapshot_table(table, "total-effects")
})

test_that("Weights table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_params"]][["collection"]][["modelContainer_params_weight"]]
  jaspTools::expect_snapshot_table(table, "weights")
})


# Multigroup PLSSEM works

options <- jaspTools::analysisOptions("PLSSEM")
model1 = "
  ind60 =~ x1 + x2 + x3
  dem60 =~ y1 + y2 + y3 + y4
  dem65 =~ y5 + y6 + y7 + y8
  dem60 ~ ind60
  dem65 ~ dem60
"
options$models <- list(list(name = "Model1", syntax = list(modelOriginal = model1, columns = c("x1", "x2", "x3", "y1", "y2", "y3", "y4", "y5", "y6", "y7", "y8"))))
options$group                         <- "group"
options$innerWeightingScheme          <- "path"
options$convergenceCriterion          <- "absoluteDifference"
options$additionalFitMeasures         <- TRUE
options$rSquared                      <- TRUE
options$mardiasCoefficient            <- TRUE
options$reliabilityMeasures           <- TRUE
options$impliedConstructCorrelation   <- TRUE
options$impliedIndicatorCorrelation   <- TRUE
options$observedConstructCorrelation  <- TRUE
options$observedIndicatorCorrelation  <- TRUE
options$innerWeightingScheme          <- "centroid"
options$structuralModelIgnored        <- TRUE
options$handlingOfFlippedSigns        <- "none"

results <- jaspTools::runAnalysis("PLSSEM", testthat::test_path("poldem_grouped.csv"), options, makeTest = F)

test_that("Additional Fit Measures table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_addfit"]]
  jaspTools::expect_snapshot_table(table, "additional-fit-measures")
})

test_that("Implied construct correlations match for group 1", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_cors"]][["collection"]][["modelContainer_cors_impliedCon"]][["collection"]][["modelContainer_cors_impliedCon_1"]]
  jaspTools::expect_snapshot_table(table, "implied-construct-correlations-group-1")
})

test_that("Implied construct correlations match for group 2", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_cors"]][["collection"]][["modelContainer_cors_impliedCon"]][["collection"]][["modelContainer_cors_impliedCon_2"]]
  jaspTools::expect_snapshot_table(table, "implied-construct-correlations-group-2")
})

test_that("Implied indicator correlations match for group 1", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_cors"]][["collection"]][["modelContainer_cors_impliedInd"]][["collection"]][["modelContainer_cors_impliedInd_1"]]
  jaspTools::expect_snapshot_table(table, "implied-indicator-correlations-group-1")
})

test_that("Implied indicator correlations match for group 2", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_cors"]][["collection"]][["modelContainer_cors_impliedInd"]][["collection"]][["modelContainer_cors_impliedInd_2"]]
  jaspTools::expect_snapshot_table(table, "implied-indicator-correlations-group-2")
})

test_that("Observed construct correlations match for group 1", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_cors"]][["collection"]][["modelContainer_cors_observedCon"]][["collection"]][["modelContainer_cors_observedCon_1"]]
  jaspTools::expect_snapshot_table(table, "observed-construct-correlations-group-1")
})

test_that("Observed construct correlations match for group 2", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_cors"]][["collection"]][["modelContainer_cors_observedCon"]][["collection"]][["modelContainer_cors_observedCon_2"]]
  jaspTools::expect_snapshot_table(table, "observed-construct-correlations-group-2")
})

test_that("Observed indicator correlations match for group 1", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_cors"]][["collection"]][["modelContainer_cors_observedInd"]][["collection"]][["modelContainer_cors_observedInd_1"]]
  jaspTools::expect_snapshot_table(table, "observed-indicator-correlations-group-1")
})

test_that("Observed indicator correlations match for group 2", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_cors"]][["collection"]][["modelContainer_cors_observedInd"]][["collection"]][["modelContainer_cors_observedInd_2"]]
  jaspTools::expect_snapshot_table(table, "observed-indicator-correlations-group-2")
})


test_that("Mardia's coefficients table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_mardiasTable"]]
  jaspTools::expect_snapshot_table(table, "mardia-s-coefficients")
})

test_that("Loadings table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_params"]][["collection"]][["modelContainer_params_loading"]]
  jaspTools::expect_snapshot_table(table, "loadings-2")
})

test_that("Regression Coefficients table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_params"]][["collection"]][["modelContainer_params_path"]]
  jaspTools::expect_snapshot_table(table, "regression-coefficients")
})

test_that("Total Effects table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_params"]][["collection"]][["modelContainer_params_total"]]
  jaspTools::expect_snapshot_table(table, "total-effects-2")
})

test_that("Weights table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_params"]][["collection"]][["modelContainer_params_weight"]]
  jaspTools::expect_snapshot_table(table, "weights-2")
})

test_that("Reliability Measures table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_tabReliability"]]
  jaspTools::expect_snapshot_table(table, "reliability-measures")
})

test_that("R-Squared table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_tabrsquared"]]
  jaspTools::expect_snapshot_table(table, "r-squared")
})

# Bootstrapping works
options <- jaspTools::analysisOptions("PLSSEM")
model <- "
  ind60 =~ x1 + x2 + x3
  dem60 =~ y1 + y2 + y3 + y4
  dem65 =~ y5 + y6 + y7 + y8
  dem60 ~ ind60
  dem65 ~ ind60 + dem60
"
options$models <- list(list(name = "Model1", syntax = list(modelOriginal = model, columns = c("x1", "x2", "x3", "y1", "y2", "y3", "y4", "y5", "y6", "y7", "y8"))))
options$group <- ""
options$innerWeightingScheme      <- "path"
options$convergenceCriterion      <- "absoluteDifference"
options$setSeed                   <- TRUE
options$seed                      <- 123
options$errorCalculationMethod    <- "bootstrap"
options$bootstrapSamples          <- 200
options$handlingOfInadmissibles   <- "ignore"
options$handlingOfFlippedSigns    <- "none"
options$setSeed <- TRUE
options$seed <- 123

results <- withSemBootstrapSeed(options$seed,
                               jaspTools::runAnalysis("PLSSEM", testthat::test_path("poldem_grouped.csv"), options, makeTests = F))


test_that("Loadings table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_params"]][["collection"]][["modelContainer_params_loading"]]
  jaspTools::expect_snapshot_table(table, "loadings-3")
})

test_that("Regression Coefficients table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_params"]][["collection"]][["modelContainer_params_path"]]
  jaspTools::expect_snapshot_table(table, "regression-coefficients-2")
})

test_that("Total effects table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_params"]][["collection"]][["modelContainer_params_total"]]
  jaspTools::expect_snapshot_table(table, "total-effects-3")
})

test_that("Weights table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_params"]][["collection"]][["modelContainer_params_weight"]]
  jaspTools::expect_snapshot_table(table, "weights-3")
})


# cSEM example matches output
options <- jaspTools::analysisOptions("PLSSEM")
model <- "
  # Structural model
  EXPE ~ IMAG
  QUAL ~ EXPE
  VAL  ~ EXPE + QUAL
  SAT  ~ IMAG + EXPE + QUAL + VAL
  LOY  ~ IMAG + SAT

  # Composite model
  IMAG <~ imag1 + imag2 + imag3
  EXPE <~ expe1 + expe2 + expe3
  QUAL <~ qual1 + qual2 + qual3 + qual4 + qual5
  VAL  <~ val1  + val2  + val3

    # Reflective measurement model
    SAT  =~ sat1  + sat2  + sat3  + sat4
    LOY  =~ loy1  + loy2  + loy3  + loy4
    "
options$models <- list(list(name = "Model1", syntax = list(modelOriginal = model, columns = c("imag1", "imag2", "imag3",
                                                                                      "expe1", "expe2", "expe3",
                                                                                      "qual1", "qual2", "qual3", "qual4", "qual5",
                                                                                      "val1", "val2", "val3",
                                                                                      "sat1", "sat2", "sat3", "sat4",
                                                                                      "loy1", "loy2", "loy3", "loy4"))))
options$group                     <- ""
options$innerWeightingScheme      <- "path"
options$convergenceCriterion      <- "absoluteDifference"
options$additionalFitMeasures         <- TRUE
options$rSquared                      <- TRUE
options$mardiasCoefficient            <- TRUE
options$reliabilityMeasures           <- TRUE
options$setSeed <- TRUE
options$seed <- 123
# The cSEM example uses metric indicators. Integer-only responses are inferred
# as ordinal by the bridge. A common shift preserves their centered values.
satisfaction <- as.data.frame(cSEM::satisfaction) + 0.5
results <- jaspTools::runAnalysis("PLSSEM", satisfaction, options, makeTests = FALSE)

test_that("Additional Fit Measures table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_addfit"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Comparative Fit Index (CFI)", 0.859882544280711, "Goodness of fit index (GFI)",
                                      0.728061232627151, "Hoelter's critical N (CN)", 75.1458784682054,
                                      "Bollen's Incremental Fit Index (IFI)", 0.861559817665155, "Bentler-Bonett Non-normed Fit Index (NNFI)",
                                      0.824091672439371, "Bentler-Bonett Normed Fit Index (NFI)",
                                      0.82299181963461, "Root mean square error of approximation (RMSEA)",
                                      0.108922002928605, "Root mean square residual covariance (RMS theta)",
                                      0.0506929896864307, "Standardized root mean square residual (SRMR)",
                                      0.0939687096223917, "Goodness of Fit (GoF)", 0.606126744677953,
                                      "Geodesic distance", 0.649343219969218, "Squared Euclidean distance",
                                      2.23401995218863, "Maximum likelihood-based distance", 2.92193232413732
                                 ))
})


test_that("Mardia's coefficients table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_mardiasTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(6620.64766637394, 158.895543992975, 2024, "Skewness", 0, "", "",
                                      764.431496500839, "", "Kurtosis", 0, 57.5192719976351))
})

test_that("Loadings table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_params"]][["collection"]][["modelContainer_params_loading"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.630611581529705, "IMAG", "imag1", 0.92460948646301, "IMAG",
                                      "imag2", 0.957687129215542, "IMAG", "imag3", 0.752524393621429,
                                      "EXPE", "expe1", 0.934792825929098, "EXPE", "expe2", 0.729527691823171,
                                      "EXPE", "expe3", 0.786120979737557, "QUAL", "qual1", 0.924436629726835,
                                      "QUAL", "qual2", 0.755985724901802, "QUAL", "qual3", 0.76318065795902,
                                      "QUAL", "qual4", 0.78338153281586, "QUAL", "qual5", 0.95183503158758,
                                      "VAL", "val1", 0.805575313727215, "VAL", "val2", 0.676283618907474,
                                      "VAL", "val3", 0.924289865302974, "SAT", "sat1", 0.881336997275302,
                                      "SAT", "sat2", 0.712727779547715, "SAT", "sat3", 0.775595856561127,
                                      "SAT", "sat4", 0.909676025893971, "LOY", "loy1", 0.577531310061976,
                                      "LOY", "loy2", 0.904338032321655, "LOY", "loy3", 0.491738641829723,
                                      "LOY", "loy4"))
})

test_that("Regression Coefficients table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_params"]][["collection"]][["modelContainer_params_path"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.471353677923676, 0.285635055190257, "EXPE", "IMAG", "", 0.834448527558827,
                                      2.29277019283586, "QUAL", "EXPE", "", 0.0457184790665393, 0.00140265011592659,
                                      "VAL", "EXPE", 3.29277019283586, 0.701315464456651, 0.330059801875975,
                                      "VAL", "QUAL", 3.29277019283586, 0.244966114148237, 0.146153749343165,
                                      "SAT", "IMAG", 1.72800425897561, -0.0172342465741804, 0.000378977922843456,
                                      "SAT", "EXPE", 3.29847682112087, 0.221545357537628, 0.0467867757143175,
                                      "SAT", "QUAL", 4.4151446231175, 0.526952593892149, 0.437277523980573,
                                      "SAT", "VAL", 2.67256749085723, 0.181941006626375, 0.0414081084059108,
                                      "LOY", "IMAG", 1.93450952389396, 0.628293646783788, 0.493798244508887,
                                      "LOY", "SAT", 1.93450952389396))
})

test_that("Total effects table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_params"]][["collection"]][["modelContainer_params_total"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.471353677923676, "EXPE", "IMAG", 0.393320382502849, "QUAL",
                                      "IMAG", 0.834448527558827, "QUAL", "EXPE", 0.297391239992343,
                                      "VAL", "IMAG", 0.630930135736626, "VAL", "EXPE", 0.701315464456651,
                                      "VAL", "QUAL", 0.480692078722452, "SAT", "IMAG", 0.500104222401728,
                                      "SAT", "EXPE", 0.591105360669737, "SAT", "QUAL", 0.526952593892149,
                                      "SAT", "VAL", 0.483956785746983, "LOY", "IMAG", 0.314212305664752,
                                      "LOY", "EXPE", 0.371387742688635, "LOY", "QUAL", 0.331080966898675,
                                      "LOY", "VAL", 0.628293646783788, "LOY", "SAT"))
})

test_that("Weights table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_params"]][["collection"]][["modelContainer_params_weight"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.0156437093210086, "IMAG", "imag1", 1.72148398943408, 0.44728617775625,
                                      "IMAG", "imag2", 3.05148628819596, 0.602044065350609, "IMAG",
                                      "imag3", 2.53557446079279, 0.294610643934218, "EXPE", "expe1",
                                      1.49493339995316, 0.647338185763638, "EXPE", "expe2", 1.66231957025214,
                                      0.23737441876182, "EXPE", "expe3", 1.5212092336783, 0.237038612241018,
                                      "QUAL", "qual1", 1.84012870135929, 0.471225085890941, "QUAL",
                                      "qual2", 2.50052562170516, 0.183069588476778, "QUAL", "qual3",
                                      1.77961451705965, 0.10372504473348, "QUAL", "qual4", 2.15570460410088,
                                      0.204858416371178, "QUAL", "qual5", 2.02056454605736, 0.716330223392201,
                                      "VAL", "val1", 1.69123457143564, 0.220214717332445, "VAL", "val2",
                                      2.20494603455805, 0.208155654302742, "VAL", "val3", 1.67139667016484,
                                      0.320857337027855, "SAT", "sat1", "", 0.305946708478931, "SAT",
                                      "sat2", "", 0.247415822628863, "SAT", "sat3", "", 0.269239802888533,
                                      "SAT", "sat4", "", 0.383423535171163, "LOY", "loy1", "", 0.243426330113932,
                                      "LOY", "loy2", "", 0.381173599690884, "LOY", "loy3", "", 0.207265183497971,
                                      "LOY", "loy4", ""))
})

test_that("Reliability Measures table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_tabReliability"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.905102486354131, 0.895998833388936, 0.894010912676559, "SAT",
                                      0.876110242219458, 0.823701924294241, 0.819421641029961, "LOY"
                                 ))
})

test_that("R-Squared table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_tabrsquared"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.219037895698999, 0.222174289692176, "EXPE", 0.695079765891647,
                                      0.696304345145095, "QUAL", 0.543779108936317, 0.547443533764138,
                                      "VAL", 0.758514799820926, 0.762394080145088, "SAT", 0.583411462155354,
                                      0.586757554828805, "LOY"))
})


# Endogenous indicator prediction
test_that("Endogenous indicator prediction works", {
  # cSEM::predict() uses the future package which may fail if this option is unset
  oldOpt <- getOption("future.globals.method.default")
  options("future.globals.method.default" = "ordered")
  on.exit(options("future.globals.method.default" = oldOpt), add = TRUE)

  options <- jaspTools::analysisOptions("PLSSEM")
  model <- "
    ind60 =~ x1 + x2 + x3
    dem60 =~ y1 + y2 + y3 + y4
    dem65 =~ y5 + y6 + y7 + y8
    dem60 ~ ind60
    dem65 ~ ind60 + dem60
  "
  options$models <- list(list(name = "Model1", syntax = list(modelOriginal = model, columns = c("x1", "x2", "x3", "y1", "y2", "y3", "y4", "y5", "y6", "y7", "y8"))))
  options$group                          <- ""
  options$innerWeightingScheme           <- "path"
  options$convergenceCriterion           <- "absoluteDifference"
  options$setSeed                        <- TRUE
  options$seed                           <- 123
  options$endogenousIndicatorPrediction  <- TRUE
  options$kFolds                         <- 5
  options$repetitions                    <- 3
  options$benchmark                      <- "lm"

  set.seed(1)
  results <- jaspTools::runAnalysis("PLSSEM", testthat::test_path("poldem_grouped.csv"), options, makeTests = FALSE)

  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_predict"]][["collection"]][["modelContainer_predict_metrics"]][["data"]]
  # k-fold cross-validation is stochastic; test structure and reasonableness
  expect_equal(length(table), 8)
  indicators <- sapply(table, function(row) row[["indicator"]])
  expect_equal(indicators, c("y1", "y2", "y3", "y4", "y5", "y6", "y7", "y8"))
  # All Q² predict values should be present and numeric
  qSquares <- sapply(table, function(row) row[["q2"]])
  expect_true(all(is.numeric(qSquares)))
})
