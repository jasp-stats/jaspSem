context("Bayesian Structural Equation Modeling")

# Note: MCMC sampling is stochastic; snapshot tests are not used.
# Tests verify coarse rounding output. Reduced MCMC settings for speed.

oldRounder <- getOption("jaspRoundToPrecision")
on.exit(options("jaspRoundToPrecision" = oldRounder), add = TRUE)

options("jaspRoundToPrecision" = function(x) signif(round(x, digits = 3), digits = 3))


model <- "
# latent variable definitions
  ind60 =~ x1 + x2 + x3
  dem60 =~ y1 + y2 + y3 + y4
# regressions
  dem60 ~ ind60
"

options <- jaspTools::analysisOptions("BayesianSEM")
options$models <- list(list(
  name   = "Model 1",
  syntax = list(modelOriginal = model, columns = c("x1", "x2", "x3", "y1", "y2", "y3", "y4"))
))
options$mcmcBurnin   <- 100L
options$mcmcSamples  <- 200L
options$mcmcChains   <- 2L
options$mcmcThin     <- 1L
options$group        <- ""
options$dataType     <- "raw"
options$equalLoading            <- FALSE
options$equalIntercept          <- FALSE
options$equalResidual           <- FALSE
options$equalResidualCovariance <- FALSE
options$equalMean               <- FALSE
options$equalThreshold          <- FALSE
options$equalRegression         <- FALSE
options$equalLatentVariance     <- FALSE
options$equalLatentCovariance   <- FALSE
options$factorScaling               <- "factorLoading"
options$ciLevel                     <- 0.95
options$meanStructure               <- FALSE
options$manifestInterceptFixedToZero <- FALSE
options$latentInterceptFixedToZero  <- TRUE
options$orthogonal                  <- FALSE
options$warnings                    <- FALSE
options$additionalFitMeasures       <- TRUE
options$posteriorPredictivePvalue   <- TRUE
options$looComparison               <- FALSE
options$convergenceDiagnostics      <- TRUE
options$tracePlots                  <- TRUE
options$tracePlotsType              <- "loadings"
options$priorType                          <- "default"
options$priorLoadingParam1                 <- 0
options$priorLoadingParam2                 <- 10
options$priorRegressionParam1              <- 0
options$priorRegressionParam2              <- 10
options$priorObservedInterceptParam1       <- 0
options$priorObservedInterceptParam2       <- 32
options$priorLatentInterceptParam1         <- 0
options$priorLatentInterceptParam2         <- 10
options$priorThresholdParam1               <- 0
options$priorThresholdParam2               <- 1.5
options$priorResidualSdParam1              <- 1
options$priorResidualSdParam2              <- 0.5
options$priorLatentSdParam1                <- 1
options$priorLatentSdParam2                <- 0.5
options$priorCorrelationParam1             <- 1
options$priorCorrelationParam2             <- 1
options$setSeed <- TRUE
options$seed <- 1

set.seed(123)
results <- jaspTools::runAnalysis("BayesianSEM", testthat::test_path("poldem_grouped.csv"), options, makeTests = FALSE)

isMacOS <- Sys.info()[["sysname"]] == "Darwin"

expect_bsem_table <- function(table, expected) {
  expect_true(!is.null(table))
  expect_gt(length(table), 0L)

  if (isMacOS)
    jaspTools::expect_equal_tables(table, expected)
}

test_that("Factor Loadings traceplot exists", {
  plotName <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_traceplots"]][["collection"]][["modelContainer_traceplots_loadings"]][["data"]]
  expect_true(!is.null(plotName))
  expect_true(plotName %in% names(results[["state"]][["figures"]]))
})

test_that("Fit Indices table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_addfit"]][["collection"]][["modelContainer_addfit_fitTable_1"]][["data"]]
  expect_bsem_table(table,
                                 list(0.0977812449233765, "Bayesian RMSEA", 0.0441573130088842, 0.0980718607777259,
                                      0.0274811509445776, 0.151686965781034, 0.958556607896851, "Bayesian Gamma Hat",
                                      0.915347972685177, 0.960826387426461, 0.020590958806948, 0.993297051069999,
                                      0.921785473676437, "Bayesian Adj. Gamma Hat", 0.840239471656203,
                                      0.926069141633091, 0.0388605277682152, 0.98734978125762, 0.927065193919297,
                                      "Bayesian McDonald's Centrality", 0.850576234212444, 0.931137037900274,
                                      0.0363857835067295, 0.988260138432836, 0.970780848454299, "Bayesian CFI",
                                      0.94046568042853, 0.972540906924432, 0.0152027900038884, 0.997742950300803,
                                      0.966683624865785, "Bayesian TLI", 0.932101310997279, 0.968682997732147,
                                      0.017354446113696, 0.997425842494, 0.935775153033415, "Bayesian NFI",
                                      0.905336991298884, 0.937548961295833, 0.0145886865675074, 0.960277403014753
                                 ))
})

test_that("Posterior prediction omits Stan runtime state and preserves the cached fit", {
  fits <- Filter(function(x) is.list(x) && length(x) == 1L && inherits(x[[1]], "blavaan"),
                 results[["state"]][["other"]])
  expect_gt(length(fits), 0L)
  fit <- fits[[1]][[1]]
  stan <- fit@external[["mcmcout"]]
  runtime <- stan@.MISC
  keys <- ls(runtime, all.names = TRUE)

  prediction <- jaspSem:::.bsemPpmcFit(fit)
  draws <- prediction@external[["mcmcout"]]
  expect_false(identical(draws@.MISC, runtime))
  expect_false(exists("stan_fit_instance", envir = draws@.MISC, inherits = FALSE))
  expect_identical(draws@sim, stan@sim)
  expect_identical(fit@external[["mcmcout"]]@.MISC, runtime)
  expect_identical(ls(runtime, all.names = TRUE), keys)
})

test_that("The posterior predictive p-value is available and between zero and one", {
  fit <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_fittab"]]
  ppp <- fit[["data"]][[1]][["PPP"]]
  notes <- vapply(fit[["footnotes"]], `[[`, character(1), "text")
  expect_true(is.numeric(ppp) && length(ppp) == 1L && is.finite(ppp) && ppp >= 0 && ppp <= 1,
              info = paste(notes, collapse = "\n"))
})

test_that("Model Fit table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_fittab"]][["data"]]
  expect_bsem_table(table,
                                 list(1906.36346173569, 1905.83340954543, "Model 1", 75, 0.1425, 1905.62733904596,
                                      15, 15))
})

test_that("Factor Loadings table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_params"]][["collection"]][["modelContainer_params_ind"]][["data"]]
  expect_bsem_table(table,
                                 list(1, 1, 1, "", "ind60", "", "", "", "x1", 0, 1.9532168575293, 2.56517267860099,
                                      2.23915232240683, "", "ind60", 234.158080082042, "normal(0,10)",
                                      0.997693090997038, "x2", 0.160873314749524, 1.5402366210022,
                                      2.16807785385677, 1.84369511512563, "", "ind60", 351.43604433154,
                                      "normal(0,10)", 0.99911319228417, "x3", 0.154847216471292, 1,
                                      1, 1, "", "dem60", "", "", "", "y1", 0, 1.06838755727553, 2.00612389474236,
                                      1.49692306578284, "", "dem60", 142.215489654916, "normal(0,10)",
                                      1.01060758321359, "y2", 0.258672775324425, 0.774568619239911,
                                      1.58341442825733, 1.14647510898058, "", "dem60", 156.923984126535,
                                      "normal(0,10)", 1.01074724462383, "y3", 0.194020553612609, 1.10029865408536,
                                      2.0293567295824, 1.52279668471034, "", "dem60", 99.5268411607054,
                                      "normal(0,10)", 1.00731214698584, "y4", 0.244980052550673))
})

test_that("Factor Variances table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_params"]][["collection"]][["modelContainer_params_lvar"]][["data"]]
  expect_bsem_table(table,
                                 list(0.283932707489185, 0.664706603654407, 0.446681847345986, "", "ind60",
                                      332.538342458098, "gamma(1,0.5)[sd]", 1.00191626886132, 0.0950770068678501,
                                      1.71418079014573, 5.56841007837074, 3.41220758029049, "", "dem60",
                                      176.015603843345, "gamma(1,0.5)[sd]", 0.998115219997891, 1.02470540118021
                                 ))
})

test_that("Regression Coefficients table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_params"]][["collection"]][["modelContainer_params_reg"]][["data"]]
  expect_bsem_table(table,
                                 list(0.608355320401092, 2.08918040399425, 1.35613928209665, "", "dem60",
                                      112.582981008041, "normal(0,10)", 1.02054836443106, "ind60",
                                      0.362601909681302))
})

test_that("Residual Variances table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_params"]][["collection"]][["modelContainer_params_var"]][["data"]]
  expect_bsem_table(table,
                                 list(0.0537626650941761, 0.139315006891883, 0.0913901143044193, "",
                                      "x1", 173.961694715611, "gamma(1,0.5)[sd]", 0.999309053656452,
                                      0.022396773153692, 8.049983539546e-05, 0.277406757498406, 0.104709707889598,
                                      "", "x2", 91.8859157917485, "gamma(1,0.5)[sd]", 0.996733901172181,
                                      0.0776319924126817, 0.347110879560647, 0.714105472715479, 0.506376270388377,
                                      "", "x3", 281.326323691425, "gamma(1,0.5)[sd]", 0.998178951669858,
                                      0.10049671962408, 1.50320897034426, 3.95192676335891, 2.62279866493932,
                                      "", "y1", 186.254355714611, "gamma(1,0.5)[sd]", 0.995805413875161,
                                      0.60869791140341, 4.44861907764544, 9.83134046264562, 6.88746763454273,
                                      "", "y2", 598.086034133994, "gamma(1,0.5)[sd]", 0.998493854709131,
                                      1.42268927130471, 3.94234538925821, 8.08873898165505, 5.69624995761987,
                                      "", "y3", 448.458736442092, "gamma(1,0.5)[sd]", 0.995292366857604,
                                      1.08915436269113, 0.432834786721287, 3.9046922943355, 2.10977838773889,
                                      "", "y4", 138.510701182285, "gamma(1,0.5)[sd]", 0.997033530261236,
                                      0.860767407353457))
})



# Multigroup test: constrain loadings equal across groups, then release one loading
options$additionalFitMeasures       <- FALSE
options$posteriorPredictivePvalue   <- FALSE
options$convergenceDiagnostics      <- FALSE
options$tracePlots                  <- FALSE
options_mg_released_loading <- options
options_mg_released_loading$priorPredictivePlots     <- TRUE
options_mg_released_loading$priorPredictiveBurnin    <- 20L
options_mg_released_loading$priorPredictiveSamples   <- 50L
options_mg_released_loading$priorPredictiveReplicates <- 10L
options_mg_released_loading$group                 <- "group"
options_mg_released_loading$equalLoading          <- TRUE
options_mg_released_loading$additionalFitMeasures <- FALSE
options_mg_released_loading$freeParameters        <- list(modelOriginal = "ind60 =~ x2", columns = "x2")

# blavaan/Stan corrupts future.globals.method.default to NULL after the first MCMC run;
# reset it to the correct default before each subsequent run.
options("future.globals.method.default" = c("ordered", "dfs"))
set.seed(789)
results <- jaspTools::runAnalysis("BayesianSEM", testthat::test_path("poldem_grouped.csv"), options_mg_released_loading,
                                  makeTests = FALSE)

test_that("Model Fit table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_fittab"]][["data"]]
  expect_bsem_table(table,
                                 list(1881.32522055122, 1882.20127389458, "Model 1", 75, 1882.03059237359,
                                      26, 30))
})

test_that("Factor Loadings table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_params"]][["collection"]][["modelContainer_params_ind"]][["data"]]
  expect_bsem_table(table,
                                 list(1, 1, 1, 1, "", "ind60", "", "x1", 0, 2.0187451982173, 2.6240399552204,
                                      2.28454934540751, 1, "", "ind60", "normal(0,10)", "x2", 0.157731909136992,
                                      1.60238526900487, 2.2519794889017, 1.90212156515777, 1, ".p3.",
                                      "ind60", "normal(0,10)", "x3", 0.176424180962907, 1, 1, 1, 1,
                                      "", "dem60", "", "y1", 0, 1.22631886860213, 2.17386546821108,
                                      1.6411725419051, 1, ".p5.", "dem60", "normal(0,10)", "y2", 0.238928904485913,
                                      0.75418376271223, 1.47957008581177, 1.1028702249245, 1, ".p6.",
                                      "dem60", "normal(0,10)", "y3", 0.186245869844387, 1.22675988372089,
                                      1.93766716227724, 1.54326085137414, 1, ".p7.", "dem60", "normal(0,10)",
                                      "y4", 0.196657176039281, 1, 1, 1, 2, "", "ind60", "", "x1",
                                      0, 1.90788696995042, 2.94262248630884, 2.40612695405118, 2,
                                      "", "ind60", "normal(0,10)", "x2", 0.259912653204619, 1.60238526900487,
                                      2.2519794889017, 1.90212156515777, 2, ".p3.", "ind60", "", "x3",
                                      0.176424180962907, 1, 1, 1, 2, "", "dem60", "", "y1", 0, 1.22631886860213,
                                      2.17386546821108, 1.6411725419051, 2, ".p5.", "dem60", "", "y2",
                                      0.238928904485913, 0.75418376271223, 1.47957008581177, 1.1028702249245,
                                      2, ".p6.", "dem60", "", "y3", 0.186245869844387, 1.22675988372089,
                                      1.93766716227724, 1.54326085137414, 2, ".p7.", "dem60", "",
                                      "y4", 0.196657176039281))
})

test_that("Factor Variances table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_params"]][["collection"]][["modelContainer_params_lvar"]][["data"]]
  expect_bsem_table(table,
                                 list(0.252315347895461, 0.711065489854395, 0.442556791853438, 1, "",
                                      "ind60", "gamma(1,0.5)[sd]", 0.123327970575969, 1.36265611096552,
                                      5.07166468028354, 2.84439368096978, 1, "", "dem60", "gamma(1,0.5)[sd]",
                                      0.945393247703378, 0.186107751161238, 0.647923797397383, 0.34977159675042,
                                      2, "", "ind60", "gamma(1,0.5)[sd]", 0.10795111845038, 1.99938100275197,
                                      6.2981414205291, 3.73052581659, 2, "", "dem60", "gamma(1,0.5)[sd]",
                                      1.22430001797541))
})

test_that("Regression Coefficients table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_params"]][["collection"]][["modelContainer_params_reg"]][["data"]]
  expect_bsem_table(table,
                                 list(0.804264151935036, 2.72451401211712, 1.70033246756807, 1, "",
                                      "dem60", "normal(0,10)", "ind60", 0.463396456444412, -0.042703890140392,
                                      2.18124118541734, 0.990204584279713, 2, "", "dem60", "normal(0,10)",
                                      "ind60", 0.599136180300971))
})

test_that("Residual Variances table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_params"]][["collection"]][["modelContainer_params_var"]][["data"]]
  expect_bsem_table(table,
                                 list(0.031340125699617, 0.103461197039765, 0.0597237007744274, 1, "",
                                      "x1", "gamma(1,0.5)[sd]", 0.0178895486359223, 1.95925269844761e-05,
                                      0.186197764719793, 0.0441624918117041, 1, "", "x2", "gamma(1,0.5)[sd]",
                                      0.0538502951471386, 0.3367222705469, 0.874222489645218, 0.551002978304832,
                                      1, "", "x3", "gamma(1,0.5)[sd]", 0.135154633836422, 2.05408256447058,
                                      5.89755647692826, 3.58855643403319, 1, "", "y1", "gamma(1,0.5)[sd]",
                                      0.985325318586375, 3.05977481054924, 9.23286225779755, 5.35383088583362,
                                      1, "", "y2", "gamma(1,0.5)[sd]", 1.51666615924359, 3.65749234125426,
                                      10.930125789774, 6.23682318694169, 1, "", "y3", "gamma(1,0.5)[sd]",
                                      1.77366941909075, 3.44010303519335e-05, 1.74507948155232, 0.457620683319961,
                                      1, "", "y4", "gamma(1,0.5)[sd]", 0.526582724946732, 0.0437570684597088,
                                      0.177963912458444, 0.0979761770175269, 2, "", "x1", "gamma(1,0.5)[sd]",
                                      0.0328091834779875, 0.0100524822500044, 0.529707367741576, 0.212581342555664,
                                      2, "", "x2", "gamma(1,0.5)[sd]", 0.143022582329954, 0.269044475496772,
                                      0.905521587409968, 0.492837887925516, 2, "", "x3", "gamma(1,0.5)[sd]",
                                      0.148106690594019, 0.992137782074208, 3.79737686381855, 2.17301469570636,
                                      2, "", "y1", "gamma(1,0.5)[sd]", 0.755077660644045, 3.00534028528002,
                                      9.93243793408708, 5.96340689059146, 2, "", "y2", "gamma(1,0.5)[sd]",
                                      1.73349283093407, 4.1123768242048, 9.76672305837356, 6.42986726583934,
                                      2, "", "y3", "gamma(1,0.5)[sd]", 1.53477286204819, 1.12648808468416,
                                      6.11329923612775, 3.22516479093823, 2, "", "y4", "gamma(1,0.5)[sd]",
                                      1.31320879833285))
})

test_that("Multigroup prior predictive plots create separate group containers", {
  ppCont <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_priorPredictivePlots"]][["collection"]]

  expect_true("modelContainer_priorPredictivePlots_group1" %in% names(ppCont))
  expect_true("modelContainer_priorPredictivePlots_group2" %in% names(ppCont))

  group1Plot <- ppCont[["modelContainer_priorPredictivePlots_group1"]][["collection"]][["modelContainer_priorPredictivePlots_group1_plot"]][["data"]]
  group2Plot <- ppCont[["modelContainer_priorPredictivePlots_group2"]][["collection"]][["modelContainer_priorPredictivePlots_group2_plot"]][["data"]]

  expect_true(!is.null(group1Plot))
  expect_true(!is.null(group2Plot))
  expect_true(group1Plot %in% names(results[["state"]][["figures"]]))
  expect_true(group2Plot %in% names(results[["state"]][["figures"]]))
})

test_that("Prior predictive plot styling matches expectations", {
  ppCont   <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_priorPredictivePlots"]][["collection"]]
  plotName <- ppCont[["modelContainer_priorPredictivePlots_group1"]][["collection"]][["modelContainer_priorPredictivePlots_group1_plot"]][["data"]]
  plotObj  <- results[["state"]][["figures"]][[plotName]][["obj"]]

  expect_equal(plotObj$labels$y, "Density")
  expect_equal(plotObj$labels$x, "")
})



# Multi-model test: two models (one with regression, one without)
model_no_reg <- "
  ind60 =~ x1 + x2 + x3
  dem60 =~ y1 + y2 + y3 + y4
"

options_mm <- options
options_mm$additionalFitMeasures <- FALSE
options_mm$looComparison         <- TRUE
options_mm$models <- list(
  list(name = "Model 1", syntax = list(modelOriginal = model,        columns = c("x1", "x2", "x3", "y1", "y2", "y3", "y4"))),
  list(name = "Model 2", syntax = list(modelOriginal = model_no_reg, columns = c("x1", "x2", "x3", "y1", "y2", "y3", "y4")))
)

options("future.globals.method.default" = c("ordered", "dfs"))
set.seed(321)
results <- jaspTools::runAnalysis("BayesianSEM", testthat::test_path("poldem_grouped.csv"), options_mm,
                                     makeTests = FALSE)

test_that("Model Fit table adds LOO comparison for multiple models", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_fittab"]][["data"]]
  expect_equal(length(table), 2L)
  expect_true(all(vapply(table, function(row) all(c("Rank", "elpdDiff", "seDiff") %in% names(row)), TRUE)))

  ranks     <- vapply(table, function(row) row$Rank, integer(1))
  elpdDiffs <- vapply(table, function(row) row$elpdDiff, numeric(1))
  seDiffs   <- vapply(table, function(row) row$seDiff, numeric(1))

  expect_equal(sort(ranks), c(1L, 2L))

  bestRow  <- which(ranks == 1L)
  worseRow <- which(ranks == 2L)

  expect_length(bestRow, 1L)
  expect_length(worseRow, 1L)
  expect_equal(elpdDiffs[bestRow], 0)
  expect_equal(seDiffs[bestRow], 0)
  expect_lte(elpdDiffs[worseRow], 0)
  expect_true(is.finite(seDiffs[worseRow]))
  expect_gte(seDiffs[worseRow], 0)
})

test_that("Model Fit table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_fittab"]][["data"]]
  expect_bsem_table(table,
                                 list(1906.36346173569, 1905.83340954543, "Model 1", 75, 1, 1905.62733904596,
                                      0, 15, 15, 0, 1908.00800997856, 1907.12863445693, "Model 2",
                                      75, 2, 1907.00252475413, -0.642894015831216, 15, 15, 0.485106016309889
                                 ))
})

test_that("Factor Loadings table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_params"]][["collection"]][["modelContainer_params_Model 1"]][["collection"]][["modelContainer_params_Model 1_ind"]][["data"]]
  expect_bsem_table(table,
                                 list(1, 1, 1, "", "ind60", "", "x1", 0, 1.9532168575293, 2.56517267860099,
                                      2.23915232240683, "", "ind60", "normal(0,10)", "x2", 0.160873314749524,
                                      1.5402366210022, 2.16807785385677, 1.84369511512563, "", "ind60",
                                      "normal(0,10)", "x3", 0.154847216471292, 1, 1, 1, "", "dem60",
                                      "", "y1", 0, 1.06838755727553, 2.00612389474236, 1.49692306578284,
                                      "", "dem60", "normal(0,10)", "y2", 0.258672775324425, 0.774568619239911,
                                      1.58341442825733, 1.14647510898058, "", "dem60", "normal(0,10)",
                                      "y3", 0.194020553612609, 1.10029865408536, 2.0293567295824,
                                      1.52279668471034, "", "dem60", "normal(0,10)", "y4", 0.244980052550673
                                 ))
})

test_that("Factor Variances table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_params"]][["collection"]][["modelContainer_params_Model 1"]][["collection"]][["modelContainer_params_Model 1_lvar"]][["data"]]
  expect_bsem_table(table,
                                 list(0.283932707489185, 0.664706603654407, 0.446681847345986, "", "ind60",
                                      "gamma(1,0.5)[sd]", 0.0950770068678501, 1.71418079014573, 5.56841007837074,
                                      3.41220758029049, "", "dem60", "gamma(1,0.5)[sd]", 1.02470540118021
                                 ))
})

test_that("Regression Coefficients table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_params"]][["collection"]][["modelContainer_params_Model 1"]][["collection"]][["modelContainer_params_Model 1_reg"]][["data"]]
  expect_bsem_table(table,
                                 list(0.608355320401092, 2.08918040399425, 1.35613928209665, "", "dem60",
                                      "normal(0,10)", "ind60", 0.362601909681302))
})

test_that("Residual Variances table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_params"]][["collection"]][["modelContainer_params_Model 1"]][["collection"]][["modelContainer_params_Model 1_var"]][["data"]]
  expect_bsem_table(table,
                                 list(0.0537626650941761, 0.139315006891883, 0.0913901143044193, "",
                                      "x1", "gamma(1,0.5)[sd]", 0.022396773153692, 8.049983539546e-05,
                                      0.277406757498406, 0.104709707889598, "", "x2", "gamma(1,0.5)[sd]",
                                      0.0776319924126817, 0.347110879560647, 0.714105472715479, 0.506376270388377,
                                      "", "x3", "gamma(1,0.5)[sd]", 0.10049671962408, 1.50320897034426,
                                      3.95192676335891, 2.62279866493932, "", "y1", "gamma(1,0.5)[sd]",
                                      0.60869791140341, 4.44861907764544, 9.83134046264562, 6.88746763454273,
                                      "", "y2", "gamma(1,0.5)[sd]", 1.42268927130471, 3.94234538925821,
                                      8.08873898165505, 5.69624995761987, "", "y3", "gamma(1,0.5)[sd]",
                                      1.08915436269113, 0.432834786721287, 3.9046922943355, 2.10977838773889,
                                      "", "y4", "gamma(1,0.5)[sd]", 0.860767407353457))
})

test_that("Factor Loadings table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_params"]][["collection"]][["modelContainer_params_Model 2"]][["collection"]][["modelContainer_params_Model 2_ind"]][["data"]]
  expect_bsem_table(table,
                                 list(1, 1, 1, "", "ind60", "", "x1", 0, 1.96519068564153, 2.51673059616912,
                                      2.22745627318565, "", "ind60", "normal(0,10)", "x2", 0.147109264536351,
                                      1.52392573381841, 2.14033985258738, 1.83664770518682, "", "ind60",
                                      "normal(0,10)", "x3", 0.165151763792851, 1, 1, 1, "", "dem60",
                                      "", "y1", 0, 1.0914628169732, 2.01584566619698, 1.54522650863524,
                                      "", "dem60", "normal(0,10)", "y2", 0.244692844254203, 0.845114283621126,
                                      1.57775145985324, 1.16213045249259, "", "dem60", "normal(0,10)",
                                      "y3", 0.191840732689781, 1.14304702178927, 2.1012100225933,
                                      1.59967841227419, "", "dem60", "normal(0,10)", "y4", 0.254544832640968
                                 ))
})

test_that("Factor Covariances table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_params"]][["collection"]][["modelContainer_params_Model 2"]][["collection"]][["modelContainer_params_Model 2_lcov"]][["data"]]
  expect_bsem_table(table,
                                 list(0.278349696338848, 1.04975295035336, 0.598487745834573, "", "ind60 - dem60",
                                      "lkj_corr(1)", 0.199283825243998))
})

test_that("Factor Variances table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_params"]][["collection"]][["modelContainer_params_Model 2"]][["collection"]][["modelContainer_params_Model 2_lvar"]][["data"]]
  expect_bsem_table(table,
                                 list(0.303144015762355, 0.703077589685985, 0.462209301645044, "", "ind60",
                                      "gamma(1,0.5)[sd]", 0.103785215027818, 2.13184089890503, 6.65951675159269,
                                      3.95327378859623, "", "dem60", "gamma(1,0.5)[sd]", 1.15069819421129
                                 ))
})

test_that("Residual Variances table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_params"]][["collection"]][["modelContainer_params_Model 2"]][["collection"]][["modelContainer_params_Model 2_var"]][["data"]]
  expect_bsem_table(table,
                                 list(0.0494395895825296, 0.135638795976496, 0.0907033045381739, "",
                                      "x1", "gamma(1,0.5)[sd]", 0.0224170838077918, 0.00907833252556717,
                                      0.289710986087315, 0.112435158682542, "", "x2", "gamma(1,0.5)[sd]",
                                      0.0735661378454354, 0.337814332391283, 0.72121648559724, 0.504670906288005,
                                      "", "x3", "gamma(1,0.5)[sd]", 0.104252582418159, 1.52170064942189,
                                      4.20019273035171, 2.74205293975566, "", "y1", "gamma(1,0.5)[sd]",
                                      0.684940448197217, 4.59300415032351, 9.89943630594643, 6.87979883130566,
                                      "", "y2", "gamma(1,0.5)[sd]", 1.34858902968913, 3.7729627160678,
                                      8.36638015220564, 5.74414303407463, "", "y3", "gamma(1,0.5)[sd]",
                                      1.15205015243363, 0.0301222337991594, 4.03231453454266, 1.860334916366,
                                      "", "y4", "gamma(1,0.5)[sd]", 1.00210267084322))
})


# Standardized estimates
options_std <- options
options_std$additionalFitMeasures     <- FALSE
options_std$posteriorPredictivePvalue <- FALSE
options_std$tracePlots                <- FALSE
options_std$standardizedEstimate      <- TRUE
options_std$standardizedEstimateType  <- "all"

options("future.globals.method.default" = c("ordered", "dfs"))
set.seed(123)
results <- jaspTools::runAnalysis("BayesianSEM", testthat::test_path("poldem_grouped.csv"), options_std, makeTests = FALSE)

paramsTable <- function(results, key) {
  results[["results"]][["modelContainer"]][["collection"]][["modelContainer_params"]][["collection"]][[paste0("modelContainer_params_", key)]]
}

test_that("Standardized estimates are labelled as such", {
  fields <- paramsTable(results, "ind")[["schema"]][["fields"]]
  estField <- Filter(function(field) field[["name"]] == "est", fields)[[1]]
  expect_equal(estField[["title"]], "Std. Post. Mean")
})

test_that("Standardized Factor Loadings table results match", {
  expect_bsem_table(paramsTable(results, "ind")[["data"]],
                    list(0.84510152971091, 0.95384540499374, 0.908072969451243, "", "ind60", "", "x1", 0.0281520979681245,
                         0.93387931174328, 0.999983932628466, 0.976316535788499, "", "ind60", "normal(0,10)", "x2",
                         0.0182903742670975, 0.784078350589267, 0.919729553575754, 0.861395432706395, "", "ind60",
                         "normal(0,10)", "x3", 0.0356053832903462, 0.639743988281828, 0.885881141513434, 0.780893317170973,
                         "", "dem60", "", "y1", 0.062880793363245, 0.600762666872633, 0.84918637648785, 0.751768696986352,
                         "", "dem60", "normal(0,10)", "y2", 0.0635332606754398, 0.530127503896695, 0.81015312179111,
                         0.694006795691251, "", "dem60", "normal(0,10)", "y3", 0.0702010386639454, 0.805938626188143,
                         0.983361438627952, 0.901584280576855, "", "dem60", "normal(0,10)", "y4", 0.0447449457647949))
})

test_that("Standardized Regression Coefficients table results match", {
  expect_bsem_table(paramsTable(results, "reg")[["data"]],
                    list(0.212218981310153, 0.632351604639721, 0.438859741035181, "", "dem60", "normal(0,10)",
                         "ind60", 0.108036056836091))
})

test_that("Standardized loading and residual variance of an indicator add up to one in every draw", {
  loading  <- Filter(function(row) row[["rhs"]] == "x2", paramsTable(results, "ind")[["data"]])[[1]]
  residual <- Filter(function(row) row[["lhs"]] == "x2", paramsTable(results, "var")[["data"]])[[1]]
  nDraws   <- options_std$mcmcSamples * options_std$mcmcChains

  # E[residual] = 1 - E[loading^2], with the posterior SD based on nDraws - 1
  meanSquare <- loading[["est"]]^2 + loading[["se"]]^2 * (nDraws - 1) / nDraws
  expect_equal(residual[["est"]], 1 - meanSquare, tolerance = 1e-8)
})


# Standardized latent variables in a multigroup model
options_std_mg <- options_std
options_std_mg$standardizedEstimateType <- "latents"
options_std_mg$group                    <- "group"
options_std_mg$equalLoading             <- TRUE
options_std_mg$freeParameters           <- list(modelOriginal = "ind60 =~ x2", columns = "x2")

options("future.globals.method.default" = c("ordered", "dfs"))
set.seed(456)
results <- jaspTools::runAnalysis("BayesianSEM", testthat::test_path("poldem_grouped.csv"), options_std_mg,
                                  makeTests = FALSE)

test_that("Standardizing the latents gives each exogenous factor a variance of one in every group", {
  rows <- Filter(function(row) row[["lhs"]] == "ind60", paramsTable(results, "lvar")[["data"]])
  expect_length(rows, 2L)
  for (row in rows) {
    expect_equal(row[["est"]], 1, tolerance = 1e-8)
    expect_equal(row[["se"]],  0, tolerance = 1e-8)
  }
})

test_that("Standardizing the latents leaves the residual variances of the indicators unstandardized", {
  rows <- Filter(function(row) row[["lhs"]] == "y2", paramsTable(results, "var")[["data"]])
  expect_length(rows, 2L)
  for (row in rows)
    expect_gt(row[["est"]], 1) # with all variables standardized it cannot exceed 1
})

test_that("Standardized multigroup tables have no empty estimates", {
  for (key in c("ind", "reg", "lvar", "var")) {
    estimates <- vapply(paramsTable(results, key)[["data"]], function(row) as.numeric(row[["est"]]), numeric(1))
    expect_true(length(estimates) > 0L && all(is.finite(estimates)))
  }
})
