context("Moderated Non-Linear Factor Analysis")

# Curated tests of the MNLFA (estimated with MoFIA). Each test runs one configuration through the analysis form and
# records what JASP shows, as JASP's generated tests do. Data in tests/testthat/mnlfa/:
#   continuous.csv     2 factors x 4 continuous items (y1-y8), Age, Male (0/1), Region (south, north, east); N = 400
#   ordinal.csv        1 factor, 5 ordinal items (o1-o5, levels 1-4; level 3 never observed in o3), Age; N = 400
#   saved-0.97.1.jasp  an MNLFA saved by jaspSem 0.97.1 (the OpenMx version) on continuous.csv
# The recorded tables come from running these configurations (as jaspTools::makeTestsFromExamples() records them).
# When this file was written they were compared with independent fits (relative tolerance 1e-8): tests 1-5 and 7
# with hand-written MoFIA fits (n(par), -2LL, information criteria, model comparisons, every recorded parameter
# table), tests 8 and 9 with lavaan::cfa() per group (Age split at its median; the indicators regressed on Age within
# each group, by residuals or, for ordinal indicators, in the model). Test 6 checks the shown syntax against the fit table.

mnlfaData <- function(file) utils::read.csv(testthat::test_path("mnlfa", file))

mnlfaFactor <- function(k, indicators, type = "scale") {
  list(name = paste0("Factor", k), title = paste("Factor", k), indicators = indicators,
       indicators.types = rep(type, length(indicators)))
}

mnlfaModerator <- function(variable, square = FALSE, cube = FALSE) {
  list(variable = variable, moderatorSquaredEffect = square, moderatorCubicEffect = cube)
}

# The tests give every option and the moderation boxes themselves instead of taking them from the form, so that they
# do not depend on the jaspTools/jaspSyntax versions: the released jaspTools 0.20.1 reads the QML with a text parser
# (several defaults come out wrong, and the nested boxes are not built), and jaspSyntax 1.4.8 builds the factor rows
# of the boxes too late. The defaults are the form's (QML) defaults.
mnlfaDefaults <- function() {
  list(categoricalIndicatorLink = "logit", checkModelFitPerGroup = FALSE,
       errorCalculationMethod = "robustHuberWhite", factorScoreColumnPrefix = "FS_", factorScoreMethod = "eap",
       factorScoreModel = "", factorScoreSavedToData = FALSE, factorScoreStandardErrorSavedToData = FALSE,
       factorScoreStandardErrorColumnPostfix = "_SE",
       indicatorPreprocessing = "none", invarianceTestConfigural = FALSE, invarianceTestMetric = FALSE,
       invarianceTestScalar = FALSE, invarianceTestStrict = FALSE, invarianceTestCustom = FALSE,
       parameterEstimatesAlphaLevel = 0.05,
       parameterEstimatesFactorCovariances = FALSE, parameterEstimatesFactorMeans = FALSE,
       parameterEstimatesFactorVariance = FALSE, parameterEstimatesIntercepts = FALSE, parameterEstimatesLoadings = FALSE,
       parameterEstimatesResidualVariances = FALSE, plotHeight = 320L, plotWidth = 480L,
       residualCorrelationIndicator1 = "", residualCorrelationIndicator2 = "", residualCorrelationSign = "positive",
       showSyntax = FALSE, splitContinuousVariablesIntoGroups = 2L, syncAnalysisBox = TRUE, warnings = FALSE,
       moderatorInteractionTerms = list())
}

mnlfaModels <- c(invarianceTestConfigural = "Configural", invarianceTestMetric = "Metric", invarianceTestScalar = "Scalar",
                 invarianceTestStrict = "Strict", invarianceTestCustom = "Custom")

# The moderation boxes of the given models as the form presets them (defaultModeration() and getDefaultAnchors() in the
# QML). Configural: loadings and intercepts ticked; Metric: intercepts; Scalar and Strict: neither; each factor's anchor
# (its first indicator that loads on no other factor) never. Residual variances of continuous indicators ticked except
# in Strict (no row for ordinal indicators). Factor variances, means and, with two factors, their correlation ticked.
# Custom: nothing ticked. With Linear or Log-linear spacing (`spacing`), the Spacing rows of the ordinal indicators:
# ticked in Configural and Metric (anchors included), unticked otherwise.
presetModeration <- function(models, factors, spacing = FALSE) {
  items   <- lapply(factors, `[[`, "indicators")
  anchors <- character(0)
  for (f in seq_along(items)) {
    pure    <- Filter(function(i) !any(vapply(items[-f], function(other) i %in% other, TRUE)), items[[f]])
    anchors <- c(anchors, if (length(pure) > 0) pure[1] else setdiff(items[[f]], anchors)[1])
  }
  indicators <- unique(unlist(items))
  types      <- unlist(lapply(factors, function(f) stats::setNames(f[["indicators.types"]], f[["indicators"]])))
  scale      <- indicators[types[indicators] == "scale"]
  ordinal    <- indicators[types[indicators] == "ordinal"]
  names      <- vapply(factors, `[[`, "", "name")
  rows       <- function(values, ticked) {
    lapply(values, function(v) list(value = v, includeIndividualModeration = v %in% ticked, excludedModerators = "[]"))
  }
  parameter  <- function(key, label, rows) list(keyValue = key, keyLabel = label, moderationItemList = rows)
  lapply(intersect(names(mnlfaModels), models), function(model) {
    preset     <- model != "invarianceTestCustom"
    loadings   <- if (model == "invarianceTestConfigural") setdiff(indicators, anchors)
    intercepts <- if (model %in% c("invarianceTestConfigural", "invarianceTestMetric")) setdiff(indicators, anchors)
    residuals  <- if (preset && model != "invarianceTestStrict") scale
    gaps       <- if (model %in% c("invarianceTestConfigural", "invarianceTestMetric")) ordinal
    factorRows <- function(values) rows(values, if (preset) values)
    indicatorParameters <- list(parameter("loadings",   "Loadings",   rows(indicators, loadings)),
                                parameter("intercepts", "Intercepts", rows(indicators, intercepts)))
    if (length(scale) > 0)
      indicatorParameters <- c(indicatorParameters, list(parameter("residualVariances", "Residual variances", rows(scale, residuals))))
    if (spacing && length(ordinal) > 0)
      indicatorParameters <- c(indicatorParameters, list(parameter("thresholdSpacing", "Spacing", rows(ordinal, gaps))))
    factorParameters <- list(parameter("variances", "Variances", factorRows(names)), parameter("means", "Means", factorRows(names)))
    if (length(names) == 2)
      factorParameters <- c(factorParameters, list(parameter("covariances", "Correlations", factorRows(paste(names, collapse = ":")))))
    list(keyValue = model, keyLabel = mnlfaModels[[model]], moderationTypeList = list(
      list(keyValue = "indicators", keyLabel = "Indicators", moderationParameterList = indicatorParameters),
      list(keyValue = "factors",    keyLabel = "Factors",    moderationParameterList = factorParameters)))
  })
}

mnlfaOptions <- function(factors, moderators, moderatorTypes, models, ...) {
  options <- mnlfaDefaults()
  options$factors          <- factors
  options$moderators       <- moderators
  options$moderators.types <- moderatorTypes
  for (model in models)
    options[[model]] <- TRUE
  options$factorScoreModel                 <- intersect(names(mnlfaModels), models)[1]   # the form's first model
  extra   <- list(...)
  spacing <- !is.null(extra[["thresholdSpacing"]]) && !identical(extra[["thresholdSpacing"]], "constant")
  options$includeIndividualModerationsList <- presetModeration(models, factors, spacing)
  for (name in names(extra))
    options[[name]] <- extra[[name]]
  return(options)
}

# Two factors, Age with its square and cube, Male (0/1) and the interaction Age:Male.
continuousOptions <- function(models, ...) {
  items <- paste0("y", 1:8)
  mnlfaOptions(factors        = list(mnlfaFactor(1, items[1:4]), mnlfaFactor(2, items[5:8])),
               moderators     = list(mnlfaModerator("Age", square = TRUE, cube = TRUE), mnlfaModerator("Male")),
               moderatorTypes = c("scale", "scale"),
               models         = models,
               moderatorInteractionTerms = list(list(value = "Age:Male", moderatorInteractionTermsInclude = TRUE)),
               ...)
}

ordinalData <- function() {
  data <- mnlfaData("ordinal.csv")
  for (item in paste0("o", 1:5))
    data[[item]] <- ordered(data[[item]], levels = 1:4)
  return(data)
}

# The moderation boxes of a Custom model with one factor (Factor1): the ticked indicators and factor parameters.
customModel <- function(items, loadings, intercepts, means, variances) {
  rows      <- function(values, ticked) {
    lapply(values, function(v) list(value = v, includeIndividualModeration = v %in% ticked))
  }
  parameter <- function(key, label, rows) list(keyValue = key, keyLabel = label, moderationItemList = rows)
  list(list(keyValue = "invarianceTestCustom", keyLabel = "Custom", moderationTypeList = list(
    list(keyValue = "indicators", keyLabel = "Indicators", moderationParameterList = list(
      parameter("loadings",          "Loadings",           rows(items, loadings)),
      parameter("intercepts",        "Intercepts",         rows(items, intercepts)),
      parameter("residualVariances", "Residual variances", rows(items, character(0))))),
    list(keyValue = "factors", keyLabel = "Factors", moderationParameterList = list(
      parameter("variances", "Variances", rows("Factor1", if (variances) "Factor1")),
      parameter("means",     "Means",     rows("Factor1", if (means) "Factor1")))))))
}

# A plot request: one parameter of one indicator against Moderator 1, in one model.
plotRequest <- function(model, label, parameter, indicator, moderator) {
  request <- list(value = indicator, plotModerator1 = moderator, plotModerator2 = "", includePlot = TRUE)
  item  <- function(key) if (key == parameter) list(request) else list()
  entry <- function(key, label) list(keyValue = key, keyLabel = label, plotItemList = item(key))
  list(list(keyValue = model, keyLabel = label, plotTypeList = list(
    list(keyValue = "indicators", keyLabel = "Indicators", plotParameterList = list(
      entry("loadings", "Loadings"), entry("intercepts", "Intercepts"),
      entry("residualVariances", "Residual variances"))),
    list(keyValue = "factors", keyLabel = "Factors", plotParameterList = list(
      entry("variances", "Variances"), entry("means", "Means"), entry("covariances", "Correlations"))))))
}

runMnlfa <- function(dataset, options) {
  set.seed(1)
  jaspTools::runAnalysis("ModeratedNonLinearFactorAnalysis", dataset, options, view = FALSE, quiet = TRUE)
}

fitTable <- function(results) results[["results"]][["mofiaFitTable"]][["data"]]

fitTableNotes <- function(results) vapply(results[["results"]][["mofiaFitTable"]][["footnotes"]], `[[`, "", "text")

parameterTable <- function(results, model, type) {
  models    <- results[["results"]][["mofiaParameterContainer"]][["collection"]]
  container <- models[[paste0("mofiaParameterContainer_", model)]]
  container[["collection"]][[paste0("mofiaParameterContainer_", model, "_", type)]][["data"]]
}

firstPlot <- function(results, model) {
  container <- results[["results"]][["mofiaPlotContainer"]][["collection"]][[paste0("mofiaPlotContainer_", model)]]
  container[["collection"]][[1]]
}

test_that("Continuous items, Configural and Metric, default SEs: fit table, loadings, Configural against MoFIA", {
  data    <- mnlfaData("continuous.csv")
  options <- continuousOptions(c("invarianceTestConfigural", "invarianceTestMetric"), parameterEstimatesLoadings = TRUE)
  results <- runMnlfa(data, options)
  expect_identical(results[["status"]], "complete")
  jaspTools::expect_equal_tables(fitTable(results),
    list(6482.1855371198, 7080.905219186, "", "", "", 6182.1855371198,
        "Configural", 150, "", 6664.11324796318, 6604.94527586046, "",
        "", 6441.39848656829, 6920.37423222124, "Configural",
        30, 19.2129494484834, 6201.39848656829, "Metric", 120, 0.936374783964641,
        6545.48450807366, 6539.60627756081, 1.00223526630851, 19.1700991716742))
  expect_mnlfa_parameter_table(parameterTable(results, "invarianceTestMetric", "loadings"),
    list("Baseline", 0.877785178151725, "Factor 1", "y1", 0.762350894768247,
        3.10635767837288e-50, 0.0588961247727043, 0.993219461535203,
        14.9039547430214, "Baseline", 0.868960823477008, "Factor 1",
        "y2", 0.764293416764468, 1.56371695120473e-59, 0.0534027194061437,
        0.973628230189547, 16.2718459497971, "Baseline", 0.838215605597909,
        "Factor 1", "y3", 0.725944467787092, 1.72787989131743e-48, 0.057282245335321,
        0.950486743408725, 14.6330787260718, "Baseline", 0.898891575086574,
        "Factor 1", "y4", 0.776707299687082, 3.92062262658198e-47, 0.0623400615334087,
        1.02107585048607, 14.4191640652271, "Baseline", 0.671650590329338,
        "Factor 2", "y5", 0.574744025027754, 4.96036056681822e-42, 0.0494430336812161,
        0.768557155630923, 13.5843321156182, "Baseline", 0.634900209145341,
        "Factor 2", "y6", 0.547519964595118, 5.09964444241114e-46, 0.0445825766388907,
        0.722280453695563, 14.240994061153, "Baseline", 0.72300392299806,
        "Factor 2", "y7", 0.623744121225652, 3.07546626860129e-46, 0.050643686595956,
        0.822263724770467, 14.2762893382211, "Baseline", 0.666349815787348,
        "Factor 2", "y8", 0.576518949989857, 6.89150209995187e-48, 0.0458329165770725,
        0.756180681584838, 14.5386736335406))
  # nothing to report: the Model Specification section stays empty and untitled
  expect_identical(results[["results"]][["mofiaContainer"]][["title"]], "")

  # The Configural model written directly with MoFIA, not through JASP: as in JASP's Configural preset, the first
  # indicator of each factor (y1, y5) keeps its loading and intercept unmoderated and everything else is moderated.
  # It must give the -2LL and number of parameters of the fit table's Configural row.
  items <- paste0("y", 1:8)
  free  <- setdiff(items, c("y1", "y5"))
  model <- MoFIA::mofia_model(data[, c(items, "Age", "Male")],
                              items          = items,
                              loadings       = list(Factor1 = items[1:4], Factor2 = items[5:8]),
                              moderators     = ~ Age + Male + I(Age^2) + I(Age^3) + Age:Male,
                              standardize    = TRUE,
                              continuous     = items,
                              loading_moderation   = free,
                              threshold_moderation = free,
                              resvar_moderation    = items,
                              mean_moderation      = list(Factor1 = TRUE, Factor2 = TRUE),
                              var_moderation       = list(Factor1 = TRUE, Factor2 = TRUE),
                              cor_moderation       = TRUE,
                              identification = "variance",
                              cov_param      = "fisherz",
                              sparse         = 5)
  fit        <- MoFIA::mofia(model, link = "logit")
  rows       <- fitTable(results)
  configural <- rows[[which(vapply(rows, `[[`, "", "model") == "Configural")]]
  expect_equal(configural[["minus2LL"]], -2 * fit[["loglik"]], tolerance = 1e-8)
  expect_identical(as.integer(configural[["npar"]]), as.integer(fit[["npar"]]))
})

test_that("Continuous items, the other two standard-error choices: same estimates, own standard errors and tests", {
  data     <- mnlfaData("continuous.csv")
  models   <- c("invarianceTestConfigural", "invarianceTestMetric")
  reduced  <- runMnlfa(data, continuousOptions(models, parameterEstimatesLoadings = TRUE,
                                               errorCalculationMethod = "robustHuberWhiteReducedInformation"))
  standard <- runMnlfa(data, continuousOptions(models, parameterEstimatesLoadings = TRUE,
                                               errorCalculationMethod = "standard"))
  jaspTools::expect_equal_tables(fitTable(reduced),
    list(6482.1855371198, 7080.905219186, "", "", "", 6182.1855371198,
        "Configural", 150, "", 6664.11324796318, 6604.94527586046, "",
        "", 6441.39848656829, 6920.37423222124, "Configural",
        30, 19.2129494484834, 6201.39848656829, "Metric", 120, 0.932261390958454,
        6545.48450807366, 6539.60627756081, 0.99266232498308, 19.3549699277757))
  expect_mnlfa_parameter_table(parameterTable(reduced, "invarianceTestMetric", "loadings"),
    list("Baseline", 0.877785178151725, "Factor 1", "y1", 0.762817384132897,
        1.25396447949199e-50, 0.0586581156213479, 0.992752972170553,
        14.9644285169002, "Baseline", 0.868960823477008, "Factor 1",
        "y2", 0.765075300909354, 2.09996523519245e-60, 0.0530037915936666,
        0.972846346044661, 16.3943143943091, "Baseline", 0.838215605597909,
        "Factor 1", "y3", 0.726952915840693, 2.43748767749842e-49, 0.0567677215677644,
        0.949478295355125, 14.7657080898926, "Baseline", 0.898891575086574,
        "Factor 1", "y4", 0.778083206463525, 3.58293949901163e-48, 0.0616380553805937,
        1.01969994370962, 14.5833863436513, "Baseline", 0.671650590329338,
        "Factor 2", "y5", 0.574647890934335, 5.96107330179902e-42, 0.0494920825893479,
        0.768653289724342, 13.5708694237469, "Baseline", 0.634900209145341,
        "Factor 2", "y6", 0.546839257606706, 2.44951854267292e-45, 0.0449298825046013,
        0.722961160683975, 14.130911850934, "Baseline", 0.72300392299806,
        "Factor 2", "y7", 0.622790901328298, 2.13777862300205e-45, 0.0511300322149944,
        0.823216944667821, 14.1404941807573, "Baseline", 0.666349815787348,
        "Factor 2", "y8", 0.575619366594657, 5.60090620099372e-47, 0.0462918961309292,
        0.757080264980038, 14.3945241279961))
  jaspTools::expect_equal_tables(fitTable(standard),
    list(6482.1855371198, 7080.905219186, "", "", "", 6182.1855371198,
        "Configural", 150, "", 6664.11324796318, 6604.94527586046, "",
        "", 6441.39848656829, 6920.37423222124, "Configural",
        30, 19.2129494484834, 6201.39848656829, "Metric", 120, 0.935436699670949,
        6545.48450807366, 6539.60627756081, "", 19.2129494484834))
  expect_mnlfa_parameter_table(parameterTable(standard, "invarianceTestMetric", "loadings"),
    list("Baseline", 0.877785178151725, "Factor 1", "y1", 0.74994384734715,
        2.78092154025675e-41, 0.0652263673276503, 1.0056265089563, 13.4575205413842,
        "Baseline", 0.868960823477008, "Factor 1", "y2", 0.744445719969096,
        1.37203308574879e-42, 0.0635292814001027, 0.993475926984919,
        13.6781151041888, "Baseline", 0.838215605597909, "Factor 1",
        "y3", 0.717623398856809, 2.90826531328289e-42, 0.0615277666795489,
        0.958807812339008, 13.6233712165035, "Baseline", 0.898891575086574,
        "Factor 1", "y4", 0.768394963985379, 1.54905171693648e-41, 0.0665811270668926,
        1.02938818618777, 13.5006962886567, "Baseline", 0.671650590329338,
        "Factor 2", "y5", 0.565977987662411, 1.27381715028261e-35, 0.0539155839089182,
        0.777323192996265, 12.4574481371469, "Baseline", 0.634900209145341,
        "Factor 2", "y6", 0.532898919269794, 3.12106175133313e-34, 0.0520424307181763,
        0.736901499020887, 12.1996647809072, "Baseline", 0.72300392299806,
        "Factor 2", "y7", 0.61320716875594, 4.15158617041138e-38, 0.0560197815409785,
        0.832800677240179, 12.9062253209463, "Baseline", 0.666349815787348,
        "Factor 2", "y8", 0.563757141716259, 4.01990222822087e-37, 0.0523441628929545,
        0.768942489858436, 12.7301647205641))
  estimates <- function(results) {
    vapply(parameterTable(results, "invarianceTestMetric", "loadings"), `[[`, 0, "estimate")
  }
  expect_equal(estimates(reduced), estimates(standard), tolerance = 1e-10)
})

test_that("Ordinal items with the probit link: fit table, thresholds and a threshold plot", {
  options <- mnlfaOptions(factors        = list(mnlfaFactor(1, paste0("o", 1:5), type = "ordinal")),
                          moderators     = list(mnlfaModerator("Age")),
                          moderatorTypes = "scale",
                          models         = c("invarianceTestConfigural", "invarianceTestScalar"),
                          categoricalIndicatorLink     = "probit",
                          parameterEstimatesIntercepts = TRUE,
                          plotModelList  = plotRequest(model = "invarianceTestConfigural", label = "Configural",
                                                       parameter = "intercepts", indicator = "o2", moderator = "Age"))
  results <- runMnlfa(ordinalData(), options)
  fit <- fitTable(results)
  # Small platform differences in the robust scaling factor and p-value can cross rounding boundaries.
  comparison <- fit[[2]]
  referenceScaling <- 0.997048270968194
  referenceP <- 0.805264603418458
  # Allow half a unit at four decimal places. CI differences reached 0.000033.
  expect_lte(abs(comparison[["scalingFactor"]] - referenceScaling), 5e-5)
  statistic <- comparison[["deltaMinus2LL"]] / comparison[["scalingFactor"]]
  expect_equal(comparison[["statistic"]], statistic, tolerance = 1e-10)
  expect_equal(comparison[["p"]], stats::pchisq(statistic, comparison[["deltaDf"]], lower.tail = FALSE), tolerance = 1e-10)
  expect_equal(comparison[["p"]], referenceP, tolerance = 5e-5)
  fit[[2]][["scalingFactor"]] <- referenceScaling
  fit[[2]][["p"]] <- referenceP
  jaspTools::expect_equal_tables(fit,
    list(1, 2746.38168616274, 2862.13415802887, "", "", "", 2688.38168616274,
        "Configural", 29, "", 2751.08438886544, 2770.1152356526, "",
        "", 1, 2734.90980406183, 2818.7305595511, "Configural",
        8, 4.5281178990881, 2692.90980406183, "Scalar", 21, referenceP,
        2737.35424850627, 2752.09616748552, referenceScaling, 4.54152324509928))
  expect_mnlfa_parameter_table(parameterTable(results, "invarianceTestScalar", "intercepts"),
    list("Threshold (1 | 2)", -4.1150871898388, "o1", -5.3074645487549,
        1.3409148216237e-11, 0.608366974251271, -2.9227098309227, -6.76415282881409,
        "Threshold (2 | 3)", 0.452355971390693, "o1", -0.160417698131931,
        0.147934446365912, 0.312645372239543, 1.06512964091332, 1.44686603914964,
        "Threshold (3 | 4)", 4.782481330233, "o1", 3.34408592220843,
        7.1904329636462e-11, 0.733888693552763, 6.22087673825757, 6.51663034496547,
        "Threshold (1 | 2)", -4.14515805168092, "o2", -5.19909872597158,
        1.27249487037086e-14, 0.537734714823337, -3.09121737739026,
        -7.70855579417583, "Threshold (2 | 3)", 0.366696775527957,
        "o2", -0.224041455439156, 0.223743335374132, 0.301402594959285,
        0.95743500649507, 1.21663443401173, "Threshold (3 | 4)", 5.00265876382381,
        "o2", 3.85358188190246, 1.42645797194023e-17, 0.586274488197295,
        6.15173564574516, 8.53296342333816, "Threshold (1 | 2)", -3.01711919744457,
        "o3", -3.6951916462807, 2.75844759253943e-18, 0.345961688166046,
        -2.33904674860845, -8.72096333394145, "Threshold (2 | 4)",
        0.339472977966687, "o3", -0.0894326442202489, 0.120833426474386,
        0.218833420190416, 0.768378600153623, 1.55128488907817, "Threshold (1 | 2)",
        -3.27042545253033, "o4", -4.05799948049684, 3.9917879235283e-16,
        0.401830867392865, -2.48285142456383, -8.13881092248912, "Threshold (2 | 3)",
        0.633159065548613, "o4", 0.133902314322305, 0.0129321320302582,
        0.254727512936147, 1.13241581677492, 2.48563281700681, "Threshold (3 | 4)",
        3.72852613004435, "o4", 2.91678395906837, 2.2046677047364e-19,
        0.414161779185178, 4.54026830102033, 9.00258381490405, "Threshold (1 | 2)",
        -3.81711351758975, "o5", -4.67913755449333, 3.99677603342652e-18,
        0.439816263820721, -2.95508948068617, -8.6788821414428, "Threshold (2 | 3)",
        0.507575285262227, "o5", 0.00734716901619614, 0.0467286689342316,
        0.255223116440795, 1.00780340150826, 1.98875122418612, "Threshold (3 | 4)",
        3.9773344976005, "o5", 3.09324393619398, 1.17086339167188e-18,
        0.451074901569679, 4.86142505900702, 8.81745910437473),
    tolerance = 5e-4)
  plot <- firstPlot(results, "invarianceTestConfigural")
  expect_identical(plot[["status"]], "complete")
  expect_identical(plot[["title"]], "Intercepts: o2")
  expect_s3_class(results[["state"]][["figures"]][[plot[["data"]]]][["obj"]], "ggplot")
})

test_that("Threshold spacing: the Spacing settings choose the gaps, Configural and Metric free those of every ordinal indicator", {
  data <- ordinalData()
  data$Male <- mnlfaData("continuous.csv")$Male
  items  <- paste0("o", 1:5)
  models <- c("invarianceTestConfigural", "invarianceTestMetric", "invarianceTestScalar")
  for (spacing in c("linear", "loglinear")) {
    options <- mnlfaOptions(factors          = list(mnlfaFactor(1, items, type = "ordinal")),
                            moderators       = list(mnlfaModerator("Age"), mnlfaModerator("Male")),
                            moderatorTypes   = c("scale", "scale"),
                            models           = models,
                            thresholdSpacing = spacing)
    # Metric: untick Age for the gaps of o2 (Spacing is the third indicator tab).
    metric <- options$includeIndividualModerationsList[[2]]$moderationTypeList[[1]]
    metric$moderationParameterList[[3]]$moderationItemList[[2]]$excludedModerators <- '["Age"]'
    options$includeIndividualModerationsList[[2]]$moderationTypeList[[1]] <- metric
    spec     <- jaspSem:::.mnlfaReadSpec(options, decode = identity)
    prepared <- jaspSem:::.mnlfaPrepareData(spec, data)
    gaps     <- function(key) do.call(MoFIA::mofia_model, jaspSem:::.mnlfaModelArgs(spec, prepared, key))$spacing_mod
    # o1 is the anchor: its loading and average threshold are invariant, its gaps are not.
    expect_true(all(gaps("invarianceTestConfigural")))
    expect_identical(gaps("invarianceTestMetric")[, "Age"], c(o1 = TRUE, o2 = FALSE, o3 = TRUE, o4 = TRUE, o5 = TRUE))
    expect_true(all(gaps("invarianceTestMetric")[, "Male"]))
    expect_false(any(gaps("invarianceTestScalar")))
  }
  # Constant spacing ignores Spacing settings; Linear spacing without them is refused.
  options$thresholdSpacing <- "constant"
  expect_length(unlist(lapply(jaspSem:::.mnlfaReadSpec(options, decode = identity)$models, `[[`, "errors")), 0)
  options <- mnlfaOptions(factors = list(mnlfaFactor(1, items, type = "ordinal")), moderators = list(mnlfaModerator("Age")),
                          moderatorTypes = "scale", models = "invarianceTestMetric")
  options$thresholdSpacing <- "linear"
  errors <- jaspSem:::.mnlfaReadSpec(options, decode = identity)$models$invarianceTestMetric$errors
  expect_true(any(grepl("threshold spacing", errors, fixed = TRUE)))
})

test_that("Threshold spacing: Metric fits the same whichever indicator is the anchor (all gaps free)", {
  # Metric moves only the average thresholds and the factor mean, so another anchor is a reparameterization. (Configural
  # is not anchor-invariant in general: linear loading moderation with a log-linear factor variance.)
  data  <- ordinalData()
  items <- paste0("o", 1:5)
  fit   <- function(order) {
    options <- mnlfaOptions(factors = list(mnlfaFactor(1, order, type = "ordinal")), moderators = list(mnlfaModerator("Age")),
                            moderatorTypes = "scale", models = "invarianceTestMetric", thresholdSpacing = "linear")
    value <- fitTable(runMnlfa(data, options))[[1]][["minus2LL"]]
    expect_true(is.numeric(value) && length(value) == 1L && is.finite(value))
    value
  }
  expect_equal(fit(items), fit(c("o3", setdiff(items, "o3"))), tolerance = 1e-6)
})

test_that("Nominal moderator and missing moderator values: cases excluded with a note, dummy-coded effects", {
  data <- mnlfaData("continuous.csv")
  data$Region <- factor(data$Region, levels = c("south", "north", "east"))
  data$Age[c(3, 17)] <- NA
  data$Region[5]     <- NA
  options <- mnlfaOptions(factors        = list(mnlfaFactor(1, paste0("y", 1:4)), mnlfaFactor(2, paste0("y", 5:8))),
                          moderators     = list(mnlfaModerator("Age"), mnlfaModerator("Region")),
                          moderatorTypes = c("scale", "nominal"),
                          models         = "invarianceTestScalar",
                          parameterEstimatesFactorMeans = TRUE)
  results <- runMnlfa(data, options)
  jaspTools::expect_equal_tables(fitTable(results),
    list(6351.60508420933, 6606.57700617331, 6223.60508420933,
        "Scalar", 64, 6376.66532517319, 6403.50316974801))
  jaspTools::expect_equal_tables(parameterTable(results, "invarianceTestScalar", "factorMeans"),
    list("Baseline", 0, "Factor 1", "", "", "", "", "", "Age", 0.101873902825831,
        "Factor 1", -0.00292031570678503, 0.0567351897381743, 0.0534674205032439,
        0.206668121358448, 1.90534538354344, "Region (north)", -0.00213563334877999,
        "Factor 1", -0.251208993034617, 0.986591903539077, 0.127080579873148,
        0.246937726337057, -0.0168053478423829, "Region (east)", -0.0458687062093067,
        "Factor 1", -0.31024849332344, 0.733822675509139, 0.134890125124506,
        0.218511080904826, -0.340044952638075, "Baseline", 0, "Factor 2",
        "", "", "", "", "", "Age", -0.218604786418627, "Factor 2", -0.326420547461903,
        7.06819686128101e-05, 0.0550090521528525, -0.11078902537535,
        -3.97397842469988, "Region (north)", 0.147997380626658, "Factor 2",
        -0.0967397487987243, 0.235926928651426, 0.124868176841941, 0.39273451005204,
        1.18522897002007, "Region (east)", 0.0321675285201875, "Factor 2",
        -0.246171865148065, 0.820803270040769, 0.142012504241791, 0.31050692218844,
        0.226511944789164))
  note <- results[["results"]][["mofiaContainer"]][["collection"]][["mofiaContainer_dataNotes"]][["rawtext"]]
  expect_identical(note, paste("3 cases were excluded: 3 with a missing moderator value and 0 without any observed",
                               "indicator."))
})

test_that("Custom model: the ticked boxes are fitted; a model that is not identified is refused with the reason", {
  data   <- mnlfaData("continuous.csv")
  items  <- paste0("y", 1:4)
  custom <- function(boxes) {
    mnlfaOptions(factors = list(mnlfaFactor(1, items)), moderators = list(mnlfaModerator("Age")),
                 moderatorTypes = "scale", models = "invarianceTestCustom",
                 includeIndividualModerationsList = boxes, parameterEstimatesLoadings = TRUE)
  }
  fitted <- runMnlfa(data, custom(customModel(items, loadings = "y2", intercepts = "y3", means = TRUE,
                                              variances = TRUE)))
  jaspTools::expect_equal_tables(fitTable(fitted),
    list(3241.21488059776, 3305.07831335149, 3209.21488059776,
        "Custom", 16, 3242.63524613301, 3254.3092527301))
  jaspTools::expect_equal_tables(parameterTable(fitted, "invarianceTestCustom", "loadings"),
    list("Baseline", 0.812634741136868, "Factor 1", "y1", 0.738589862902537,
        1.2443132851639e-102, 0.0377786932915032, 0.886679619371199,
        21.5103983313165, "Baseline", 0.799748166358896, "Factor 1",
        "y2", 0.7314586248531, 1.36245746896124e-116, 0.0348422430434719,
        0.868037707864692, 22.953406454374, "Age", 0.00592804543849329,
        "Factor 1", "y2", -0.0505020521437479, 0.836871815240739, 0.0287913951620308,
        0.0623581430207345, 0.205896428607635, "Baseline", 0.767680204217958,
        "Factor 1", "y3", 0.695402638617284, 3.0155846400926e-96, 0.0368769866032186,
        0.839957769818633, 20.8173247038291, "Baseline", 0.841896350685597,
        "Factor 1", "y4", 0.767267674706831, 2.49797081152877e-108,
        0.0380765547568361, 0.916525026664363, 22.1106230871491))
  # the factor mean and the intercepts of all its indicators moderated: no anchor, so JASP does not fit the model
  refused <- runMnlfa(data, custom(customModel(items, loadings = character(0), intercepts = items, means = TRUE,
                                               variances = FALSE)))
  jaspTools::expect_equal_tables(fitTable(refused),
    list(0, "", "", "", "Custom", "", "", ""))
  reason <- paste("Model Custom is not identified: the mean of factor 'Factor 1' and the intercepts or thresholds",
                  "of all its indicators depend on the moderators (Age), and a shift of the mean is offset exactly by",
                  "shifts of the intercepts or thresholds. Keep at least one anchor indicator (leave its intercepts",
                  "unchecked) or uncheck the factor mean.")
  expect_true(reason %in% fitTableNotes(refused))
})

test_that("Show syntax: the shown code refits the model outside JASP with the same -2LL and number of parameters", {
  data    <- mnlfaData("continuous.csv")
  results <- runMnlfa(data, continuousOptions("invarianceTestConfigural", showSyntax = TRUE))
  syntax  <- results[["results"]][["mofiaSyntaxContainer"]][["collection"]]
  html    <- syntax[["mofiaSyntaxContainer_invarianceTestConfiguralSyntax"]][["rawtext"]]
  code    <- gsub("&amp;", "&", gsub("&gt;", ">", gsub("&lt;", "<", html, fixed = TRUE), fixed = TRUE), fixed = TRUE)
  env     <- new.env()
  env$data        <- data
  env$library     <- function(...) invisible(NULL)   # the code starts with library(MoFIA); use its namespace instead
  env$mofia_model <- MoFIA::mofia_model
  env$mofia       <- MoFIA::mofia
  eval(parse(text = code), envir = env)
  row <- fitTable(results)[[1]]
  expect_equal(-2 * env$fit_configural$loglik, row$minus2LL, tolerance = 1e-8)
  expect_identical(as.integer(env$fit_configural$npar), as.integer(row$npar))
})

test_that("An analysis saved with jaspSem 0.97.1 (OpenMx) opens and is refitted with MoFIA, its plot included", {
  jaspFile <- testthat::test_path("mnlfa", "saved-0.97.1.jasp")
  options  <- jaspTools::analysisOptions(jaspFile)
  # jaspTools reads the saved options directly, bypassing the 0.98.0.2 removal in Upgrades.qml.
  options[["addGroupVariableToData"]] <- NULL
  dataset  <- jaspTools::extractDatasetFromJASPFile(jaspFile)
  results  <- runMnlfa(dataset, options)
  expect_identical(results[["status"]], "complete")
  jaspTools::expect_equal_tables(fitTable(results),
    list(3308.66373021817, 3596.04917760995, "", "", "", 3164.66373021817,
        "Configural", 72, "", 3340.810519209, 3367.58840481369, "",
        "", 2, 3287.3230038381, 3514.83648302325, "", "", "", 3173.3230038381,
        "Metric", 57, "", 3306.65633717143, 3333.97170455955, "", ""))
  expect_mnlfa_parameter_table(parameterTable(results, "invarianceTestMetric", "loadings"),
    list("Baseline", 0.817627218680242, "Factor 1", "y1", 0.690817965810937,
        1.31580129653777e-36, 0.0646997872764803, 0.944436471549546,
        12.6372474021637, "Baseline", 0.814642047972873, "Factor 1",
        "y2", 0.696200990329669, 2.03153594079278e-41, 0.0604302214619513,
        0.933083105616077, 13.480705982284, "Baseline", 0.783191601227985,
        "Factor 1", "y3", 0.65835146262077, 9.52378132435128e-35, 0.0636951186817402,
        0.9080317398352, 12.2959438248524, "Baseline", 0.852410864595947,
        "Factor 1", "y4", 0.728711054648522, 1.4406463390802e-41, 0.063113307654198,
        0.976110674543371, 13.506040109106))
  plot <- firstPlot(results, "invarianceTestConfigural")
  expect_identical(plot[["status"]], "complete")
  expect_identical(plot[["title"]], "Loadings: y2")
})

test_that("Fit per group: Age split at its median and detrended within groups; largest residual correlations", {
  options <- mnlfaOptions(factors        = list(mnlfaFactor(1, paste0("y", 1:4)), mnlfaFactor(2, paste0("y", 5:8))),
                          moderators     = list(mnlfaModerator("Age"), mnlfaModerator("Male")),
                          moderatorTypes = c("scale", "scale"),
                          models         = "invarianceTestScalar",
                          checkModelFitPerGroup = TRUE)
  results <- runMnlfa(mnlfaData("continuous.csv"), options)
  group   <- results[["results"]][["groupContainer"]][["collection"]]
  table   <- group[["groupContainer_checkModelFitPerGroupTable"]]
  jaspTools::expect_equal_tables(table[["data"]],
    list(106, 1, 18.4808331249279, 19, "Age_nominal_1:Male_nominal_1",
         0.490564489300046, 0, 0.0542398021602024, 97, 0.999592178776421,
         19.1785100175255, 19, "Age_nominal_1:Male_nominal_2", 0.445439397728333,
         0.00984166614859129, 0.0415380386614024, 108, 0.994889733683571,
         21.8929444609047, 19, "Age_nominal_2:Male_nominal_1", 0.289616623895553,
         0.0375475297289315, 0.0434361073495511, 89, 0.996904903168108,
         20.4610066991007, 19, "Age_nominal_2:Male_nominal_2", 0.367331553036754,
         0.0293937028772388, 0.0429539209183725))
  notes <- vapply(table[["footnotes"]], `[[`, "", "text")
  expect_true("Age was split at its median (46); group 1 has the lower values." %in% notes)
  jaspTools::expect_equal_tables(group[["groupContainer_largestResidualTable"]][["data"]],
    list("y5", "y1", "Age_nominal_1:Male_nominal_1", 0.190356194366256,
         "y5", "y2", "Age_nominal_1:Male_nominal_1", 0.113267814546657,
         "y6", "y3", "Age_nominal_1:Male_nominal_1", -0.0957998932318255,
         "y8", "y1", "Age_nominal_1:Male_nominal_2", -0.103532528692767,
         "y8", "y4", "Age_nominal_1:Male_nominal_2", -0.0979213197962018,
         "y7", "y3", "Age_nominal_1:Male_nominal_2", 0.0929828108136405,
         "y5", "y3", "Age_nominal_2:Male_nominal_1", -0.162823878463298,
         "y7", "y1", "Age_nominal_2:Male_nominal_1", 0.097780279506477,
         "y5", "y1", "Age_nominal_2:Male_nominal_1", -0.080680050941366,
         "y5", "y1", "Age_nominal_2:Male_nominal_2", 0.157996444049891,
         "y7", "y4", "Age_nominal_2:Male_nominal_2", -0.116256903061969,
         "y8", "y1", "Age_nominal_2:Male_nominal_2", 0.084665353402677))
})

test_that("Fit per group with ordinal items: WLSMV with the regression on Age in the model, RMSEA and CFI empty", {
  items <- paste0("o", 1:5)
  data <- ordinalData()
  options <- mnlfaOptions(factors        = list(mnlfaFactor(1, items, type = "ordinal")),
                          moderators     = list(mnlfaModerator("Age")),
                          moderatorTypes = "scale",
                          models         = character(0),
                          checkModelFitPerGroup = TRUE)
  results <- runMnlfa(data, options)
  table   <- results[["results"]][["groupContainer"]][["collection"]][["groupContainer_checkModelFitPerGroupTable"]]

  # SRMR differs between lavaan versions for ordinal fits with covariates.
  groupData <- split(data, data$Age > stats::median(data$Age))
  referenceModel <- "Factor1 =~ o1 + o2 + o3 + o4 + o5\no1 + o2 + o3 + o4 + o5 ~ Age"
  referenceSrmr <- vapply(groupData, function(group) {
    fit <- lavaan::cfa(referenceModel, data = group, ordered = items, estimator = "WLSMV")
    lavaan::fitMeasures(fit, "srmr")[["srmr"]]
  }, numeric(1L))

  jaspTools::expect_equal_tables(table[["data"]],
    list(2, 2, 201, "", 3.87866153046427, 5, "Age_nominal_1", 0.567014798566186,
         "", referenceSrmr[[1]], 2, 2, 199, "", 1.57970033479403, 5,
         "Age_nominal_2", 0.903693210819401, "", referenceSrmr[[2]]))
  notes <- vapply(table[["footnotes"]], `[[`, "", "text")
  expect_true("RMSEA and CFI are not available for ordinal indicators with moderators in the model, and uncorrected ones overstate fit." %in% notes)
  # the note marks the empty RMSEA and CFI cells of every group
  for (row in table[["data"]])
    expect_setequal(names(row[[".footnotes"]]), c("rmsea", "cfi"))
})

# Factor scores. jaspTools does not write data columns, so the analysis is checked through its score table and column
# container; the saved values are checked on MoFIA fits through .mnlfaScoreValues(), which maps them to the data rows.

scoreTableRows <- function(results) results[["results"]][["mofiaFactorScoreTable"]][["data"]]

scoreColumnNames <- function(results) {
  names <- names(results[["results"]][["mofiaFactorScoreColumns"]][["collection"]])
  return(sub("^mofiaFactorScoreColumns_", "", names))
}

# The moderation boxes of the Scalar preset with two factors (y1-y4, y5-y8), written out so that the test does not
# depend on the form building them: residual variances, factor means, variances and the correlation are moderated.
scalarModeration <- function() {
  items     <- paste0("y", 1:8)
  rows      <- function(values, ticked) {
    lapply(values, function(v) list(value = v, includeIndividualModeration = v %in% ticked))
  }
  parameter <- function(key, label, rows) list(keyValue = key, keyLabel = label, moderationItemList = rows)
  factors   <- c("Factor1", "Factor2")
  list(list(keyValue = "invarianceTestScalar", keyLabel = "Scalar", moderationTypeList = list(
    list(keyValue = "indicators", keyLabel = "Indicators", moderationParameterList = list(
      parameter("loadings",          "Loadings",           rows(items, character(0))),
      parameter("intercepts",        "Intercepts",         rows(items, character(0))),
      parameter("residualVariances", "Residual variances", rows(items, items)))),
    list(keyValue = "factors", keyLabel = "Factors", moderationParameterList = list(
      parameter("variances",   "Variances",    rows(factors, factors)),
      parameter("means",       "Means",        rows(factors, factors)),
      parameter("covariances", "Correlations", rows("Factor1:Factor2", "Factor1:Factor2")))))))
}

test_that("Factor scores saved with standard errors: one score and one standard error column per factor", {
  data <- mnlfaData("continuous.csv")
  data$Age[c(3, 17)] <- NA
  options <- mnlfaOptions(factors        = list(mnlfaFactor(1, paste0("y", 1:4)), mnlfaFactor(2, paste0("y", 5:8))),
                          moderators     = list(mnlfaModerator("Age"), mnlfaModerator("Male")),
                          moderatorTypes = c("scale", "scale"),
                          models         = "invarianceTestScalar",
                          includeIndividualModerationsList    = scalarModeration(),
                          factorScoreSavedToData              = TRUE,
                          factorScoreModel                    = "invarianceTestScalar",
                          factorScoreColumnPrefix             = "FS_",
                          factorScoreStandardErrorSavedToData = TRUE)
  results <- runMnlfa(data, options)
  expect_identical(results[["status"]], "complete")
  expect_setequal(scoreColumnNames(results), c("FS_Factor 1", "FS_Factor 1_SE", "FS_Factor 2", "FS_Factor 2_SE"))
  rows <- scoreTableRows(results)
  expect_identical(vapply(rows, `[[`, "", "column"),   c("FS_Factor 1", "FS_Factor 2"))
  expect_identical(vapply(rows, `[[`, "", "seColumn"), c("FS_Factor 1_SE", "FS_Factor 2_SE"))
  # the two cases without an Age value are excluded from the analysis and get no score
  expect_equal(vapply(rows, function(row) as.numeric(row[["scored"]]),  0), c(398, 398))
  expect_equal(vapply(rows, function(row) as.numeric(row[["missing"]]), 0), c(2, 2))

  options$factorScoreStandardErrorColumnPostfix <- "_uncertainty"
  results <- runMnlfa(data, options)
  expect_setequal(scoreColumnNames(results),
                  c("FS_Factor 1", "FS_Factor 1_uncertainty", "FS_Factor 2", "FS_Factor 2_uncertainty"))
  expect_identical(vapply(scoreTableRows(results), `[[`, "", "seColumn"),
                   c("FS_Factor 1_uncertainty", "FS_Factor 2_uncertainty"))

  options$factorScoreStandardErrorSavedToData <- FALSE
  results <- runMnlfa(data, options)
  expect_setequal(scoreColumnNames(results), c("FS_Factor 1", "FS_Factor 2"))
  expect_null(scoreTableRows(results)[[1]][["seColumn"]])

  # an SE column name that equals another score column is refused before anything is written
  options$factorScoreStandardErrorSavedToData <- TRUE
  options$factors[[2]]$title <- "Factor 1_uncertainty"
  results <- runMnlfa(data, options)
  expect_null(results[["results"]][["mofiaFactorScoreColumns"]])
  expect_match(results[["results"]][["mofiaFactorScoreTable"]][["error"]][["errorMessage"]], "FS_Factor 1_uncertainty")
})

test_that("Saved factor scores of an unmoderated model equal lavaan's regression scores and their standard errors", {
  # Without moderation the EAP score of continuous items is the regression (Thurstone) score of a CFA, and its
  # posterior SD the standard error of that score, so lavaan is an independent reference. Rows that JASP excluded
  # stay empty.
  data  <- mnlfaData("continuous.csv")
  items <- paste0("y", 1:4)
  keep  <- setdiff(seq_len(nrow(data)), c(3, 17))
  model <- MoFIA::mofia_model(data[keep, c(items, "Age")], items = items, moderators = "Age", continuous = items,
                              mean_moderation = FALSE, var_moderation = FALSE)
  fit   <- MoFIA::mofia(model)
  saved <- jaspSem:::.mnlfaScoreValues(fit, keep, nrow(data))
  expect_true(all(is.na(saved$scores[c(3, 17), ])))
  expect_true(all(is.na(saved$standardErrors[c(3, 17), ])))

  cfa       <- lavaan::cfa("f =~ y1 + y2 + y3 + y4", data = data[keep, ], std.lv = TRUE, meanstructure = TRUE)
  reference <- lavaan::lavPredict(cfa, method = "regression", se = "standard")
  expect_equal(unname(saved$scores[keep, 1]),         unname(reference[, 1]),             tolerance = 1e-4)
  # without missing indicators every case has the same standard error; lavaan returns it once (a 1 x 1 matrix)
  referenceSe <- unname(attr(reference, "se")[[1]][1, 1])
  expect_equal(unname(saved$standardErrors[keep, 1]), rep(referenceSe, length(keep)), tolerance = 1e-4)
})

test_that("Moderated factor scores depend on the case's own responses and moderators only, not on the row order", {
  # Copies of case 1 are appended: the same (a), with the largest Age (b), with y1 missing (c).
  data  <- mnlfaData("continuous.csv")[, c(paste0("y", 1:4), "Age")]
  n     <- nrow(data)
  extra <- data[c(1, 1, 1), ]
  extra$Age[2] <- max(data$Age)
  extra$y1[3]  <- NA
  data  <- rbind(data, extra)
  rownames(data) <- NULL
  items <- paste0("y", 1:4)

  scoresOf <- function(data) {
    fit <- MoFIA::mofia(MoFIA::mofia_model(data, items = items, moderators = "Age", continuous = items))
    jaspSem:::.mnlfaScoreValues(fit, seq_len(nrow(data)), nrow(data))
  }
  saved <- scoresOf(data)

  expect_equal(saved$scores[n + 1, ],         saved$scores[1, ])                        # (a)
  expect_equal(saved$standardErrors[n + 1, ], saved$standardErrors[1, ])
  expect_false(isTRUE(all.equal(saved$scores[n + 2, ], saved$scores[1, ])))             # (b)
  expect_gt(saved$standardErrors[n + 3, 1], saved$standardErrors[1, 1])                 # (c)

  # the permuted data are refitted, which moves the estimates by the optimizer's tolerance (scores by about 1e-5);
  # scores attached to the wrong rows would differ by about 1
  set.seed(1)
  order    <- sample(nrow(data))
  permuted <- scoresOf(data[order, ])
  expect_equal(permuted$scores,         saved$scores[order, , drop = FALSE],         tolerance = 1e-4)
  expect_equal(permuted$standardErrors, saved$standardErrors[order, , drop = FALSE], tolerance = 1e-4)
})

test_that("A two-valued moderator coded 1/2 gives the results of 0/1; the note names the reference group", {
  data01  <- mnlfaData("continuous.csv")
  data12  <- data01
  data12$Male <- data12$Male + 1                      # the same groups, coded 1/2
  options <- continuousOptions(c("invarianceTestConfigural", "invarianceTestMetric"), parameterEstimatesLoadings = TRUE,
                               parameterEstimatesResidualVariances = TRUE)
  r01 <- runMnlfa(data01, options)
  r12 <- runMnlfa(data12, options)
  expect_identical(r12[["status"]], "complete")
  # MNLFA codes a two-valued moderator 0 (lower value, the reference group) and 1, so both codings give one model
  expect_equal(fitTable(r12), fitTable(r01), tolerance = 1e-8)
  for (type in c("loadings", "residualVariances"))
    expect_equal(parameterTable(r12, "invarianceTestMetric", type), parameterTable(r01, "invarianceTestMetric", type),
                 tolerance = 1e-8)
  expect_true(any(grepl("Male: 1 = 0 (reference group), 2 = 1", fitTableNotes(r12), fixed = TRUE)))
  expect_true(any(grepl("Male: 0 = 0 (reference group), 1 = 1", fitTableNotes(r01), fixed = TRUE)))
})

test_that("A residual variance at 0 in the reference group: verified boundary, limits, the other group's variance", {
  # two groups of 80, three continuous items; c1 has little error in group g = 1 (coded 1/2 here: the lower value is
  # the reference group). By the closed-form solution of each group, c1's residual variance is 0 at the maximum in
  # that group and positive in the other (sample 9002 of MoFIA's tests/testthat/test-heywood-boundary.R).
  n  <- 80
  mk <- function(lambda, resvar) { e <- stats::rnorm(n); sapply(1:3, function(j) lambda[j] * e + stats::rnorm(n, sd = sqrt(resvar[j]))) }
  set.seed(9002)
  data   <- as.data.frame(rbind(mk(c(.8, .7, .6), c(.36, .51, .64)), mk(c(.97, .6, .5), c(.06, .64, .75))))
  names(data) <- paste0("c", 1:3)
  data$g <- rep(2:1, each = n)                         # the group with c1 at 0 has the lower value
  options <- mnlfaOptions(factors = list(mnlfaFactor(1, paste0("c", 1:3))), moderators = list(mnlfaModerator("g")),
                          moderatorTypes = "scale", models = "invarianceTestConfigural",
                          parameterEstimatesResidualVariances = TRUE)
  results <- runMnlfa(data, options)
  expect_identical(results[["status"]], "complete")
  rows <- parameterTable(results, "invarianceTestConfigural", "residualVariances")
  c1   <- Filter(function(r) identical(r[["indicator"]], "c1"), rows)
  effects <- vapply(c1, `[[`, "", "effect")
  # the baseline (the reference group) is 0 without inference; the ratio is infinite (empty); the other group's variance
  # is its own row with a standard error and interval
  expect_identical(effects, c("Baseline", "g (ratio)", "Group g = 2"))   # the other group, by its original value
  expect_equal(c1[[1]][["estimate"]], 0)
  expect_identical(c1[[1]][["se"]], "")
  expect_identical(c1[[2]][["estimate"]], "")
  # the other group's residual variance with its MLR standard error and interval (MoFIA's summary(): lv[c1|g=1])
  expect_equal(c1[[3]][c("estimate", "se", "lower", "upper")],
               list(estimate = 0.1947287, se = 0.3125776, lower = 0.00837694, upper = 4.526627), tolerance = 2e-5)
  notes <- fitTableNotes(results)
  expect_true(any(grepl("is 0 at the maximum", notes, fixed = TRUE)))
  expect_true(any(grepl("g: 1 = 0 (reference group), 2 = 1", notes, fixed = TRUE)))
})


rescorOptions <- function(item1 = "o1", item2 = "o2", sign = "positive", ...) {
  mnlfaOptions(factors = list(mnlfaFactor(1, paste0("o", 1:5), type = "ordinal")), moderators = list(mnlfaModerator("Age")),
               moderatorTypes = "scale", models = "invarianceTestScalar", residualCorrelationIndicator1 = item1,
               residualCorrelationIndicator2 = item2, residualCorrelationSign = sign, ...)
}
rescorTable <- function(results) results[["results"]][["mofiaRescorTable"]]

test_that("A residual correlation adds one parameter and is reported as its estimate only", {
  # The residual factor makes quadrature two-dimensional. Moderate loadings keep this fit fast.
  set.seed(1)
  n <- 120L
  common <- stats::rnorm(n)
  pair <- stats::rnorm(n)
  data <- data.frame(Age = stats::rnorm(n, 50, 10))
  for (j in 1:5) {
    value <- 1.5 * common + stats::rlogis(n)
    if (j <= 2)
      value <- value + pair
    cuts <- if (j == 3) c(-1, 1) else c(-1.5, 0, 1.5)
    data[[paste0("o", j)]] <- ordered(findInterval(value, cuts) + 1L)
  }
  results <- runMnlfa(data, rescorOptions(parameterEstimatesFactorVariance = TRUE,
                                         parameterEstimatesFactorMeans = TRUE, showSyntax = TRUE))
  expect_identical(results[["status"]], "complete")
  expect_identical(fitTable(results)[[1]][["npar"]], 22L)                  # 21 without the pair, plus its variance
  table <- rescorTable(results)
  expect_length(table[["data"]], 1)
  expect_identical(table[["data"]][[1]][["indicators"]], "o1 – o2")
  expect_identical(table[["data"]][[1]][["sign"]], "Positive")
  # Standalone MoFIA fit with Age moderating the factor mean and variance.
  expect_equal(table[["data"]][[1]][["rho"]], 0.28279, tolerance = 1e-3)
  notes <- vapply(table[["footnotes"]], `[[`, "", "text")
  expect_true(any(grepl("Poorly determined by these data", notes, fixed = TRUE)))
  expect_true(any(grepl("not a hypothesis the model tests", notes, fixed = TRUE)))
  # the residual factor is not shown as a factor
  for (type in c("factorVariances", "factorMeans")) {
    rows <- parameterTable(results, "invarianceTestScalar", type)
    expect_false(any(grepl("rc1", unlist(rows), fixed = TRUE)))
  }
  syntax <- results[["results"]][["mofiaSyntaxContainer"]][["collection"]]
  expect_true(any(vapply(syntax, function(x) isTRUE(grepl("rescor = list(items = c(\"o1\", \"o2\"), sign = 1)", x[["text"]], fixed = TRUE)), TRUE)))
})

test_that("An incomplete pair is ignored with a note; the same indicator twice is refused", {
  results <- runMnlfa(ordinalData(), rescorOptions(item2 = ""))
  expect_identical(fitTable(results)[[1]][["npar"]], 21L)
  expect_null(rescorTable(results))
  texts <- vapply(results[["results"]][["mofiaContainer"]][["collection"]], function(x) if (is.null(x[["text"]])) "" else x[["text"]], "")
  expect_true(any(grepl("choose a second indicator", texts, fixed = TRUE)))

  results <- runMnlfa(ordinalData(), rescorOptions(item2 = "o1"))
  texts <- vapply(results[["results"]][["mofiaContainer"]][["collection"]], function(x) if (is.null(x[["text"]])) "" else x[["text"]], "")
  expect_true(any(grepl("choose two different indicators", texts, fixed = TRUE)))
})

test_that("With exactly one model at the bound, the comparison uses the 2010 scaled test (T18)", {
  fake <- function(bound) function(fit0, fit1, scaled = TRUE, information = "default", sb2010 = FALSE) {
    r01 <- data.frame(test = "Satorra-Bentler (2001)", LR = 4.5, df = 4L, c0 = 1, c1 = 1.1, cd = 1.3, statistic = 3.46,
                      p_value = 0.48, psi_at_bound = bound)
    if (!sb2010) return(r01)
    rbind(r01, data.frame(test = "Satorra-Bentler (2010)", LR = 4.5, df = 4L, c0 = 1, c1 = 1.05, cd = 1.2,
                          statistic = 3.75, p_value = 0.44, psi_at_bound = bound))
  }
  select <- function(bound, se = "robustHuberWhite")
    jaspSem:::.mnlfaSelectTest(list(npar = 22), list(npar = 26), se, lrt = fake(bound))
  expect_identical(select("none")[["branch"]], "SB2001")
  expect_identical(select("fit0")[["branch"]], "SB2010")
  expect_identical(select("fit1")[["branch"]], "SB2010")
  expect_identical(select("both")[["branch"]], "SB2001")
  notes <- jaspSem:::.mnlfaTestFootnotes(select("fit0"), "Scalar", "Metric", FALSE)
  expect_true(any(grepl("in Scalar the residual correlation is at its bound", notes, fixed = TRUE)))
  notes <- jaspSem:::.mnlfaTestFootnotes(select("both"), "Scalar", "Metric", FALSE)
  expect_true(any(grepl("In both models the residual correlation is at its bound", notes, fixed = TRUE)))
  lr <- jaspSem:::.mnlfaSelectTest(list(npar = 22), list(npar = 26), "standard", lrt = function(fit0, fit1, scaled, ...)
    data.frame(test = "LR", statistic = 4.5, df = 4L, p_value = 0.34, psi_at_bound = "fit1"))
  expect_identical(lr[["branch"]], "LR")
  expect_true(any(grepl("In Metric the residual correlation is at its bound",
                        jaspSem:::.mnlfaTestFootnotes(lr, "Scalar", "Metric", FALSE), fixed = TRUE)))
})

test_that("The residual-correlation options are read structurally; older files have none", {
  read <- function(...) jaspSem:::.mnlfaReadResidualCorrelation(list(...), c("a", "b", "c"), c("a", "b"),
                                                                 c(a = "A", b = "B", c = "C"))
  expect_null(read()[["rescor"]])                                        # options missing (older files)
  expect_identical(read(residualCorrelationIndicator1 = "a", residualCorrelationIndicator2 = "B")[["rescor"]],
                   list(items = c("a", "b"), sign = 1))                  # encoded or display names
  expect_identical(read(residualCorrelationIndicator1 = "a", residualCorrelationIndicator2 = "b",
                        residualCorrelationSign = "negative")[["rescor"]][["sign"]], -1)
  expect_identical(read(residualCorrelationIndicator1 = "a", residualCorrelationIndicator2 = "c")[["rescor"]],
                   list(items = c("a", "c"), sign = 1))                  # a continuous indicator is accepted
  expect_match(read(residualCorrelationIndicator1 = "a", residualCorrelationIndicator2 = "x")[["errors"]],
               "not an indicator")
})

test_that("Check model fit per group: a group with no more cases than indicators is not fitted", {
  # Age split into up to 100 groups (fewer because of ties): most have no more cases than the 5 indicators
  options <- mnlfaOptions(factors = list(mnlfaFactor(1, paste0("o", 1:5), type = "ordinal")),
                          moderators = list(mnlfaModerator("Age")), moderatorTypes = "scale",
                          models = "invarianceTestScalar", checkModelFitPerGroup = TRUE,
                          splitContinuousVariablesIntoGroups = 100)
  results <- runMnlfa(ordinalData(), options)
  groups  <- results[["results"]][["groupContainer"]][["collection"]]
  notes   <- vapply(groups[["groupContainer_checkModelFitPerGroupTable"]][["footnotes"]], `[[`, "", "text")
  expect_true(any(grepl("not more than its 5 indicators; it is not fitted", notes, fixed = TRUE)))
  # only groups with more cases than indicators are fitted and ranked
  fitted <- Filter(function(row) row[["N"]] > 5, groups[["groupContainer_checkModelFitPerGroupTable"]][["data"]])
  ranked <- unique(vapply(groups[["groupContainer_largestResidualTable"]][["data"]], `[[`, "", "model"))
  expect_true(all(ranked %in% vapply(fitted, `[[`, "", "model")))
  expect_true(length(fitted) < length(groups[["groupContainer_checkModelFitPerGroupTable"]][["data"]]))
})
