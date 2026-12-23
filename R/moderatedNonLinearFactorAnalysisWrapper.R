#
# Copyright (C) 2013-2025 University of Amsterdam
#
# This program is free software: you can redistribute it and/or modify
# it under the terms of the GNU General Public License as published by
# the Free Software Foundation, either version 2 of the License, or
# (at your option) any later version.
#
# This program is distributed in the hope that it will be useful,
# but WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
# GNU General Public License for more details.
#
# You should have received a copy of the GNU General Public License
# along with this program.  If not, see <http://www.gnu.org/licenses/>.
#

# This is a generated file. Don't change it!

#' MNLFA
#'
#' @param categoricalIndicatorLink, Choose how the model turns the factors, moderators, and thresholds into response probabilities for binary or ordinal indicators. Logit is the default.
#' \itemize{
#'   \item \code{"logit"} (default) : Models the log-odds of responding in a category or above.
#'   \item \code{"probit"}: Uses a normal latent-response scale. Category probabilities come from the normal curve and the category thresholds.
#' }
#' @param checkModelFitPerGroup, Fit the measurement model separately in each group. Within each group, the indicators are first regressed on the continuous moderators (linear trends), so that changes of the item and factor means within a group, which the MNLFA models itself, do not show as misfit. The fit per group is descriptive: in large groups, p < .05 is expected already for small misfit. A second table lists the three largest residual correlations of each group. The model absorbs part of a local dependence between two indicators into their loadings, so a listed pair need not be its source. If you specify a residual correlation, each group's model includes it and the table omits that pair.
#'    Defaults to \code{FALSE}.
#' @param errorCalculationMethod, All three choices use the same fitted estimates. This setting changes the standard errors, confidence intervals, plot bands, and likelihood-ratio tests comparing nested models. Huber-White sandwich is the default.
#' \itemize{
#'   \item \code{"robustHuberWhite"} (default) : Uses the full observed information for robust standard errors and scaled likelihood-ratio tests.
#'   \item \code{"robustHuberWhiteReducedInformation"}: For comparison with software that omits curvature terms from the information matrix. Standard errors and test scaling rely on correct model specification.
#'   \item \code{"standard"}: Uses model-based standard errors and unscaled likelihood-ratio tests.
#' }
#' @param factorScoreColumnPrefix, Text placed before each factor title in the saved score column names.
#' @param factorScoreMethod, EAP: expected a posteriori scores, which use the moderated factor means and variances as a prior and are shrunk towards them. WLE: Warm's weighted likelihood estimates, which use only the responses and the moderated indicator parameters and are not shrunk; with only continuous indicators they are maximum-likelihood (Bartlett) scores. WLE needs each indicator to load on one factor.
#' @param factorScoreModel, Model whose factor scores are saved (only if it converged).
#' @param factorScoreSavedToData, Save factor scores (EAP or WLE) of the selected model, one column per factor.
#'    Defaults to \code{FALSE}.
#' @param factorScoreStandardErrorColumnPostfix, Text added after the score column name to name its standard error column.
#' @param factorScoreStandardErrorSavedToData, Save one standard error column per factor. EAP uses the posterior standard deviation. WLE uses 1/√I, where I is the test information at the score. Neither includes the uncertainty of the parameter estimates.
#'    Defaults to \code{FALSE}.
#' @param factors, Define latent factors and assign observed indicator variables to each factor. Scale variables are continuous indicators; ordinal variables are categorical (binary or ordinal) indicators.
#' @param includeIndividualModerationsList, For each model, tick the moderator names next to the parameters you want to moderate. The choices apply to loadings, intercepts or thresholds, residual variances of continuous (scale) indicators, factor means and variances, and the factor correlation when there are exactly two factors. With Linear or Log-linear spacing, use the Threshold spacing tab to choose which moderators change the gaps between each ordinal indicator's thresholds. To remove moderation from a parameter, clear all its boxes. Squares and cubes follow their moderator. An interaction applies to a parameter only when both of its moderators are selected. Each factor's default anchor is its first indicator that loads on that factor only. Its loading and intercept or thresholds are unticked by default.
#' @param indicatorPreprocessing, Choose the units for continuous indicators before fitting. Centering shifts zero to the sample mean. Z-standardizing also expresses values in sample standard deviation units. JASP uses the observed values in the analysed sample and keeps ordinal response categories as entered.
#' \itemize{
#'   \item \code{"none"}: Use the continuous indicators as they are.
#'   \item \code{"center"}: Subtract the mean from each continuous indicator.
#'   \item \code{"standardize"}: Subtract the mean and divide by the standard deviation of each continuous indicator.
#' }
#' @param invarianceTestConfigural, Allows moderation of non-anchor loadings and intercepts or thresholds, continuous indicators' residual variances, and factor means and variances. The factor correlation can be moderated with two factors.
#'    Defaults to \code{TRUE}.
#' @param invarianceTestCustom, The Custom preset starts with no moderation. In Moderation Options, open the Custom tab under Include Individual Moderations. Choose Indicators or Factors, then tick the moderator names for each parameter you want to moderate.
#'    Defaults to \code{FALSE}.
#' @param invarianceTestMetric, Preset: as Configural, but no loading depends on the moderators.
#'    Defaults to \code{FALSE}.
#' @param invarianceTestScalar, Preset: as Metric, but no intercept or threshold depends on the moderators.
#'    Defaults to \code{FALSE}.
#' @param invarianceTestStrict, Preset: as Scalar, but no residual variance depends on the moderators. With only ordinal indicators, Scalar and Strict are the same model.
#'    Defaults to \code{FALSE}.
#' @param moderatorInteractionTerms, Choose which moderator pairs can interact across the selected models.
#' @param moderators, Variables that can moderate the measurement model. Scale moderators with more than two distinct values are standardized on the analysed cases (effects per standard deviation); with two values they are coded 0 for the lower value (the reference group) and 1 for the higher value. Nominal moderators are dummy coded against their first level. Cases with a missing moderator value are excluded.
#' @param parameterEstimatesAlphaLevel, Significance level alpha of the tests; confidence intervals and plot bands have level 1 - alpha.
#' @param parameterEstimatesAnchorSensitivity, For metric and partial metric models: display the factor-mean effects that the fitted model implies if another indicator is taken as the anchor. A row of a power or an interaction shows the coefficient of that term. Choose the anchor before looking at this table; the data cannot show which anchor is correct.
#'    Defaults to \code{FALSE}.
#' @param parameterEstimatesFactorCovariances, Display the factor correlations: the baseline on the Fisher z and the correlation scale, moderation effects on the Fisher z scale.
#'    Defaults to \code{FALSE}.
#' @param parameterEstimatesFactorMeans, Display the moderation effects on the factor means; the baseline mean is fixed at 0.
#'    Defaults to \code{FALSE}.
#' @param parameterEstimatesFactorVariance, Display the moderation effects on the factor variances as variance ratios; the baseline variance is fixed at 1.
#'    Defaults to \code{FALSE}.
#' @param parameterEstimatesIntercepts, Display the intercepts of continuous indicators and the thresholds of ordinal indicators, with their moderation effects.
#'    Defaults to \code{FALSE}.
#' @param parameterEstimatesLoadings, Display the loadings: baseline and moderation effects.
#'    Defaults to \code{FALSE}.
#' @param parameterEstimatesResidualVariances, Display the residual variances of continuous indicators; moderation effects are shown as variance ratios.
#'    Defaults to \code{FALSE}.
#' @param residualCorrelationIndicator1, Select a continuous or ordinal indicator that loads on just one factor. Leave both selectors empty to omit the residual correlation.
#' @param residualCorrelationIndicator2, Select a different continuous or ordinal indicator that loads only on the same factor as the first. At least one case must have observed responses for the pair and two other indicators that load only on that factor.
#' @param residualCorrelationSign, Choose the allowed direction using the expected dependence and the coding of the indicators. The estimate can be zero in either direction. With the logit link and an ordinal indicator, a small nonzero estimate can reflect the shape of the latent responses even when the data show little dependence in the chosen direction. Reversing the coding of one indicator reverses the direction to select.
#' \itemize{
#'   \item \code{"positive"}: Allow correlations of zero or greater.
#'   \item \code{"negative"}: Allow correlations of zero or less.
#' }
#' @param showSyntax, Show R code that fits each model with the MoFIA package outside JASP.
#'    Defaults to \code{FALSE}.
#' @param splitContinuousVariablesIntoGroups, Number of groups into which continuous moderator variables are split for the assumption check, at quantiles (groups of equal size; 2 is a median split). A continuous moderator with at most this many distinct values forms one group per value.
#' @param syncAnalysisBox, Fit the models. While unchecked, they are not fitted (the fit per group still runs).
#'    Defaults to \code{FALSE}.
#' @param thresholdSpacing, Thresholds are the cutoffs between response categories. With Constant spacing (the default), a moderator selected for an ordinal indicator under Thresholds or Intercepts/Thresholds (Moderation Options, Indicators) shifts all its thresholds together. With Linear or Log-linear spacing, moderators selected on the Threshold spacing tab change the gaps between thresholds. Those selected under Thresholds or Intercepts/Thresholds shift the average threshold. Configural and Metric let the gaps of every ordinal indicator vary, anchors included, because an anchor only needs an invariant loading and average threshold. Binary items have only one threshold, so the Threshold spacing tab has no effect on them.
#' \itemize{
#'   \item \code{"constant"} (default) : When a moderator shifts an item's thresholds, they all move by the same amount and the gaps stay fixed.
#'   \item \code{"linear"}: Moderators add to each gap. Fitting can fail if a gap reaches zero.
#'   \item \code{"loglinear"}: Moderators multiply each gap by a positive factor, keeping the thresholds ordered.
#' }
#' @param transposeGlobalInvarianceFitTable, Show the models as rows of the Global Invariance Fit table. By default, the models are columns and the fit measures are rows, which keeps the table narrow when models are compared.
#'    Defaults to \code{FALSE}.
#' @param warnings, List the warnings of each model fit. Identification, convergence and quadrature notes are always shown.
#'    Defaults to \code{FALSE}.
#' @param ... options that are not an argument of this function: the options of an older version of the
#'   analysis, to be used together with `version`. They are upgraded to the options of this version.
#' @export
ModeratedNonLinearFactorAnalysis <- function(
          data = NULL,
          version = "1",
          categoricalIndicatorLink = "logit",
          checkModelFitPerGroup = FALSE,
          errorCalculationMethod = "robustHuberWhite",
          factorScoreColumnPrefix = "FS_",
          factorScoreMethod = "eap",
          factorScoreModel = "invarianceTestConfigural",
          factorScoreSavedToData = FALSE,
          factorScoreStandardErrorColumnPostfix = "_SE",
          factorScoreStandardErrorSavedToData = FALSE,
          factors = list(list(indicators = list(), name = "Factor1", title = "Factor 1")),
          includeIndividualModerationsList = list(list(keyLabel = "Configural", keyValue = "invarianceTestConfigural")),
          indicatorPreprocessing = "none",
          invarianceTestConfigural = TRUE,
          invarianceTestCustom = FALSE,
          invarianceTestMetric = FALSE,
          invarianceTestScalar = FALSE,
          invarianceTestStrict = FALSE,
          moderatorInteractionTerms = list(),
          moderators = list(optionKey = "variable", types = list(), value = list()),
          parameterEstimatesAlphaLevel = 0.05,
          parameterEstimatesAnchorSensitivity = FALSE,
          parameterEstimatesFactorCovariances = FALSE,
          parameterEstimatesFactorMeans = FALSE,
          parameterEstimatesFactorVariance = FALSE,
          parameterEstimatesIntercepts = FALSE,
          parameterEstimatesLoadings = FALSE,
          parameterEstimatesResidualVariances = FALSE,
          plotHeight = 320,
          plotModelList = list(list(keyLabel = "Configural", keyValue = "invarianceTestConfigural")),
          plotWidth = 480,
          residualCorrelationIndicator1 = list(types = "unknown", value = ""),
          residualCorrelationIndicator2 = list(types = "unknown", value = ""),
          residualCorrelationSign = "positive",
          showSyntax = FALSE,
          splitContinuousVariablesIntoGroups = 2,
          syncAnalysisBox = FALSE,
          thresholdSpacing = "constant",
          transposeGlobalInvarianceFitTable = FALSE,
          warnings = FALSE,
          ...) {

   options <- mget(setdiff(names(formals(sys.function())), "..."), envir = environment(), inherits = FALSE)
   options <- c(options, list(...))
   if (!all(nzchar(names(options))) || anyDuplicated(names(options)))
      stop("The extra options given to ModeratedNonLinearFactorAnalysis must be named, each name once.")
   if (...length() > 0L && missing(version))
      stop("ModeratedNonLinearFactorAnalysis has no option ", paste(names(list(...)), collapse = ", "), ". Options of an older version need the `version` they were written for.")
   options[["data"]] <- NULL
   options[["version"]] <- NULL


   if (!jaspBase::jaspResultsCalledFromJasp() && !is.null(data)) {
      jaspBase::storeDataSet(data)
   }

   optionsWithFormula <- c("categoricalIndicatorLink", "errorCalculationMethod", "factorScoreMethod", "factorScoreModel", "factors", "includeIndividualModerationsList", "moderatorInteractionTerms", "moderators", "plotModelList", "residualCorrelationIndicator1", "residualCorrelationIndicator2", "thresholdSpacing")
   for (name in optionsWithFormula) {
      if ((name %in% optionsWithFormula) && inherits(options[[name]], "formula")) options[[name]] = jaspBase::jaspFormula(options[[name]], data)   }

   # Options not given in the call get their default from the form, which can depend on the other options.
   options <- options[names(options) %in% names(match.call())[-1L]]
   return(jaspBase::runWrappedAnalysis("jaspSem", "ModeratedNonLinearFactorAnalysis", "ModeratedNonLinearFactorAnalysis.qml", options, version, TRUE))
}