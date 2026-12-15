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
#' @param addGroupVariableToData, Save the group of each case as a data column. The column stays in the data, and follows the moderators, while the check is off. Untick this box to remove the column.
#'    Defaults to \code{FALSE}.
#' @param categoricalIndicatorLink, Link function for ordinal and binary indicators: logit (default) or probit. Available only when an ordinal indicator is assigned.
#' @param checkModelFitPerGroup, Fit the measurement model separately in each group. Within each group, the indicators are first regressed on the continuous moderators (linear trends), so that changes of the item and factor means within a group, which the MNLFA models itself, do not show as misfit. The fit per group is descriptive: in large groups, p < .05 is expected already for small misfit. A second table lists the three largest residual correlations of each group. The model absorbs part of a local dependence between two indicators into their loadings, so a listed pair need not be its source. With a residual correlation (section 'Residual Correlation'), each group's model includes it, and that pair is not listed.
#'    Defaults to \code{FALSE}.
#' @param errorCalculationMethod, Standard errors for the parameter tables, likelihood-ratio tests and plot bands; changing them does not refit the models. Huber-White sandwich (default) uses the exact information matrix and scaled likelihood-ratio tests: the Satorra-Bentler (2001) test, or its strictly positive 2010 version when the 2001 scaling factor is not positive. The reduced-information variant is for comparison with other MNLFA software and is not robust to misspecification. Standard uses the inverse observed information and the unscaled likelihood-ratio test.
#' @param factorScoreColumnPrefix, Text placed before each factor title in the saved score column names.
#' @param factorScoreMethod, EAP: expected a posteriori scores, which use the moderated factor means and variances as a prior and are shrunk towards them. WLE: Warm's weighted likelihood estimates, which use only the responses and the moderated indicator parameters and are not shrunk; with only continuous indicators they are maximum-likelihood (Bartlett) scores. WLE needs each indicator to load on one factor.
#' @param factorScoreModel, Model whose factor scores are saved (only if it converged).
#' @param factorScoreSavedToData, Save factor scores (EAP or WLE) of the selected model, one column per factor.
#'    Defaults to \code{FALSE}.
#' @param factorScoreStandardErrorSavedToData, Also save the standard error of each score, one column per factor named like the score column with "_SE" appended: for EAP the posterior standard deviation, for WLE 1/√I with I the test information at the score. Neither includes the uncertainty of the parameter estimates.
#'    Defaults to \code{FALSE}.
#' @param factors, Define latent factors and assign observed indicator variables to each factor. Scale variables are continuous indicators; ordinal variables are categorical (binary or ordinal) indicators.
#' @param includeIndividualModerationsList, For each model, tick the parameters that depend on the moderators. With several moderators, the boxes next to a loading or intercept (thresholds) choose which of them apply. Squares and cubes follow their moderator. An interaction applies to an indicator only if both of its moderators are ticked. Each factor's default anchor is its first indicator that loads on that factor only; its loading and intercept are unticked by default. Residual variances exist only for continuous (scale) indicators, and the factor correlation can be moderated only with two factors.
#' @param indicatorPreprocessing, Transformation of the continuous (scale) indicators before fitting, with the mean and standard deviation of the analysed cases. Ordinal indicators are never transformed.
#' \itemize{
#'   \item \code{"none"}: Use the continuous indicators as they are.
#'   \item \code{"center"}: Subtract the mean from each continuous indicator.
#'   \item \code{"standardize"}: Subtract the mean and divide by the standard deviation of each continuous indicator.
#' }
#' @param invarianceTestConfigural, Preset: every parameter depends on the moderators except the anchors' loadings and intercepts (thresholds); the factor correlation only with two factors.
#'    Defaults to \code{FALSE}.
#' @param invarianceTestCustom, Preset: nothing depends on the moderators; tick the parameters that should.
#'    Defaults to \code{FALSE}.
#' @param invarianceTestMetric, Preset: as Configural, but no loading depends on the moderators.
#'    Defaults to \code{FALSE}.
#' @param invarianceTestScalar, Preset: as Metric, but no intercept or threshold depends on the moderators.
#'    Defaults to \code{FALSE}.
#' @param invarianceTestStrict, Preset: as Scalar, but no residual variance depends on the moderators. With only ordinal indicators, Scalar and Strict are the same model.
#'    Defaults to \code{FALSE}.
#' @param moderatorInteractionTerms, Include interactions between pairs of moderators.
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
#' @param residualCorrelationIndicator1, The first indicator of the pair. Leave empty for no residual correlation.
#' @param residualCorrelationIndicator2, The second indicator of the pair: on the same factor as the first, and different from it.
#' @param residualCorrelationSign, The direction of the residual correlation, chosen from the coding of the indicators and the expected dependence. If the data point to the other direction, the estimate is 0; with the logit link and an ordinal indicator it can instead be small but not 0, because the residual correlation also slightly changes the shape of that indicator's latent response. With a strong dependence declared in the wrong direction, the models can take very long to fit and end without a verified maximum; then check the coding of the indicators (reversing one indicator's coding reverses the sign).
#' \itemize{
#'   \item \code{"positive"}
#'   \item \code{"negative"}
#' }
#' @param showSyntax, Show R code that fits each model with the MoFIA package outside JASP.
#'    Defaults to \code{FALSE}.
#' @param splitContinuousVariablesIntoGroups, Number of groups into which continuous moderator variables are split for the assumption check, at quantiles (groups of equal size; 2 is a median split). A continuous moderator with at most this many distinct values forms one group per value.
#' @param syncAnalysisBox, Fit the models. While unchecked, they are not fitted (the fit per group still runs).
#'    Defaults to \code{FALSE}.
#' @param thresholdSpacing, How the thresholds of ordinal indicators with three or more categories can depend on the moderators. Constant (default): a moderator shifts all thresholds of an indicator by the same amount. Linear or Log-linear: in every model whose intercepts (thresholds) depend on moderators, the distances between adjacent thresholds of all such indicators, anchors included, also depend on those moderators: additively (Linear) or by a factor (Log-linear). The intercept (thresholds) settings of an indicator then concern its average threshold. Each indicator gets one parameter per gap and moderator term, so squares, cubes and interactions add many; Log-linear keeps the thresholds ordered at all moderator values, while Linear can fail when a gap reaches zero. Binary indicators have no spacing. Available only when an ordinal indicator is assigned.
#' \itemize{
#'   \item \code{"constant"} (default)
#'   \item \code{"linear"}
#'   \item \code{"loglinear"}
#' }
#' @param warnings, List the warnings of each model fit. Identification, convergence and quadrature notes are always shown.
#'    Defaults to \code{FALSE}.
#' @param ... options that are not an argument of this function: the options of an older version of the
#'   analysis, to be used together with `version`. They are upgraded to the options of this version.
ModeratedNonLinearFactorAnalysis <- function(
          data = NULL,
          version = "1",
          addGroupVariableToData = FALSE,
          categoricalIndicatorLink = "logit",
          checkModelFitPerGroup = FALSE,
          errorCalculationMethod = "robustHuberWhite",
          factorScoreColumnPrefix = "FS_",
          factorScoreMethod = "eap",
          factorScoreModel = "",
          factorScoreSavedToData = FALSE,
          factorScoreStandardErrorSavedToData = FALSE,
          factors = list(list(indicators = list(), name = "Factor1", title = "Factor 1")),
          includeIndividualModerationsList = list(),
          indicatorPreprocessing = "none",
          invarianceTestConfigural = FALSE,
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
          plotModelList = list(),
          plotWidth = 480,
          residualCorrelationIndicator1 = list(types = "unknown", value = ""),
          residualCorrelationIndicator2 = list(types = "unknown", value = ""),
          residualCorrelationSign = "positive",
          showSyntax = FALSE,
          splitContinuousVariablesIntoGroups = 2,
          syncAnalysisBox = FALSE,
          thresholdSpacing = "constant",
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