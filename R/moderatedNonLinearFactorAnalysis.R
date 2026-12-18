# Copyright (C) 2013-2019 University of Amsterdam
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



ModeratedNonLinearFactorAnalysisInternal <- function(jaspResults, dataset, options, ...) {

  nIndicators  <- length(unlist(lapply(options[["factors"]], `[[`, "indicators"), use.names = FALSE))
  nModerators  <- length(options[["moderators"]])
  hasModelSpec <- nIndicators > 1 && nModerators > 0
  runAnalysis  <- options[[ "syncAnalysisBox" ]]

  # Every output comes from MoFIA; the OpenMx/mxsem code is removed. Legacy
  # output and states of an analysis saved with an older build are removed.
  .mnlfaRemoveLegacyOutput(jaspResults)

  if (!hasModelSpec) {

    # The empty fit table, shown before anything is assigned (as in the legacy OpenMx version).
    .mnlfaEmptyFitTable(jaspResults, options)

    syncText <- createJaspHtml(
      text = gettext("Specify both factor indicator variables and moderator variables to run the analysis.")
    )
    jaspResults[["syncText"]] <- syncText
    syncText$dependOn(c("factors", "moderators"))
    syncText$position <- 0.01
    .mnlfaAddGroupingVariableToData(jaspResults, dataset, options)
    .mnlfaMofiaScoreColumns(jaspResults, NULL, options)    # data columns last (see .mnlfaMofiaScoreColumns)
    return()
  }

  # The "check sync" message is shown whenever Sync is off and no MoFIA output of an earlier synchronized
  # run is still valid; valid earlier output stays visible without it.
  if (!runAnalysis && is.null(jaspResults[["mofiaContainer"]])) {
    syncText <- createJaspHtml(
      text = gettext("Check the 'Sync Analysis' box to run the analysis.")
    )
    jaspResults[["syncText"]] <- syncText
    syncText$dependOn("syncAnalysisBox")
    syncText$position <- 0.01
  }

  # The plot rows of the form list what the MoFIA models moderate.
  .mnlfaMofiaPlotOptionsForQml(jaspResults, dataset, options)

  # Models are fitted only with Sync on.
  mofia <- .mnlfaMofiaAnalysis(jaspResults, dataset, options, fitModels = runAnalysis)

  # The fit per group (lavaan), independent of the MoFIA models.
  .mnlfaCreateContainer(jaspResults)
  .mnlfaFitPerGroup(jaspResults, dataset, options)
  .mnlfaFitPerGroupTable(jaspResults, options)
  .mnlfaAddGroupingVariableToData(jaspResults, dataset, options)

  # The factor-score columns are written or removed last: a column change refreshes JASP's column-name encoding during
  # the run (observed in JASP Desktop 0.98.1; see .mnlfaMofiaScoreColumns).
  .mnlfaMofiaScoreColumns(jaspResults, mofia, options)
  return()
}

# The legacy fit table (and its warnings block), e.g. from an analysis saved with an older build.
.mnlfaRemoveLegacyFitTable <- function(jaspResults) {
  if (!is.null(jaspResults[["fitContainer"]]))
    jaspResults[["fitContainer"]] <- NULL
  return()
}

# The legacy parameter tables (e.g. from an analysis saved with an older build).
.mnlfaRemoveLegacyParameterTables <- function(jaspResults) {
  mainContainer <- jaspResults[["mainContainer"]]
  if (!is.null(mainContainer) && !is.null(mainContainer[["globalParameterContainer"]]))
    mainContainer[["globalParameterContainer"]] <- NULL
  return()
}

# Legacy output and states of an older build (released module 0.97.1 and earlier, development builds of this rework):
# the fit table, parameter tables, plots and syntax, the plot-row source built from the legacy summary, the notice for
# categorical data and the legacy model and fit states. Group fits of an older build are removed too: their groups can
# be wrong (nominal moderators with text levels formed one group; squares and interactions formed groups).
.mnlfaRemoveLegacyOutput <- function(jaspResults) {
  .mnlfaRemoveLegacyFitTable(jaspResults)
  .mnlfaRemoveLegacyParameterTables(jaspResults)
  for (key in c("plotContainer", "syntaxContainer", "plotOptionsForQml", "legacyUnavailable", "dataState",
                "addedGroupVarContainer"))
    if (!is.null(jaspResults[[key]]))
      jaspResults[[key]] <- NULL
  mainContainer <- jaspResults[["mainContainer"]]
  groupFits <- mainContainer[["checkModelFitPerGroupState"]]$object
  if (!is.null(mainContainer) && (is.null(groupFits) || !is.null(groupFits[["result"]]))) {
    mainContainer[["checkModelFitPerGroupState"]] <- NULL
    if (!is.null(jaspResults[["groupContainer"]]))
      jaspResults[["groupContainer"]] <- NULL
  }
  if (!is.null(mainContainer))
    for (key in paste0(rep(.mnlfaModelKeys, each = 2), c("State", "ModelState")))
      if (!is.null(mainContainer[[key]]))
        mainContainer[[key]] <- NULL
  # Group fits and the saved group column of a build before the detrended check (equal-width ranges, no detrending) are
  # recomputed. The marker has no dependencies, so it stays once set.
  if (is.null(jaspResults[["groupCheckMethod"]])) {
    if (!is.null(mainContainer) && !is.null(mainContainer[["checkModelFitPerGroupState"]]))
      mainContainer[["checkModelFitPerGroupState"]] <- NULL
    for (key in c("groupContainer", "groupVariableContainer"))
      if (!is.null(jaspResults[[key]]))
        jaspResults[[key]] <- NULL
    jaspResults[["groupCheckMethod"]] <- createJaspState("quantiles-detrended")
  }
  return()
}

##### FIT PER GROUP #####
# One CFA per group (lavaan). The groups are the combinations of the levels of the nominal moderators and of quantile
# ranges of the scale moderators (a median split by default). Within each group, the indicators are detrended on the
# scale moderators (linear terms), so that changes of the item and factor means within a group, which the MNLFA models
# itself, do not show as misfit. Squares, cubes and interactions form no groups and are not detrended.

# Create a main container for everything
.mnlfaCreateContainer <- function(jaspResults) {
  if (is.null(jaspResults[["mainContainer"]])) {
    jaspResults[["mainContainer"]] <- createJaspContainer()
    jaspResults[["mainContainer"]]$dependOn(options = c("factors", "moderators", "indicatorPreprocessing"))
    jaspResults[["mainContainer"]]$position <- 3
  }
  return()
}

# The indicators by type.
.mnlfaGroupIndicators <- function(options) {
  items <- unlist(lapply(options[["factors"]], `[[`, "indicators"), use.names = FALSE)
  types <- unlist(lapply(options[["factors"]], `[[`, "indicators.types"), use.names = FALSE)
  list(all = unique(items), ordinal = unique(items[types == "ordinal"]))
}

#' The data and the groups of the fit per group
#'
#' `data`: the indicators; ordinal ones as they are, the others numeric and centered or standardized if chosen. `group`:
#' the group of each case, NA if a moderator value is missing. `scale`: the values of the scale moderators (the
#' regressors of the detrending). `splits`: per scale moderator, how it was split (cut points at quantiles, or its values
#' if it has at most as many distinct values as groups are asked for).
#'
#' The quantiles are taken over the cases with a value on every moderator, so the groups do not change with the
#' indicators. A case at a cut point goes to the lower group.
#' @noRd
.mnlfaGroupCases <- function(dataset, options) {
  items <- .mnlfaGroupIndicators(options)
  data  <- dataset[items[["all"]]]
  for (item in setdiff(items[["all"]], items[["ordinal"]])) {
    x <- as.numeric(as.character(data[[item]]))
    data[[item]] <- switch(options[["indicatorPreprocessing"]],
                           center      = x - mean(x, na.rm = TRUE),
                           standardize = as.numeric(scale(x)),
                           x)
  }

  moderators <- vapply(options[["moderators"]], function(moderator) .mnlfaScalar(moderator[["variable"]]), "")
  nominal    <- options[["moderators.types"]] == "nominal"
  nGroups    <- options[["splitContinuousVariablesIntoGroups"]]
  values     <- list()
  for (moderator in moderators) {
    value <- as.character(dataset[[moderator]])
    if (!moderator %in% moderators[nominal]) {
      value <- suppressWarnings(as.numeric(value))
      value[!is.finite(value)] <- NA
    }
    values[[moderator]] <- value
  }
  present <- Reduce(`&`, lapply(values, Negate(is.na)), rep(TRUE, nrow(dataset)))

  splits <- list()
  parts  <- list()
  keys   <- list()    # the order of the groups: nominal levels alphabetically, then groups of the scale moderators
  for (moderator in c(moderators[nominal], moderators[!nominal])) {
    name  <- jaspBase::decodeColNames(moderator)
    value <- values[[moderator]]
    part  <- paste0(name, "_", value)
    if (!moderator %in% moderators[nominal]) {
      distinct <- sort(unique(value[present]))
      if (length(distinct) <= nGroups) {
        # Few values: each value forms a group.
        bin <- match(value, distinct)
        splits[[name]] <- list(values = distinct)
      } else {
        cuts <- unique(stats::quantile(value[present], probs = seq_len(nGroups - 1) / nGroups, names = FALSE))
        bin  <- findInterval(value, cuts, left.open = TRUE) + 1
        splits[[name]] <- list(cuts = cuts, groups = length(unique(bin[present])))
      }
      part <- paste0(name, "_nominal_", bin)
    }
    part[!present]     <- NA
    parts[[moderator]] <- part
    keys[[moderator]]  <- if (moderator %in% moderators[nominal]) value else bin
  }
  group <- do.call(paste, c(unname(parts), sep = ":"))
  group[!present] <- NA
  sorted <- if (length(keys) > 0) group[do.call(order, unname(keys))] else group
  return(list(data = data, group = group, groups = unique(sorted[!is.na(sorted)]), scale = values[moderators[!nominal]],
              splits = splits, ordinal = items[["ordinal"]]))
}

# Fits one group: continuous indicators are replaced by their residuals from a regression on the scale moderators;
# with ordinal indicators the regression is part of the model (WLSMV), as subtracting is not possible for categories.
# `regressors` holds the scale moderators that vary within the group (complete cases only).
.mnlfaFitGroup <- function(fitArgs, data, regressors, ordinal) {
  if (ncol(regressors) > 0) {
    if (ordinal) {
      fitArgs[["model"]] <- paste0(fitArgs[["model"]], "\n", paste(names(data), collapse = " + "), " ~ ",
                                   paste(names(regressors), collapse = " + "))
      data <- cbind(data, regressors)
    } else {
      data[] <- as.data.frame(qr.resid(qr(cbind(1, as.matrix(regressors))), as.matrix(data)))
    }
  }
  return(do.call(lavaan::cfa, c(fitArgs, list(data = data))))
}

# The residual correlation of the MNLFA models (two indicators, continuous, ordinal or one of each, as data column
# names), or NULL. It is added to each group's model (lavaan: a residual covariance, on the latent-response scale for an
# ordinal indicator) and left out of the ranking of residual correlations. An invalid choice is reported by the MNLFA
# part (the specification) and ignored here.
.mnlfaGroupRescorPair <- function(options, items) {
  decoded <- stats::setNames(as.character(jaspBase::decodeColNames(items)), items)
  pair    <- vapply(c("residualCorrelationIndicator1", "residualCorrelationIndicator2"), function(name) {
    value <- .mnlfaScalar(options[[name]])
    if (is.na(value) || !nzchar(value)) NA_character_ else .mnlfaResolveIndicator(value, items, decoded)
  }, "", USE.NAMES = FALSE)
  if (anyNA(pair) || pair[1] == pair[2])
    return(NULL)
  return(pair)
}

# The largest absolute residual correlations (observed minus model-implied) of one group's fit; the pair `exclude`
# (the residual correlation in the model) is not ranked.
.mnlfaGroupLargestResiduals <- function(fit, group, n = 3, exclude = NULL) {
  residuals <- tryCatch(lavaan::lavResiduals(fit, type = "cor", zstat = FALSE, summary = FALSE), error = function(e) NULL)
  r <- if (!is.null(residuals[["cov"]])) residuals[["cov"]] else residuals[["res.cov"]]
  if (is.null(r) || nrow(r) < 2)
    return(NULL)
  if (length(exclude) == 2 && all(exclude %in% rownames(r)))
    r[exclude[1], exclude[2]] <- r[exclude[2], exclude[1]] <- NA
  r[upper.tri(r, diag = TRUE)] <- NA
  largest <- order(abs(r), decreasing = TRUE, na.last = NA)
  if (length(largest) == 0)
    return(NULL)
  largest <- largest[seq_len(min(n, length(largest)))]
  return(data.frame(model  = group,
                    item1  = jaspBase::decodeColNames(rownames(r)[row(r)[largest]]),
                    item2  = jaspBase::decodeColNames(colnames(r)[col(r)[largest]]),
                    resCor = r[largest]))
}

# Fits the groups; the state holds the rows and notes of the table.
.mnlfaFitPerGroup <- function(jaspResults, dataset, options) {

  if (!options[["checkModelFitPerGroup"]]) return()

  # The group CFAs use only the completed pair. A partial selection and the MoFIA sign leave them unchanged.
  pair   <- .mnlfaGroupRescorPair(options, .mnlfaGroupIndicators(options)[["all"]])
  cached <- jaspResults[["mainContainer"]][["checkModelFitPerGroupState"]]
  if (!is.null(cached) && identical(cached$object[["pair"]], pair)) return()
  if (!is.null(jaspResults[["groupContainer"]]))
    jaspResults[["groupContainer"]] <- NULL

  options[["factors"]] <- Filter(function(factor) length(factor[["indicators"]]) > 0, options[["factors"]])
  cases    <- .mnlfaGroupCases(dataset, options)
  groups   <- cases[["groups"]]
  complete <- stats::complete.cases(cases[["data"]])
  ordinal  <- length(cases[["ordinal"]]) > 0

  # this part is borrowed from jaspFactor
  options[["seType"]]            <- "default"
  options[["group"]]             <- ""
  options[["invarianceTesting"]] <- NULL
  cfaResult <- list(spec = .cfaCalcSpecs(cases[["data"]], options))
  fitArgs   <- list(model      = .optionsToCFAMod(options, cases[["data"]], cfaResult)[["model"]],
                    se         = cfaResult[["spec"]][["se"]],
                    std.lv     = FALSE,
                    orthogonal = FALSE,
                    missing    = "default")
  # Ordinal indicators are declared as ordered; their columns keep their categorical type.
  if (ordinal)
    fitArgs[["ordered"]] <- cases[["ordinal"]]
  # the residual correlation of the MNLFA models, in each group's model too
  if (!is.null(pair))
    fitArgs[["model"]] <- paste0(fitArgs[["model"]], "\n", pair[1], " ~~ ", pair[2])

  # we fit a model per group so we have access to all the fit indices, which we would not have if we would use
  # the lavaan built-in group functionality. Cases with a missing indicator value are left out (listwise), before the
  # detrending.
  rows         <- list()
  residuals    <- list()
  notes        <- character(0)
  detrended    <- character(0)    # the scale moderators regressed on in at least one group
  robust       <- FALSE           # robust RMSEA/CFI shown (ordinal indicators without a regression in the model)
  notAvailable <- character(0)    # groups whose RMSEA/CFI are empty by design (ordinal, regression in the model)
  for (group in groups) {
    inGroup    <- which(cases[["group"]] == group & complete)
    regressors <- as.data.frame(lapply(cases[["scale"]], `[`, inGroup), check.names = FALSE)
    regressors <- regressors[vapply(regressors, function(x) length(unique(x)) > 1, TRUE)]
    detrended  <- union(detrended, names(regressors))
    inModel    <- ordinal && ncol(regressors) > 0
    titles     <- .mnlfaGroupFitTitles(ordinal, robust = ordinal && !inModel)
    values     <- stats::setNames(rep(NA_real_, length(titles)), names(titles))
    # A group with no more cases than indicators has no usable sample correlation matrix (lavaan still "fits" it, with
    # correlations of about 1 and meaningless residuals): it is not fitted.
    if (length(inGroup) <= ncol(cases[["data"]])) {
      notes <- c(notes, gettextf("Group %1$s has %2$d cases with all indicators observed, not more than its %3$d indicators; it is not fitted.",
                                 group, length(inGroup), ncol(cases[["data"]])))
      rows[[group]] <- data.frame(model = group, N = length(inGroup), as.list(values))
      next
    }
    fit        <- try(.mnlfaFitGroup(fitArgs, cases[["data"]][inGroup, , drop = FALSE], regressors, ordinal), silent = TRUE)
    if (isTryError(fit)) {
      notes <- c(notes, gettextf("The model for group %1$s could not be fitted: %2$s", group,
                                 trimws(gsub("\\s+", " ", jaspBase::.extractErrorMessage(fit)))))
    } else if (!fit@optim$converged) {
      notes <- c(notes, gettextf("The model for group %s did not converge.", group))
    } else {
      values      <- .mnlfaGroupFitMeasures(fit, ordinal, robust = !inModel)
      empty       <- if (inModel) c("rmsea", "cfi") else character(0)
      notComputed <- setdiff(names(titles)[is.na(values)], empty)
      # A measure lavaan cannot compute (e.g. the robust RMSEA when its computation fails) stays empty, with a note.
      if (length(notComputed) > 0)
        notes <- c(notes, gettextf("Group %1$s: %2$s could not be computed.", group,
                                   paste(titles[notComputed], collapse = ", ")))
      robust           <- robust || (ordinal && !inModel)
      notAvailable     <- c(notAvailable, if (inModel) group)
      if (!isTRUE(tryCatch(lavaan::lavInspect(fit, "post.check"), error = function(e) FALSE)))
        notes <- c(notes, gettextf("Group %s: the solution is not admissible (an estimated variance is negative, or a correlation matrix is not positive definite); interpret its fit with caution.",
                                   group))
      largest <- .mnlfaGroupLargestResiduals(fit, group, exclude = pair)
      # A residual correlation is a difference of two correlations: outside [-2, 2] the fit is numerically degenerate.
      if (!is.null(largest) && any(!is.finite(largest[["resCor"]]) | abs(largest[["resCor"]]) > 2))
        notes <- c(notes, gettextf("Group %s: its residual correlations are outside the possible range (the fit is numerically degenerate) and are not listed.",
                                   group))
      else
        residuals[[group]] <- largest
    }
    rows[[group]] <- data.frame(model = group, N = length(inGroup), as.list(values))
  }

  for (name in names(cases[["splits"]])) {
    split <- cases[["splits"]][[name]]
    if (!is.null(split[["values"]])) {
      if (length(split[["values"]]) > 2)
        notes <- c(notes, gettextf("%1$s has %2$s values; each value forms a group (group 1 has the lowest value).",
                                   name, length(split[["values"]])))
      next
    }
    cuts <- paste(vapply(signif(split[["cuts"]], 4), format, ""), collapse = ", ")
    notes <- c(notes, if (options[["splitContinuousVariablesIntoGroups"]] == 2)
      gettextf("%1$s was split at its median (%2$s); group 1 has the lower values.", name, cuts)
    else
      gettextf("%1$s was split at its quantiles (%2$s); group 1 has the lowest values.", name, cuts))
    if (split[["groups"]] < options[["splitContinuousVariablesIntoGroups"]])
      notes <- c(notes, gettextf("Because of tied values, %1$s forms %2$s instead of %3$s groups.", name,
                                 split[["groups"]], options[["splitContinuousVariablesIntoGroups"]]))
  }
  if (!is.null(pair))
    notes <- c(notes, gettextf("Each group's model includes the residual correlation of %1$s and %2$s, as the MNLFA models do; this pair is not ranked among the largest residual correlations.",
                               jaspBase::decodeColNames(pair[1]), jaspBase::decodeColNames(pair[2])))
  excluded <- sum(is.na(cases[["group"]]))
  if (excluded > 0)
    notes <- c(notes, sprintf(ngettext(excluded, "%d case with a missing moderator value is in no group.",
                                       "%d cases with a missing moderator value are in no group."), excluded))
  incomplete <- sum(!complete & !is.na(cases[["group"]]))
  if (incomplete > 0)
    notes <- c(notes, sprintf(ngettext(incomplete,
      "%d case with a missing indicator value is left out of its group (listwise deletion).",
      "%d cases with a missing indicator value are left out of their groups (listwise deletion)."), incomplete))

  state <- createJaspState(list(pair         = pair,
                                rows         = do.call(rbind, unname(rows)),
                                residuals    = do.call(rbind, unname(residuals)),
                                notes        = notes,
                                detrended    = jaspBase::decodeColNames(detrended),
                                ordinal      = ordinal,
                                robust       = robust,
                                notAvailable = notAvailable))
  state$dependOn(options = c("splitContinuousVariablesIntoGroups", "checkModelFitPerGroup"))
  jaspResults[["mainContainer"]][["checkModelFitPerGroupState"]] <- state

  return()
}

# Continuous indicators (ML on the detrended indicators): the standard test and the indices based on it. Ordinal
# indicators (WLSMV): the scaled and shifted test and the SRMR. Their RMSEA and CFI stay empty when the regression on
# the moderators is part of the model: lavaan computes no robust versions for categorical data (Savalei, 2021) with
# covariates in the model, and the unscaled DWLS statistic and the RMSEA and CFI based on it indicate much better fit
# than the same data would give uncategorized (Xia & Yang, 2019; Savalei, 2021). Without that regression (only nominal
# moderators), the robust RMSEA and CFI are shown.
.mnlfaGroupFitTitles <- function(categorical, robust = categorical) {
  c(chisq  = if (categorical) gettext("\u03a7\u00b2 (scaled)") else "\u03a7\u00b2",
    df     = gettext("df"),
    pvalue = gettext("p"),
    rmsea  = if (robust) gettext("RMSEA (robust)") else gettext("RMSEA"),
    cfi    = if (robust) gettext("CFI (robust)") else gettext("CFI"),
    srmr   = gettext("SRMR"))
}

.mnlfaFitPerGroupTable <- function(jaspResults, options) {

  if (!is.null(jaspResults[["groupContainer"]][["checkModelFitPerGroupTable"]])) return()
  if (!options[["checkModelFitPerGroup"]]) return()

  fitPerGroupTable <- createJaspTable(gettext("Fit per Group Test"))
  fitPerGroupTable$info <- gettext("CFA fit statistics computed separately for each group defined by the moderators, after removing the linear trends of the indicators in the continuous moderators within each group. This checks whether the factor model fits adequately within each group before testing invariance.")
  fitPerGroupTable$position <- 1
  fitPerGroupTable$addColumnInfo(name = "model", title = gettext("Group Model"), type = "string")

  groupContainer <- createJaspContainer()
  groupContainer$position <- 1
  # The group fits live in mainContainer and are recomputed when its options (factors, indicator types,
  # moderators, ...) change; the table must follow them, not only the state's own options.
  groupContainer$dependOn(optionsFromObject = list(jaspResults[["mainContainer"]],
                                                   jaspResults[["mainContainer"]][["checkModelFitPerGroupState"]]))
  jaspResults[["groupContainer"]] <- groupContainer
  jaspResults[["groupContainer"]][["checkModelFitPerGroupTable"]] <- fitPerGroupTable

  fits <- jaspResults[["mainContainer"]][["checkModelFitPerGroupState"]][["object"]]
  if (is.null(fits[["rows"]])) {
    fitPerGroupTable$setError(gettext("No case has a value on every moderator, so there are no groups."))
    return()
  }

  categorical <- isTRUE(fits[["ordinal"]])
  titles      <- .mnlfaGroupFitTitles(categorical, robust = isTRUE(fits[["robust"]]))
  fitPerGroupTable$addColumnInfo(name = "N",      title = gettext("N"),       type = "integer")
  fitPerGroupTable$addColumnInfo(name = "chisq",  title = titles[["chisq"]],  type = "number")
  fitPerGroupTable$addColumnInfo(name = "df",     title = titles[["df"]],     type = "integer")
  fitPerGroupTable$addColumnInfo(name = "pvalue", title = titles[["pvalue"]], type = "pvalue")
  fitPerGroupTable$addColumnInfo(name = "rmsea",  title = titles[["rmsea"]],  type = "number")
  fitPerGroupTable$addColumnInfo(name = "cfi",    title = titles[["cfi"]],    type = "number")
  fitPerGroupTable$addColumnInfo(name = "srmr",   title = titles[["srmr"]],   type = "number")

  detrended <- paste(fits[["detrended"]], collapse = ", ")
  if (length(fits[["detrended"]]) > 0 && !categorical)
    fitPerGroupTable$addFootnote(gettextf("Within each group, every indicator was regressed on %s and the model was fitted to the residuals. This removes changes of the item and factor means within a group, which the MNLFA models itself.", detrended))
  if (length(fits[["detrended"]]) > 0 && categorical)
    fitPerGroupTable$addFootnote(gettextf("Within each group, the model includes a regression of every indicator on %s (WLSMV). This removes changes of the item and factor means within a group, which the MNLFA models itself. \u03a7\u00b2 is the scaled and shifted test statistic.", detrended))
  if (length(fits[["notAvailable"]]) > 0)
    fitPerGroupTable$addFootnote(gettext("RMSEA and CFI are not available for ordinal indicators with moderators in the model, and uncorrected ones overstate fit."),
                                 colNames = c("rmsea", "cfi"), rowNames = fits[["notAvailable"]])
  if (isTRUE(fits[["robust"]])) {
    fitPerGroupTable$addFootnote(gettext("With ordinal indicators, the model is estimated by WLSMV. \u03a7\u00b2 is the scaled and shifted test statistic; RMSEA and CFI are the robust versions for categorical data, which approximate the values the data would give had they not been categorized."))
    fitPerGroupTable$addCitation("Savalei, V. (2021). Improving fit indices in structural equation modeling with categorical data. Multivariate Behavioral Research, 56(3), 390-407.")
  }
  fitPerGroupTable$addCitation("Rosseel, Y. (2012). lavaan: An R Package for Structural Equation Modeling. Journal of Statistical Software, 48(2), 1-36. URL http://www.jstatsoft.org/v48/i02/")
  for (note in fits[["notes"]])
    fitPerGroupTable$addFootnote(note)
  # One row at a time: jaspTable ignores rowNames for a data.frame, and the cell footnotes above need them.
  rows <- fits[["rows"]]
  for (i in seq_len(nrow(rows)))
    fitPerGroupTable$addRows(as.list(rows[i, , drop = FALSE]), rowNames = rows[["model"]][i])

  .mnlfaGroupResidualTable(groupContainer, fits)

  return()
}

# The largest residual correlations of each group's fit, below the fit table (same container and dependencies).
.mnlfaGroupResidualTable <- function(groupContainer, fits) {

  residualTable <- createJaspTable(gettext("Largest Residual Correlations per Group"))
  residualTable$info <- gettext("The three largest residual correlations (observed minus model-implied) of each group's fit.")
  residualTable$position <- 2
  residualTable$addColumnInfo(name = "model",  title = gettext("Group Model"),          type = "string", combine = TRUE)
  residualTable$addColumnInfo(name = "item1",  title = gettext("Indicator 1"),          type = "string")
  residualTable$addColumnInfo(name = "item2",  title = gettext("Indicator 2"),          type = "string")
  residualTable$addColumnInfo(name = "resCor", title = gettext("Residual Correlation"), type = "number")
  groupContainer[["largestResidualTable"]] <- residualTable

  if (is.null(fits[["residuals"]]))
    return()
  residualTable$addFootnote(gettext("For each group, the table shows up to three correlation residuals (observed minus model-implied), ranked by absolute value with their signs retained. Large residuals may indicate local misfit. Differences in rankings across groups may reflect sampling variation."))
  residualTable$setData(fits[["residuals"]])

  return()
}

# The fit measures of one group's fit, in the order of .mnlfaGroupFitTitles(); a measure lavaan does not report or cannot
# compute is NA. lavaan's warnings about such measures are muffled: the table notes the empty cells.
# `robust = FALSE` with categorical indicators: RMSEA and CFI stay NA (see .mnlfaGroupFitTitles()).
.mnlfaGroupFitMeasures <- function(fit, categorical, robust = TRUE) {
  measures <- if (categorical)
    c(chisq = "chisq.scaled", df = "df.scaled", pvalue = "pvalue.scaled",
      rmsea = if (robust) "rmsea.robust" else NA, cfi = if (robust) "cfi.robust" else NA, srmr = "srmr")
  else
    c(chisq = "chisq", df = "df", pvalue = "pvalue", rmsea = "rmsea", cfi = "cfi", srmr = "srmr")
  all <- tryCatch(withCallingHandlers(lavaan::fitmeasures(fit),
                                      warning = function(w) invokeRestart("muffleWarning")),
                  error = function(e) NULL)
  return(vapply(measures, function(m) if (!is.na(m) && m %in% names(all)) as.numeric(all[[m]]) else NA_real_, numeric(1)))
}

##### HELPER #####
# Saves the group of each case as a data column. The column stays, and follows the moderators, while the check is off,
# so that it can be used without the table. It is removed when its option is switched off or there are no groups.
.mnlfaAddGroupingVariableToData <- function(jaspResults, dataset, options) {

  colNameR <- gettext("addedGroupVariable")
  oldNames <- jaspResults[["createdGroupNames"]]$object
  group    <- if (options[["addGroupVariableToData"]] && length(options[["moderators"]]) > 0)
    .mnlfaGroupCases(dataset, options)[["group"]]
  if (all(is.na(group))) {
    .mnlfaDeleteOwnColumns(union(colNameR, oldNames))
    return()
  }
  if (!is.null(jaspResults[["groupVariableContainer"]]))
    return()

  deps <- c("moderators", "splitContinuousVariablesIntoGroups", "addGroupVariableToData")

  # A column of this name that the analysis did not create is left alone; a message says so, and the other output stays.
  if (!.mnlfaColumnAvailable(colNameR)) {
    if (is.null(jaspResults[["groupVariableMessage"]])) {
      message <- createJaspHtml(text = gettextf("The group variable was not saved: the data already contain a column named '%s' that was not created by this analysis. Rename or remove that column, then switch 'Add group variable to data' off and on.", colNameR))
      message$dependOn(deps)
      message$position <- 1.5    # below the fit per group
      jaspResults[["groupVariableMessage"]] <- message
    }
    return()
  }
  if (!is.null(jaspResults[["groupVariableMessage"]]))
    jaspResults[["groupVariableMessage"]] <- NULL

  container <- createJaspContainer()
  container$dependOn(deps)

  container[["addedGroupVar"]] <- jaspBase::createJaspColumn(colNameR)
  # TODO: this needs ot be fixed, see also: https://github.com/jasp-stats/INTERNAL-jasp/issues/2813
  container[["addedGroupVar"]]$setNominal(group)

  jaspResults[["groupVariableContainer"]] <- container

  # a column saved under another name (e.g. in another language) is not needed anymore
  .mnlfaDeleteOwnColumns(setdiff(oldNames, colNameR))
  jaspResults[["createdGroupNames"]] <- createJaspState(colNameR)

  return()
}
