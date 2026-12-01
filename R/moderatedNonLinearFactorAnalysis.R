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
  return()
}

##### FIT PER GROUP #####
# One CFA per group (lavaan). The groups are the combinations of the levels of the nominal moderators and of equal-width
# ranges of the scale moderators. Squares, cubes and interactions form no groups.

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
#' the group of each case, NA if a moderator value is missing. `splits`: per scale moderator with more than two values,
#' where it was split.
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
  splits     <- list()
  parts      <- list()
  for (moderator in c(moderators[nominal], moderators[!nominal])) {
    name   <- jaspBase::decodeColNames(moderator)
    values <- as.character(dataset[[moderator]])
    part   <- paste0(name, "_", values)
    if (!moderator %in% moderators[nominal]) {
      values <- as.numeric(values)
      values[!is.finite(values)] <- NA
      limits <- if (all(is.na(values))) c(0, 0) else range(values, na.rm = TRUE)
      breaks <- seq(limits[1], limits[2], length.out = options[["splitContinuousVariablesIntoGroups"]] + 1)
      bin    <- pmax(1, findInterval(values, breaks[-length(breaks)], left.open = TRUE))
      part   <- paste0(name, "_nominal_", bin)
      if (length(unique(values[!is.na(values)])) > 2)
        splits[[name]] <- breaks[-c(1, length(breaks))]
    }
    part[is.na(values)]  <- NA
    parts[[moderator]]   <- part
  }
  group <- do.call(paste, c(unname(parts), sep = ":"))
  group[Reduce(`|`, lapply(parts, is.na))] <- NA
  return(list(data = data, group = group, splits = splits, ordinal = items[["ordinal"]]))
}

# Fits the groups; the state holds the rows and notes of the table.
.mnlfaFitPerGroup <- function(jaspResults, dataset, options) {

  if (!is.null(jaspResults[["mainContainer"]][["checkModelFitPerGroupState"]])) return()
  if (!options[["checkModelFitPerGroup"]]) return()

  options[["factors"]] <- Filter(function(factor) length(factor[["indicators"]]) > 0, options[["factors"]])
  cases    <- .mnlfaGroupCases(dataset, options)
  groups   <- unique(cases[["group"]][!is.na(cases[["group"]])])
  complete <- stats::complete.cases(cases[["data"]])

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
  if (length(cases[["ordinal"]]) > 0)
    fitArgs[["ordered"]] <- cases[["ordinal"]]

  # we fit a model per group so we have access to all the fit indices, which we would not have if we would use
  # the lavaan built-in group functionality
  titles <- .mnlfaGroupFitTitles(length(cases[["ordinal"]]) > 0)
  rows   <- list()
  notes  <- character(0)
  for (group in groups) {
    inGroup <- which(cases[["group"]] == group)
    fit     <- try(do.call(lavaan::cfa, c(fitArgs, list(data = cases[["data"]][inGroup, , drop = FALSE]))), silent = TRUE)
    values  <- stats::setNames(rep(NA_real_, length(titles)), names(titles))
    if (isTryError(fit)) {
      notes <- c(notes, gettextf("The model for group %1$s could not be fitted: %2$s", group,
                                 trimws(gsub("\\s+", " ", jaspBase::.extractErrorMessage(fit)))))
    } else if (!fit@optim$converged) {
      notes <- c(notes, gettextf("The model for group %s did not converge.", group))
    } else {
      values      <- .mnlfaGroupFitMeasures(fit, length(cases[["ordinal"]]) > 0)
      notComputed <- names(titles)[is.na(values)]
      # A measure lavaan cannot compute (e.g. the robust RMSEA when its computation fails) stays empty, with a note.
      if (length(notComputed) > 0)
        notes <- c(notes, gettextf("Group %1$s: %2$s could not be computed.", group,
                                   paste(titles[notComputed], collapse = ", ")))
    }
    rows[[group]] <- data.frame(model = group, N = sum(complete[inGroup]), as.list(values))
  }

  for (name in names(cases[["splits"]]))
    notes <- c(notes, gettextf("%1$s was split into ranges of equal width at %2$s; range 1 has the lowest values.", name,
                               paste(vapply(signif(cases[["splits"]][[name]], 4), format, ""), collapse = ", ")))
  excluded <- sum(is.na(cases[["group"]]))
  if (excluded > 0)
    notes <- c(notes, sprintf(ngettext(excluded, "%d case with a missing moderator value is in no group.",
                                       "%d cases with a missing moderator value are in no group."), excluded))
  incomplete <- sum(!complete & !is.na(cases[["group"]]))
  if (incomplete > 0)
    notes <- c(notes, sprintf(ngettext(incomplete,
      "%d case with a missing indicator value is left out of its group (listwise deletion).",
      "%d cases with a missing indicator value are left out of their groups (listwise deletion)."), incomplete))

  state <- createJaspState(list(rows = do.call(rbind, unname(rows)), notes = notes))
  state$dependOn(options = c("splitContinuousVariablesIntoGroups", "checkModelFitPerGroup"))
  jaspResults[["mainContainer"]][["checkModelFitPerGroupState"]] <- state

  return()
}

# Continuous indicators (ML): the standard test and the indices based on it. Ordinal indicators (WLSMV): the scaled
# and shifted test and the robust RMSEA and CFI for categorical data (Savalei, 2021), taken from the same fits. The
# unscaled DWLS statistic and the RMSEA and CFI based on it indicate much better fit with categorical data than the
# same data would give uncategorized (Xia & Yang, 2019; Savalei, 2021).
.mnlfaGroupFitTitles <- function(categorical) {
  c(chisq  = if (categorical) gettext("\u03a7\u00b2 (scaled)") else "\u03a7\u00b2",
    df     = gettext("df"),
    pvalue = gettext("p"),
    rmsea  = if (categorical) gettext("RMSEA (robust)") else gettext("RMSEA"),
    cfi    = if (categorical) gettext("CFI (robust)") else gettext("CFI"),
    srmr   = gettext("SRMR"))
}

.mnlfaFitPerGroupTable <- function(jaspResults, options) {

  if (!is.null(jaspResults[["groupContainer"]][["checkModelFitPerGroupTable"]])) return()
  if (!options[["checkModelFitPerGroup"]]) return()

  fitPerGroupTable <- createJaspTable(gettext("Fit per Group Test"))
  fitPerGroupTable$info <- gettext("CFA fit statistics computed separately for each group defined by the moderator. This checks whether the baseline factor model fits adequately within each group before testing invariance.")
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

  categorical <- length(.mnlfaGroupIndicators(options)[["ordinal"]]) > 0
  titles      <- .mnlfaGroupFitTitles(categorical)
  fitPerGroupTable$addColumnInfo(name = "N",      title = gettext("N"),       type = "integer")
  fitPerGroupTable$addColumnInfo(name = "chisq",  title = titles[["chisq"]],  type = "number")
  fitPerGroupTable$addColumnInfo(name = "df",     title = titles[["df"]],     type = "integer")
  fitPerGroupTable$addColumnInfo(name = "pvalue", title = titles[["pvalue"]], type = "pvalue")
  fitPerGroupTable$addColumnInfo(name = "rmsea",  title = titles[["rmsea"]],  type = "number")
  fitPerGroupTable$addColumnInfo(name = "cfi",    title = titles[["cfi"]],    type = "number")
  fitPerGroupTable$addColumnInfo(name = "srmr",   title = titles[["srmr"]],   type = "number")

  if (categorical) {
    fitPerGroupTable$addFootnote(gettext("With ordinal indicators, lavaan estimates the model by WLSMV. \u03a7\u00b2 is the scaled and shifted test statistic; RMSEA and CFI are the robust versions for categorical data, which approximate the values the data would give had they not been categorized."))
    fitPerGroupTable$addCitation("Savalei, V. (2021). Improving fit indices in structural equation modeling with categorical data. Multivariate Behavioral Research, 56(3), 390-407.")
  }
  for (note in fits[["notes"]])
    fitPerGroupTable$addFootnote(note)
  fitPerGroupTable$setData(fits[["rows"]])

  return()
}

# The fit measures of one group's fit, in the order of .mnlfaGroupFitTitles(); a measure lavaan does not report or cannot
# compute is NA. lavaan's warnings about such measures are muffled: the table notes the empty cells.
.mnlfaGroupFitMeasures <- function(fit, categorical) {
  measures <- if (categorical)
    c(chisq = "chisq.scaled", df = "df.scaled", pvalue = "pvalue.scaled", rmsea = "rmsea.robust", cfi = "cfi.robust",
      srmr = "srmr")
  else
    c(chisq = "chisq", df = "df", pvalue = "pvalue", rmsea = "rmsea", cfi = "cfi", srmr = "srmr")
  all <- tryCatch(withCallingHandlers(lavaan::fitmeasures(fit),
                                      warning = function(w) invokeRestart("muffleWarning")),
                  error = function(e) NULL)
  return(vapply(measures, function(m) if (m %in% names(all)) as.numeric(all[[m]]) else NA_real_, numeric(1)))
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
