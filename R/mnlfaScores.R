#
# Copyright (C) 2013-2026 University of Amsterdam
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

# MNLFA with MoFIA: factor scores saved to the data. EAP or WLE scores of the selected model, mapped back to the data
# rows by JASP's own row mask. The columns are owned by the
# analysis: rewritten when the model or data change, removed when the option is switched off or no longer applies.

# The score output depends on the model definitions and link (through the display dependencies) and the score
# options; never on anything that refits.
.mnlfaScoreDeps <- function() {
  c(.mnlfaMofiaDisplayDeps, "factorScoreSavedToData", "factorScoreModel", "factorScoreMethod",
    "factorScoreColumnPrefix", "factorScoreStandardErrorSavedToData", "factorScoreStandardErrorColumnPostfix")
}

# Column name = prefix + factor title (the default prefix "FS_" is the form's default).
.mnlfaScoreColumnNames <- function(prefix, titles) paste0(prefix, titles)

# Whether a data column of this name may be written: it does not exist or this analysis created it. A seam for
# tests; production asks JASP.
.mnlfaColumnAvailable <- function(name) {
  return(!(jaspBase:::columnExists(name) && !jaspBase:::columnIsMine(name)))
}

# Remove data columns this analysis created earlier (never a column it does not own).
.mnlfaDeleteOwnColumns <- function(names) {
  for (name in names)
    try(if (jaspBase:::columnExists(name) && jaspBase:::columnIsMine(name))
      jaspBase:::columnDelete(name), silent = TRUE)
  return()
}

#' The factor scores of one fit as data columns
#'
#' Scores and their standard errors from `MoFIA::mofia_scores()` with `method` "EAP" (posterior standard deviations)
#' or "WLE" (1/sqrt(I)); one row per fitted case, in the order of the data JASP passed. They are mapped to the rows of
#' the dataset by JASP's original row indices `rowIndices`; rows JASP excluded stay NA. MoFIA's `row_index` is used only
#' as a consistency check: it must be `seq_len(N)` of the masked data. Returns a list of two matrices, `scores` and
#' `standardErrors`, each with `nInput` rows and one column per factor (MoFIA factor names), and `multipleRoots`, the
#' number of cases whose WLE equation has several maxima. MoFIA's warning that no WLE was found for some cases is not
#' passed on: those cases have NA, which the caller reports.
#' @noRd
.mnlfaScoreValues <- function(fit, rowIndices, nInput, method = "EAP") {
  scores    <- withCallingHandlers(MoFIA::mofia_scores(fit, method = method), warning = function(w)
    if (method == "WLE" && startsWith(conditionMessage(w), "No WLE was found")) invokeRestart("muffleWarning"))
  factors   <- fit[["model"]][["factors"]][.mnlfaFactorIndices(fit[["model"]])]   # MoFIA scores no residual factor
  sdColumns <- paste0(factors, "_sd")
  index     <- attr(scores, "row_index")
  if (nrow(scores) != length(rowIndices) || !identical(as.integer(index), seq_len(length(rowIndices))) ||
      !identical(names(scores), as.character(c(factors, sdColumns))))
    stop(gettext("The factor scores do not match the analysed cases."))
  # by position: the names can repeat (a factor named "F_sd" next to the SD column of a factor "F")
  toRows <- function(positions) {
    out <- matrix(NA_real_, nInput, length(factors), dimnames = list(NULL, factors))
    out[rowIndices, ] <- as.matrix(scores[, positions, drop = FALSE])
    return(out)
  }
  return(list(scores = toRows(seq_along(factors)), standardErrors = toRows(length(factors) + seq_along(factors)),
              multipleRoots = length(attr(scores, "multiple_roots"))))
}

#' Why WLE scores are not available for a fit, or NULL
#'
#' MoFIA's conditions of `mofia_scores(method = "WLE")`: no residual correlation, and each item loads on one factor.
#' @noRd
.mnlfaWleUnavailable <- function(fit, decoded) {
  model <- fit[["model"]]
  if (!is.null(model[["rescor"]]))
    return(gettext("No factor scores were saved: WLE scores are not available for a model with a residual correlation. Use EAP scores."))
  multi <- as.character(model[["items"]][rowSums(as.matrix(model[["loadings"]])) > 1])
  if (length(multi) == 0)
    return(NULL)
  names <- vapply(multi, function(item) if (item %in% names(decoded)) decoded[[item]] else item, "", USE.NAMES = FALSE)
  return(sprintf(ngettext(length(multi),
    "No factor scores were saved: WLE scores need each indicator to load on one factor, and %s loads on several. Use EAP scores.",
    "No factor scores were saved: WLE scores need each indicator to load on one factor, and %s load on several. Use EAP scores."),
    paste(names, collapse = ", ")))
}

# Score output that can no longer be valid (option off, nothing fitted, invalid settings): remove the columns written
# earlier and their record.
.mnlfaRemoveScoreOutput <- function(jaspResults) {
  for (key in c("mofiaFactorScoreTable", "mofiaFactorScoreColumns"))
    if (!is.null(jaspResults[[key]]))
      jaspResults[[key]] <- NULL
  previous <- jaspResults[["mofiaScoreColumnNames"]]
  if (!is.null(previous)) {
    .mnlfaDeleteOwnColumns(previous$object)
    # a column whose deletion did not succeed stays on record, so that a later run can still remove it
    left <- previous$object[vapply(previous$object, function(name) isTRUE(try(jaspBase:::columnExists(name), silent = TRUE)), TRUE)]
    jaspResults[["mofiaScoreColumnNames"]] <- if (length(left) > 0) createJaspState(left)
  }
  return()
}

# Called on runs that cannot build the scores: the columns of an output that has been invalidated are removed.
.mnlfaScoresUnavailable <- function(jaspResults) {
  if (is.null(jaspResults[["mofiaFactorScoreTable"]]))
    .mnlfaRemoveScoreOutput(jaspResults)
  return()
}

#' Factor scores saved to the data
#'
#' A table "Factor Scores" lists the written columns (factor, column, its standard error column if those are saved too,
#' cases with and without a score). No columns and
#' a footnote when no usable model is selected (refused, not fitted, or any outcome other than converged: not
#' converged, saddle point, singular, factor correlation matrix not positive definite, error). A name that exists in
#' the data without being owned by the analysis, or two columns with the same name, give an error on this table
#' only; nothing is written then and the rest of the output stays. Columns written earlier under other names are
#' removed. Built from the cached fits; never fits.
#' @noRd
.mnlfaMofiaFactorScores <- function(jaspResults, spec, prepared, models, fits, options) {
  if (!isTRUE(options[["factorScoreSavedToData"]])) {
    .mnlfaRemoveScoreOutput(jaspResults)
    return()
  }
  if (!is.null(jaspResults[["mofiaFactorScoreTable"]]))
    return()

  saveSe    <- isTRUE(options[["factorScoreStandardErrorSavedToData"]])   # absent in files saved before this option
  makeTable <- function() {
    table <- createJaspTable(gettext("Factor Scores"))
    table$dependOn(.mnlfaScoreDeps())
    table$position <- 102.8
    jaspResults[["mofiaFactorScoreTable"]] <- table
    table$addColumnInfo(name = "factor",  title = gettext("Factor"),                type = "string")
    table$addColumnInfo(name = "column",  title = gettext("Column"),                type = "string")
    if (saveSe)
      table$addColumnInfo(name = "seColumn", title = gettext("Standard error column"), type = "string")
    table$addColumnInfo(name = "scored",  title = gettext("Cases with a score"),    type = "integer")
    table$addColumnInfo(name = "missing", title = gettext("Cases without a score"), type = "integer")
    return(table)
  }

  previous <- jaspResults[["mofiaScoreColumnNames"]]$object
  finish   <- function(written) {
    stale <- setdiff(previous, written)
    .mnlfaDeleteOwnColumns(stale)
    # a column whose deletion did not succeed stays on record, so that a later run can still remove it
    left  <- stale[vapply(stale, function(name) isTRUE(try(jaspBase:::columnExists(name), silent = TRUE)), TRUE)]
    state <- createJaspState(c(written, left))   # no dependencies: the record of owned columns persists
    jaspResults[["mofiaScoreColumnNames"]] <- state
    return()
  }

  key    <- .mnlfaPlotValue(options[["factorScoreModel"]])
  label  <- .mnlfaModelLabel(key)
  # absent in files saved before this option (jaspTools runs of such files; JASP Desktop fills in the default)
  method <- if (identical(options[["factorScoreMethod"]], "wle")) "WLE" else "EAP"
  reason <- NULL
  if (!nzchar(key) || !key %in% names(models)) {
    reason <- gettext("No factor scores were saved: select an enabled model for the factor scores.")
  } else if (length(models[[key]][["errors"]]) > 0) {
    reason <- gettextf("No factor scores were saved: model %s is refused; the reason is shown in the table 'Global Invariance Fit'.", label)
  } else if (is.null(fits[[key]])) {
    reason <- gettextf("No factor scores were saved: model %s has not been fitted.", label)
  } else {
    outcome <- .mnlfaFitOutcome(fits[[key]], label, spec[["decoded"]])
    if (!identical(outcome[["outcome"]], "converged"))
      reason <- c(gettextf("No factor scores were saved: model %s did not converge to a usable solution.", label),
                  outcome[["error"]], outcome[["statusFootnotes"]])
    else if (method == "WLE")
      reason <- .mnlfaWleUnavailable(fits[[key]][["fit"]], spec[["decoded"]])
  }
  if (!is.null(reason)) {
    # no scores: the columns of an earlier run are removed first, before this run's table exists, as when the option
    # is switched off (in JASP Desktop 0.98 a column deleted after the table was attached stayed, pending)
    .mnlfaRemoveScoreOutput(jaspResults)
    table <- makeTable()
    for (note in reason)
      table$addFootnote(note)
    return()
  }
  table <- makeTable()

  titles  <- spec[["factorTitles"]]
  prefix  <- .mnlfaPlotValue(options[["factorScoreColumnPrefix"]])
  columns <- .mnlfaScoreColumnNames(prefix, titles)
  if (saveSe) {
    postfix <- options[["factorScoreStandardErrorColumnPostfix"]]
    seNames <- paste0(columns, postfix)
    columns <- c(columns, seNames)
  }
  clash   <- if (anyDuplicated(columns) > 0)
    gettextf("The factor scores cannot be saved: two columns would get the same name (%s). Check the factor titles and the standard error postfix.",
             paste(unique(columns[duplicated(columns)]), collapse = ", "))
  else if (!all(available <- vapply(columns, .mnlfaColumnAvailable, TRUE)))
    sprintf(ngettext(sum(!available),
      "The factor scores cannot be saved: the data already contain a column named %s that was not created by this analysis. Change the column name prefix.",
      "The factor scores cannot be saved: the data already contain columns named %s that were not created by this analysis. Change the column name prefix."),
      paste(sprintf("'%s'", columns[!available]), collapse = ", "))
  if (!is.null(clash)) {
    table$setError(clash)
    finish(character(0))
    return()
  }

  fit    <- fits[[key]][["fit"]]
  values <- tryCatch(.mnlfaScoreValues(fit, prepared[["rowIndices"]], prepared[["nInput"]], method),
                     error = function(e) e)
  if (inherits(values, "error")) {
    table$addFootnote(gettextf("No factor scores were saved: MoFIA could not compute them (%s).", conditionMessage(values)))
    finish(character(0))
    return()
  }

  columnContainer <- createJaspContainer()
  columnContainer$dependOn(.mnlfaScoreDeps())
  jaspResults[["mofiaFactorScoreColumns"]] <- columnContainer
  factors <- spec[["factorNames"]]
  scores  <- values[["scores"]][, factors, drop = FALSE]
  data    <- if (saveSe) cbind(scores, values[["standardErrors"]][, factors, drop = FALSE]) else scores
  # Adding a column remaps encoded names in Desktop. Write existing columns before any additions so their
  # values cannot land in a new column. Each new column is written immediately after it is created.
  existing <- vapply(columns, jaspBase:::columnExists, TRUE)
  for (i in order(!existing)) {
    column <- columns[i]
    columnContainer[[column]] <- jaspBase::createJaspColumn(column)
    columnContainer[[column]]$setScale(data[, i])
  }

  missing <- as.integer(colSums(is.na(scores)))
  rows <- data.frame(factor = titles, column = columns[seq_along(factors)], scored = nrow(scores) - missing,
                     missing = missing)
  if (saveSe)
    rows$seColumn <- seNames
  table$setData(rows)
  if (method == "EAP") {
    table$addFootnote(gettextf("Expected a posteriori (EAP) factor scores of model %s, saved to the data. The scores include the moderated factor means and variances; their posterior standard deviations do not include parameter uncertainty.",
                               label))
    if (saveSe)
      table$addFootnote(gettext("The standard error of a score is its posterior standard deviation."))
  } else {
    table$addFootnote(gettextf("Weighted likelihood estimates (WLE) of the factors of model %s, saved to the data. They use each case's moderated indicator parameters but not the moderated factor means and variances, and are on the scale of the factors at moderator value 0 (the mean of standardized moderators, the reference level of nominal ones).",
                               label))
    if (saveSe)
      table$addFootnote(gettext("The standard error of a WLE score is 1/\u221AI, with I the test information at the score; this large-sample approximation is poor with few indicators or extreme response patterns."))
    if (anyNA(values[["scores"]][prepared[["rowIndices"]], , drop = FALSE]))
      table$addFootnote(gettext("Analysed cases without a score on a factor have no observed indicator of that factor, or no WLE was found for them."))
    if (values[["multipleRoots"]] > 0)
      table$addFootnote(sprintf(ngettext(values[["multipleRoots"]],
        "For %d case the WLE equation has several maxima; the one with the largest weighted likelihood is used.",
        "For %d cases the WLE equation has several maxima; the one with the largest weighted likelihood is used."),
        values[["multipleRoots"]]))
  }
  if (prepared[["nInput"]] > length(prepared[["rowIndices"]]))
    table$addFootnote(gettext("Cases excluded from the analysis (a missing moderator value or no observed indicator) have no score."))
  finish(columns)
  return()
}
