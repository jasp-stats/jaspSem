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

# MNLFA with MoFIA: model construction and pre-check messages, fitting with one state per model, "Show syntax", and
# the legacy paths. The fit table is in mnlfaFitTable.R, the parameter tables in mnlfaParameterTables.R, the plots and
# factor scores in mnlfaPlots.R and mnlfaScores.R.

# Options that define the data and the moderator design of every MoFIA model.
.mnlfaBaseDeps <- c("factors", "moderators", "moderatorInteractionTerms", "indicatorPreprocessing")

# The residual correlation: part of every model's definition (not of the prepared data).
.mnlfaRescorDeps <- c("residualCorrelationIndicator1", "residualCorrelationIndicator2", "residualCorrelationSign")

# The threshold spacing: part of every model's definition.
.mnlfaSpacingDeps <- "thresholdSpacing"

# Options that define all enabled models together; the display of the MoFIA results depends on them.
.mnlfaMofiaModelDeps <- c(.mnlfaBaseDeps, .mnlfaRescorDeps, .mnlfaSpacingDeps, "includeIndividualModerationsList", "invarianceTestConfigural",
                          "invarianceTestMetric", "invarianceTestScalar", "invarianceTestStrict",
                          "invarianceTestCustom")

# The "Model Specification" container also depends on the link, so that it exists only while every fit
# state it was built from is still valid (the Sync-off display relies on this).
.mnlfaMofiaDisplayDeps <- c(.mnlfaMofiaModelDeps, "categoricalIndicatorLink")

#' The MoFIA part of the analysis
#'
#' Builds every enabled model, fits the accepted ones (only with Sync on: `fitModels`) and shows the
#' pre-check messages, the fit table, the parameter tables, the plots and the syntax. With Sync off, output of the
#' last synchronized run is rebuilt from the cached states as long as it is still valid (its container exists);
#' nothing is fitted then. Returns what the factor-score columns need (`ready` FALSE when no valid model output
#' exists); the columns themselves are written last in the run (`.mnlfaMofiaScoreColumns`).
#' @noRd
.mnlfaMofiaAnalysis <- function(jaspResults, dataset, options, fitModels) {

  # Development builds of this rework showed interim estimates tables, now replaced by the parameter tables; an
  # analysis saved with such a build must not keep them.
  if (!is.null(jaspResults[["mofiaEstimatesContainer"]]))
    jaspResults[["mofiaEstimatesContainer"]] <- NULL

  notReady    <- list(ready = FALSE)
  waitForSync <- !fitModels && is.null(jaspResults[["mofiaContainer"]])
  if (waitForSync) {
    .mnlfaEmptyFitTable(jaspResults, options, waitForSync = TRUE)
    return(notReady)
  }

  container <- jaspResults[["mofiaContainer"]]
  if (is.null(container)) {
    container <- createJaspContainer(gettext("Model Specification"))
    container$dependOn(.mnlfaMofiaDisplayDeps)
    container$position <- 100
    jaspResults[["mofiaContainer"]] <- container
  }
  # The section shows only what needs attention (invalid settings, data notes, a model's notes and warnings). Without
  # any, it keeps no title and so shows nothing; it stays in place because the Sync-off display relies on it.
  on.exit(container$title <- if (container$length() > 0) gettext("Model Specification") else "", add = TRUE)

  spec     <- .mnlfaReadSpec(options, dataset)
  prepared <- if (length(spec[["errors"]]) == 0) .mnlfaMofiaPreparedState(jaspResults, spec, dataset)
  errors   <- c(spec[["errors"]], prepared[["errors"]])
  if (length(errors) > 0) {
    .mnlfaEmptyFitTable(jaspResults, options)
    if (is.null(container[["specificationError"]])) {
      errorHtml <- createJaspHtml(text = paste(.mnlfaHtmlEscape(errors), collapse = "<br>"),
                                  title = gettext("The model specification cannot be used"))
      errorHtml$position <- 1
      container[["specificationError"]] <- errorHtml
    }
    return(notReady)
  }

  if (length(prepared[["footnotes"]]) > 0 && is.null(container[["dataNotes"]])) {
    notes <- createJaspHtml(text = paste(.mnlfaHtmlEscape(prepared[["footnotes"]]), collapse = "<br>"),
                            title = gettext("Data"))
    notes$position <- 1
    container[["dataNotes"]] <- notes
  }

  if (length(spec[["rescorNote"]]) > 0 && is.null(container[["rescorNote"]])) {
    note <- createJaspHtml(text = .mnlfaHtmlEscape(spec[["rescorNote"]]), title = gettext("Residual correlation"))
    note$position <- 2
    container[["rescorNote"]] <- note
  }

  if (length(spec[["models"]]) == 0) {
    .mnlfaEmptyFitTable(jaspResults, options)
    if (is.null(container[["noModels"]]))
      container[["noModels"]] <- createJaspHtml(text = gettext("Select at least one invariance model."))
    return(notReady)
  }

  models <- lapply(stats::setNames(names(spec[["models"]]), names(spec[["models"]])),
                   function(key) .mnlfaMofiaModelState(jaspResults, spec, prepared, key))
  # the original values of the two-valued moderators (they enter the model coded 0/1), for the labels of groups
  binary <- lapply(Filter(function(info) identical(info[["class"]], "binary"), prepared[["moderatorInfo"]]),
                   `[[`, "binaryValues")
  cached  <- .mnlfaMofiaCachedFits(jaspResults, spec, models, binary)
  fits    <- cached[["fits"]]
  pending <- if (fitModels) cached[["toFit"]] else character(0)
  nPending <- length(pending)
  if (nPending > 0L) {
    label <- if (nPending == 1L) gettextf("Fitting the %1$s model", .mnlfaModelLabel(pending[1L]))
             else gettext("Fitting invariance models")
    # Starting the progress bar also sends the initial fit table to Desktop.
    .mnlfaMofiaFitTable(jaspResults, spec, prepared, models, fits, options, pending)
    jaspBase::startProgressbar(nPending, label = label)
    for (i in seq_along(pending)) {
      key <- pending[i]
      fits[[key]] <- .mnlfaMofiaFitState(jaspResults, spec, models[[key]], key, binary)
      .mnlfaMofiaFitTable(jaspResults, spec, prepared, models, fits, options, pending[-seq_len(i)])
      jaspBase::progressbarTick()
    }
  }

  for (k in seq_along(models))
    .mnlfaMofiaModelMessages(container, models[[k]], fits[[names(models)[k]]], names(models)[k], k, options)
  if (is.null(jaspResults[["mofiaFitTable"]]))
    .mnlfaMofiaFitTable(jaspResults, spec, prepared, models, fits, options)
  .mnlfaRescorTable(jaspResults, spec, models, fits)
  .mnlfaMofiaParameterTables(jaspResults, spec, prepared, models, fits, options)
  .mnlfaMofiaPlots(jaspResults, spec, prepared, models, fits, options)
  .mnlfaMofiaSyntaxOutput(jaspResults, spec, prepared, models, options)
  return(list(ready = TRUE, spec = spec, prepared = prepared, models = models, fits = fits))
}

#' The factor-score columns, written or removed as the last step of a run
#'
#' Creating or deleting a data column makes JASP refresh its column-name encoding while the analysis is running; names
#' decoded afterwards in the same run (the legacy fit-per-group preparation) then no longer match, which ended the
#' analysis with an error and lost its cached fits (observed in JASP Desktop 0.98.1). The columns are therefore
#' changed only after every other output of the run, as jaspFactor's CFA does. `mofia`: the result of
#' `.mnlfaMofiaAnalysis`, or NULL when the analysis has no model specification.
#' @noRd
.mnlfaMofiaScoreColumns <- function(jaspResults, mofia, options) {
  if (isTRUE(mofia[["ready"]]))
    .mnlfaMofiaFactorScores(jaspResults, mofia[["spec"]], mofia[["prepared"]], mofia[["models"]], mofia[["fits"]],
                            options)
  else
    .mnlfaScoresUnavailable(jaspResults)
  return()
}

# The prepared data, cached; they depend on the base options only. A cached copy is used only while it holds the
# current (encoded) column names of the indicators and moderators: JASP's column encoding can change between runs
# without any option changing (the dependencies compare the visible names), and a stale copy then made every model
# rebuilt from it fail with "Not in the data" (Desktop check of 15 Dec 2026, after a sign change). A copy whose
# preparation stopped with errors is rebuilt as well; preparing the data is cheap.
.mnlfaMofiaPreparedState <- function(jaspResults, spec, dataset) {
  cached <- jaspResults[["mofiaPreparedState"]]
  if (!is.null(cached) && .mnlfaPreparedIsCurrent(cached$object, spec))
    return(cached$object)

  prepared <- .mnlfaPrepareData(spec, dataset)
  state    <- createJaspState(prepared)
  state$dependOn(.mnlfaBaseDeps)
  jaspResults[["mofiaPreparedState"]] <- state
  return(prepared)
}

# Whether cached prepared data can be used for 'spec': prepared without errors, and their data hold every indicator and
# moderator column under the name the current run uses.
.mnlfaPreparedIsCurrent <- function(prepared, spec) {
  if (!is.list(prepared) || length(prepared[["errors"]]) > 0 || !is.data.frame(prepared[["data"]]))
    return(FALSE)
  all(c(spec[["indicators"]], spec[["moderatorVariables"]]) %in% names(prepared[["data"]]))
}

#' The state of one model: specification, pre-checks and the MoFIA model
#'
#' The state depends on the base options, the residual correlation and the model's own switch. Its own subtree of
#' `includeIndividualModerationsList` enters through `signature`, the model's specification as read from
#' that subtree: a stale signature rebuilds the state, while changes to other models' settings leave it
#' alone (the tree holds one entry per enabled model, so a positional nested dependency would shift).
#' @noRd
.mnlfaMofiaModelState <- function(jaspResults, spec, prepared, key) {
  stateKey  <- paste0("mofiaModelState_", key)
  signature <- list(model = spec[["models"]][[key]], rescor = spec[["rescor"]])
  cached    <- jaspResults[[stateKey]]
  if (!is.null(cached) && identical(cached$object[["signature"]], signature))
    return(cached$object)

  m      <- spec[["models"]][[key]]
  result <- list(signature = signature, errors = m[["errors"]], warnings = character(0), footnotes = m[["footnotes"]],
                 mofiaWarnings = character(0), mofiaModel = NULL, args = NULL)
  if (length(m[["errors"]]) == 0) {
    args  <- .mnlfaModelArgs(spec, prepared, key)
    check <- .mnlfaCheckIdentification(spec, prepared, key, args)
    result[["errors"]]        <- check[["errors"]]
    result[["warnings"]]      <- check[["warnings"]]
    result[["mofiaWarnings"]] <- check[["mofiaWarnings"]]
    result[["mofiaModel"]]    <- check[["mofiaModel"]]
    result[["args"]]          <- args[names(args) != "data"]
  }
  state <- createJaspState(result)
  state$dependOn(c(.mnlfaBaseDeps, .mnlfaRescorDeps, .mnlfaSpacingDeps, key))
  jaspResults[[stateKey]] <- state
  return(result)
}

#' Reusable fits and the keys of accepted models that still need to be fitted
#'
#' A fit state's dependencies handle shared changes. Its signature handles changes to its own
#' moderation settings without invalidating sibling fits.
#' @noRd
.mnlfaMofiaCachedFits <- function(jaspResults, spec, models, binary) {
  fits  <- stats::setNames(vector("list", length(models)), names(models))
  toFit <- character(0)
  for (key in names(models)) {
    if (length(models[[key]][["errors"]]) > 0 || is.null(models[[key]][["mofiaModel"]]))
      next
    cached <- jaspResults[[paste0("mofiaFitState_", key)]]
    result <- cached$object
    if (!is.null(result) && identical(result[["signature"]], .mnlfaFitSignature(spec, key))) {
      if (!is.null(result[["fit"]]))
        attr(result[["fit"]], "jaspBinaryValues") <- binary
      fits[[key]] <- result
    } else {
      toFit <- c(toFit, key)
    }
  }
  return(list(fits = fits, toFit = toFit))
}

.mnlfaMofiaFitState <- function(jaspResults, spec, model, key, binary) {
  result <- .mnlfaFitModel(model[["mofiaModel"]], spec[["link"]])
  result[["signature"]] <- .mnlfaFitSignature(spec, key)
  if (!is.null(result[["fit"]]))
    attr(result[["fit"]], "jaspBinaryValues") <- binary
  state <- createJaspState(result)
  state$dependOn(c(.mnlfaBaseDeps, .mnlfaRescorDeps, .mnlfaSpacingDeps, key, "categoricalIndicatorLink"))
  jaspResults[[paste0("mofiaFitState_", key)]] <- state
  return(result)
}

.mnlfaFitSignature <- function(spec, key) list(model = spec[["models"]][[key]], link = spec[["link"]],
                                                rescor = spec[["rescor"]], spacing = spec[["thresholdSpacing"]])

# Per model, only what is shown nowhere else: its specification footnotes (ignored settings) and, under "Show
# warnings", MoFIA's full estimation-error message (the fit table shows a short text) and MoFIA's other warnings
# (model construction and fitting). Refusals and identification warnings are in the model's row of the fit table. A
# model with nothing to report has no block. The block is rebuilt on every run (nothing is fitted here), so no block of
# an earlier option state or an earlier build stays.
.mnlfaMofiaModelMessages <- function(container, model, fit, key, position, options) {
  htmlKey <- paste0(key, "Checks")
  container[[htmlKey]] <- NULL

  mofiaWarnings   <- unique(c(model[["mofiaWarnings"]], fit[["warnings"]]))
  estimationError <- if (.mnlfaIsEstimationError(fit)) fit[["error"]]
  lines <- c(
    model[["footnotes"]],
    if (options[["warnings"]] && length(estimationError) > 0)
      gettextf("MoFIA error: %s", estimationError),
    if (options[["warnings"]] && length(mofiaWarnings) > 0)
      gettextf("MoFIA warning: %s", mofiaWarnings))
  if (length(lines) == 0)
    return()

  html <- createJaspHtml(text = paste(.mnlfaHtmlEscape(lines), collapse = "<br>"), title = .mnlfaModelLabel(key))
  html$position <- 1 + position
  container[[htmlKey]] <- html
  return()
}

.mnlfaMofiaSyntaxOutput <- function(jaspResults, spec, prepared, models, options) {
  if (!options[["showSyntax"]] || !is.null(jaspResults[["mofiaSyntaxContainer"]]))
    return()

  syntaxContainer <- createJaspContainer(gettext("Syntax"), initCollapsed = TRUE)
  syntaxContainer$dependOn(c(.mnlfaMofiaDisplayDeps, "showSyntax", "errorCalculationMethod"))
  syntaxContainer$position <- 103
  jaspResults[["mofiaSyntaxContainer"]] <- syntaxContainer

  # The link and SE choice shown in the code are taken from the current options.
  spec[["link"]]     <- options[["categoricalIndicatorLink"]]
  spec[["seChoice"]] <- options[["errorCalculationMethod"]]
  for (k in seq_along(spec[["models"]])) {
    key <- names(spec[["models"]])[k]
    if (length(spec[["models"]][[key]][["errors"]]) > 0) {
      # Invalid settings: no code, never a substitute model built from the readable rows.
      html <- createJaspHtml(text = gettext("No code is shown: the moderation settings of this model are invalid (see the table 'Global Invariance Fit')."),
                             title = .mnlfaModelLabel(key))
    } else {
      refused <- length(models[[key]][["errors"]]) > 0
      code    <- .mnlfaSyntax(spec, prepared, key, fit = !refused)
      # JASP's results page typesets with MathJax, which turns "\\" into "\"
      # and reads "$...$" as math; "mathjax_ignore" keeps the code exactly as generated, so it stays runnable as shown.
      html    <- createJaspHtml(text = .mnlfaHtmlEscape(code), elementType = "pre",
                                class = "jasp-code mathjax_ignore", title = .mnlfaModelLabel(key))
    }
    html$position <- k
    syntaxContainer[[paste0(key, "Syntax")]] <- html
  }
  return()
}
