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

# MNLFA with MoFIA: the parameter tables and the display labels of the moderator terms. Rows come from the indices of
# `fit$model$par`, labels from the model's design; names are never parsed. The row builder and the labels are pure
# functions; tests call them via jaspSem:::.

# Display switches of the parameter tables, in table order, and the table of each switch.
.mnlfaParameterSwitches <- c(parameterEstimatesLoadings          = "loadings",
                             parameterEstimatesIntercepts        = "intercepts",
                             parameterEstimatesResidualVariances = "residualVariances",
                             parameterEstimatesFactorVariance    = "factorVariances",
                             parameterEstimatesFactorMeans       = "factorMeans",
                             parameterEstimatesFactorCovariances = "factorCorrelations")

# The tables depend on the model definition and link (through the display dependencies), the SE choice, alpha and
# the switches; never on anything that refits.
.mnlfaParameterTableDeps <- function() {
  c(.mnlfaMofiaDisplayDeps, "errorCalculationMethod", "parameterEstimatesAlphaLevel", names(.mnlfaParameterSwitches),
    "parameterEstimatesAnchorSensitivity")
}

#' The parameter tables
#'
#' One container "Parameter Estimates" with one container per fitted model and in it one table per ticked switch.
#' Refused and unfitted models have none (their fit-table row says why); a model whose fit failed shows the error in
#' one table.
#' Built from the cached fits; never fits.
#' @noRd
.mnlfaMofiaParameterTables <- function(jaspResults, spec, prepared, models, fits, options) {
  switches <- names(.mnlfaParameterSwitches)
  ticked   <- switches[vapply(switches, function(s) isTRUE(options[[s]]), TRUE)]
  if (length(ticked) == 0 || !is.null(jaspResults[["mofiaParameterContainer"]]))
    return()

  container <- createJaspContainer(gettext("Parameter Estimates"))
  container$dependOn(.mnlfaParameterTableDeps())
  container$position <- 102
  jaspResults[["mofiaParameterContainer"]] <- container

  alpha  <- options[["parameterEstimatesAlphaLevel"]]
  coding <- .mnlfaModeratorCodingNote(spec, prepared)
  titles <- stats::setNames(spec[["factorTitles"]], spec[["factorNames"]])
  # The anchor sensitivity option is nested under the factor means.
  anchorSensitivity <- isTRUE(options[["parameterEstimatesFactorMeans"]]) &&
    isTRUE(options[["parameterEstimatesAnchorSensitivity"]])
  for (k in seq_along(models)) {
    key <- names(models)[k]
    if (length(models[[key]][["errors"]]) > 0 || is.null(fits[[key]]))
      next
    label          <- .mnlfaModelLabel(key)
    modelContainer <- createJaspContainer(label)
    modelContainer$position <- k
    container[[key]] <- modelContainer

    outcome <- .mnlfaFitOutcome(fits[[key]], label, spec[["decoded"]])
    if (!is.null(outcome[["error"]])) {
      # A container's own error is not shown; the error goes on a table (create, attach, then set the error).
      errorTable <- createJaspTable(gettext("Parameter Estimates"))
      errorTable$position <- 1
      modelContainer[["error"]] <- errorTable
      errorTable$setError(outcome[["error"]])
      next
    }
    fit            <- fits[[key]][["fit"]]
    standardErrors <- .mnlfaStandardErrors(fits[[key]], outcome, options[["errorCalculationMethod"]])
    labels         <- .mnlfaTermLabels(fit[["model"]][["design"]], colnames(fit[["model"]][["X"]]), spec[["decoded"]],
                                       compactBinary = TRUE)
    built          <- .mnlfaParameterRows(fit, standardErrors, alpha, labels, titles, spec[["decoded"]],
                                          prepared[["categoryLevels"]])
    modelNotes     <- c(outcome[["statusFootnotes"]], standardErrors[["footnotes"]])
    for (s in ticked)
      .mnlfaParameterTable(modelContainer, .mnlfaParameterSwitches[[s]], match(s, names(.mnlfaParameterSwitches)),
                           built, modelNotes, coding, alpha)
    if (anchorSensitivity)
      .mnlfaAnchorSensitivityTable(modelContainer, fit, standardErrors, alpha, labels, titles, spec[["decoded"]],
                                   modelNotes, coding)
  }
  return()
}

# The table titles.
.mnlfaParameterTableTitle <- function(type, built) {
  switch(type,
         loadings           = gettext("Loadings"),
         intercepts         = if (!built[["hasThresholds"]]) gettext("Intercepts")
                              else if (built[["hasIntercepts"]]) gettext("Intercepts and Thresholds")
                              else gettext("Thresholds"),
         residualVariances  = gettext("Residual Variances"),
         factorVariances    = gettext("Factor Variances"),
         factorMeans        = gettext("Factor Means"),
         factorCorrelations = gettext("Factor Correlations"))
}

# One table of one model, with its footnotes (moderator coding, fit status, standard errors, table notes).
.mnlfaParameterTable <- function(modelContainer, type, position, built, modelNotes, coding, alpha) {
  table <- createJaspTable(.mnlfaParameterTableTitle(type, built))
  table$position <- position
  modelContainer[[type]] <- table

  if (type %in% c("loadings", "factorVariances", "factorMeans", "factorCorrelations"))
    table$addColumnInfo(name = "factor",  title = gettext("Factor"),    type = "string", combine = TRUE)
  if (type %in% c("loadings", "intercepts", "residualVariances"))
    table$addColumnInfo(name = "indicator", title = gettext("Indicator"), type = "string", combine = TRUE)
  ciTitle <- gettextf("%s%% CI", format(100 * (1 - alpha)))
  table$addColumnInfo(name = "effect",   title = gettext("Effect"),   type = "string")
  table$addColumnInfo(name = "estimate", title = gettext("Estimate"), type = "number")
  table$addColumnInfo(name = "se",       title = gettext("SE"),       type = "number")
  table$addColumnInfo(name = "z",        title = "z",                 type = "number")
  table$addColumnInfo(name = "p",        title = "p",                 type = "pvalue")
  table$addColumnInfo(name = "lower",    title = gettext("Lower"),    type = "number", overtitle = ciTitle)
  table$addColumnInfo(name = "upper",    title = gettext("Upper"),    type = "number", overtitle = ciTitle)

  rows <- built[["rows"]][built[["rows"]][["table"]] == type, , drop = FALSE]
  columns <- intersect(c("factor", "indicator", "effect", "estimate", "se", "z", "p", "lower", "upper"), names(rows))
  if (!type %in% c("loadings", "factorVariances", "factorMeans", "factorCorrelations"))
    columns <- setdiff(columns, "factor")
  if (!type %in% c("loadings", "intercepts", "residualVariances"))
    columns <- setdiff(columns, "indicator")
  for (i in seq_len(nrow(rows))) {
    rowName <- paste0("row", i)
    table$addRows(as.list(rows[i, columns, drop = FALSE]), rowNames = rowName)
    if (rows[["seMissing"]][i])
      table$addFootnote(gettext("The estimated sampling variance of this parameter is negative or not finite; its standard error, test and interval are not shown."),
                        colNames = "se", rowNames = rowName)
    if (nzchar(rows[["noteText"]][i]))
      table$addFootnote(rows[["noteText"]][i], colNames = "effect", rowNames = rowName)
  }

  for (note in .mnlfaParameterTableNotes(type, rows, built, coding))
    table$addFootnote(note)
  for (note in unique(modelNotes))
    table$addFootnote(note)
  return()
}

# Table-level footnotes per table type.
.mnlfaParameterTableNotes <- function(type, rows, built, coding) {
  notes      <- character(0)
  moderation <- any(rows[["kind"]] %in% c("moderation", "ratio", "shift"))
  if (nrow(rows) == 0) {
    notes <- switch(type,
                    residualVariances  = gettext("Residual variances are not defined for categorical indicators; the model has no continuous indicators."),
                    factorCorrelations = gettext("The model has one factor; there are no factor correlations."),
                    gettext("The model has no parameters of this type."))
    return(notes)
  }
  if (type == "intercepts") {
    if (any(rows[["kind"]] == "shift"))
      notes <- c(notes, if (is.null(built[["spacing"]])) gettext("A positive shift lowers all thresholds of the indicator.")
                        else gettext("A positive shift lowers the average threshold of the indicator."))
    if (identical(built[["spacing"]], "linear"))
      notes <- c(notes, gettext("Spacing rows: the change in the distance between two adjacent thresholds per unit of the moderator term (per standard deviation for continuous moderators); a positive value widens the category between them."))
    if (identical(built[["spacing"]], "loglinear"))
      notes <- c(notes, gettext("Spacing rows show multiplicative ratios: the distance between two adjacent thresholds is multiplied by the ratio per unit of the moderator term (per standard deviation for continuous moderators); z and p test a ratio of 1."))
    notes <- c(notes, built[["categoryNotes"]])
  }
  if (type == "residualVariances") {
    notes <- c(notes, gettext("Baseline rows show the residual variance with its standard error and interval; no z or p is shown, because a test of a residual variance of 1 depends on the scale of the indicator."))
    if (moderation)
      notes <- c(notes, gettext("Moderation rows show multiplicative ratios: the residual variance is multiplied by the ratio per unit of the moderator term (per standard deviation for continuous moderators); z and p test a ratio of 1."))
  }
  if (type == "factorVariances") {
    notes <- c(notes, gettext("The baseline factor variance is fixed to 1 for identification."))
    if (moderation)
      notes <- c(notes, gettext("Moderation rows show multiplicative ratios: the factor variance is multiplied by the ratio per unit of the moderator term (per standard deviation for continuous moderators); z and p test a ratio of 1."))
  }
  if (type == "factorMeans")
    notes <- c(notes, gettext("The baseline factor mean is fixed to 0 for identification."))
  if (type == "factorCorrelations") {
    notes <- c(notes, gettext("Rows marked (Fisher z) are on the Fisher-z scale. The row 'Baseline (r)' shows the baseline correlation r = tanh(z) and the transformed Fisher-z interval."))
  }
  if (moderation && nzchar(coding))
    notes <- c(notes, coding)
  if (length(built[["unknownBlocks"]]) > 0)
    notes <- c(notes, gettextf("Parameters of a type this version does not display were omitted: %s.",
                               paste(built[["unknownBlocks"]], collapse = ", ")))
  return(notes)
}

#' The rows of all parameter tables of one fit
#'
#' A data frame with one row per displayed row: `table` (loadings, intercepts, residualVariances, factorVariances,
#' factorMeans, factorCorrelations), `factor`, `indicator`, `effect`, `estimate`, `se`, `z`, `p`, `lower`, `upper`
#' (unrounded; NA = empty cell), `kind` (baseline, moderation, threshold, shift, ratio, fixed, correlation),
#' `parameter` (the row index in `fit$model$par`, NA for fixed rows), `seMissing` (standard errors available
#' for the model but not for this parameter), `note` (the kind of `.mnlfaParameterNotes`, "" if none) and `noteText`
#' (its row footnote, "" if none). Separation and Heywood rows keep the estimate and have no SE, z, p or interval; a
#' large threshold shift keeps its inference with the note. Linear rows: estimate, SE, z = est/SE, two-sided p, Wald
#' CI. Variance rows (residual variances, factor-variance moderation): exp(theta), SE exp(theta)*SE(theta), z and p
#' for theta (none for the baseline residual variance), CI exp(theta -/+ q SE(theta)). Correlation baselines: the
#' Fisher-z row and the row r = tanh(z) with the CI tanh(z -/+ q SE). `labels`: display labels of the model-matrix
#' columns (`.mnlfaTermLabels`), `titles`: factor titles by MoFIA factor name, `decoded`: display names of the items,
#' `categoryLevels`: the JASP level labels of the categorical items. Also returns the footnotes on unobserved and
#' sparse categories.
#' @noRd
.mnlfaParameterRows <- function(fit, standardErrors, alpha, labels, titles, decoded, categoryLevels) {
  model <- fit[["model"]]
  par   <- model[["par"]]
  theta <- unname(fit[["coefficients"]])
  if (length(theta) != nrow(par))
    stop(gettext("The coefficients of the MoFIA fit do not match its parameter table."))
  inference <- isTRUE(standardErrors[["available"]])
  se        <- if (inference) unname(standardErrors[["se"]]) else rep(NA_real_, length(theta))
  q         <- stats::qnorm(1 - alpha / 2)

  name     <- function(x) if (x %in% names(decoded)) decoded[[x]] else x
  item     <- function(j) name(model[["items"]][j])
  factorTitle <- function(d) { f <- model[["factors"]][d]; if (f %in% names(titles)) titles[[f]] else f }
  columns  <- colnames(model[["X"]])
  term     <- function(m) {
    cn <- columns[m]
    if (!is.null(labels) && cn %in% names(labels)) labels[[cn]] else name(cn)
  }

  columnLabel <- .mnlfaColumnLabeller(fit, decoded)
  notes       <- .mnlfaParameterNotes(fit)
  noteTexts   <- .mnlfaParameterNoteTexts(fit, notes, columnLabel)

  out <- list()
  add <- function(table, kind, effect, i = NA_integer_, factorLabel = "", indicatorLabel = "", fixed = NA_real_) {
    row <- list(table = table, factor = factorLabel, indicator = indicatorLabel, effect = effect, estimate = NA_real_,
                se = NA_real_, z = NA_real_, p = NA_real_, lower = NA_real_, upper = NA_real_, kind = kind,
                parameter = i, seMissing = FALSE, note = "", noteText = "")
    if (kind == "fixed") {
      row[["estimate"]] <- fixed
    } else {
      t <- theta[i]
      if (par[["name"]][i] %in% names(notes[["limits"]]))     # a verified boundary: its limit, not MoFIA's convention
        t <- notes[["limits"]][[par[["name"]][i]]]
      s <- if (notes[["withheld"]][i]) NA_real_ else se[i]     # no inference for a diverging or boundary estimate
      row[["note"]]      <- notes[["kind"]][i]
      row[["noteText"]]  <- noteTexts[i]
      row[["seMissing"]] <- inference && !notes[["withheld"]][i] && !is.finite(s)
      ratio <- kind == "ratio" || (kind == "baseline" && table == "residualVariances")
      if (kind == "correlation") {
        row[["estimate"]] <- tanh(t)
        row[c("lower", "upper")] <- list(tanh(t - q * s), tanh(t + q * s))
      } else if (ratio) {
        row[["estimate"]] <- if (is.finite(exp(t))) exp(t) else NA_real_   # an infinite ratio: empty, see its note
        row[c("se", "z", "p", "lower", "upper")] <- list(exp(t) * s, t / s, 2 * stats::pnorm(-abs(t / s)),
                                                         exp(t - q * s), exp(t + q * s))
        if (kind == "baseline")                    # a test of a residual variance of 1 depends on the item's scale
          row[c("z", "p")] <- list(NA_real_, NA_real_)
      } else {
        row[["estimate"]] <- t
        row[c("se", "z", "p", "lower", "upper")] <- list(s, t / s, 2 * stats::pnorm(-abs(t / s)), t - q * s, t + q * s)
      }
    }
    out[[length(out) + 1]] <<- row
  }
  rowsOf <- function(block, ...) {
    keys <- list(...)
    sel  <- par[["block"]] == block
    for (k in names(keys))
      sel <- sel & !is.na(par[[k]]) & par[[k]] == keys[[k]]
    which(sel)
  }
  byMod <- function(i) i[order(par[["mod"]][i])]

  # Loadings: per factor, the items loading on it (item order): baseline, then one row per moderator term.
  for (d in .mnlfaFactorIndices(model))
    for (j in seq_along(model[["items"]]))
      for (i in rowsOf("lambda0", item = j, factor = d)) {
        add("loadings", "baseline", gettext("Baseline"), i, factorTitle(d), item(j))
        for (m in byMod(rowsOf("lambda1", item = j, factor = d)))
          add("loadings", "moderation", term(par[["mod"]][m]), m, factorTitle(d), item(j))
      }

  # Intercepts and thresholds: per item.
  categoryNotes <- character(0)
  for (j in seq_along(model[["items"]])) {
    shift <- !isTRUE(model[["cont"]][[j]])
    if (!shift) {
      for (i in rowsOf("nu0", item = j))
        add("intercepts", "baseline", gettext("Baseline"), i, indicatorLabel = item(j))
    } else {
      observed <- model[["levels"]][[j]]
      declared <- categoryLevels[[model[["items"]][j]]]
      levelLabel <- function(code) {
        if (!is.null(declared) && code >= 1 && code <= length(declared)) declared[code] else as.character(code)
      }
      thresholds <- rowsOf("tau", item = j)
      for (i in thresholds[order(par[["k"]][thresholds])]) {
        k <- par[["k"]][i]
        add("intercepts", "threshold", gettextf("Threshold %1$d (%2$s | %3$s)", k, levelLabel(observed[k]),
                                                levelLabel(observed[k + 1])), i, indicatorLabel = item(j))
      }
      if (!is.null(declared)) {
        never <- setdiff(seq_along(declared), observed)
        if (length(never) > 0)
          categoryNotes <- c(categoryNotes, sprintf(ngettext(length(never),
            "Category of %1$s never observed in the analysed sample: %2$s. Its thresholds lie between the observed categories.",
            "Categories of %1$s never observed in the analysed sample: %2$s. Its thresholds lie between the observed categories."),
            item(j), paste(declared[never], collapse = ", ")))
      }
      y      <- model[["Y"]][, j]
      counts <- tabulate(y[!is.na(y)] + 1L, length(observed))
      sparse <- which(counts < 5)
      if (length(sparse) > 0)
        categoryNotes <- c(categoryNotes, sprintf(ngettext(length(sparse),
          "Category of %1$s with fewer than 5 responses (category: responses): %2$s. Its thresholds can be unstable.",
          "Categories of %1$s with fewer than 5 responses (category: responses): %2$s. Their thresholds can be unstable."),
          item(j), paste(sprintf("%s: %d", vapply(observed[sparse], levelLabel, ""), counts[sparse]), collapse = ", ")))
    }
    for (m in byMod(rowsOf("beta", item = j)))
      add("intercepts", if (shift) "shift" else "moderation",
          if (shift) gettextf("Shift: %s", term(par[["mod"]][m])) else term(par[["mod"]][m]), m, indicatorLabel = item(j))
    # threshold spacing: one row per gap (k: its upper threshold) and moderator term; log-linear gaps as ratios
    gaps <- rowsOf("gap", item = j)
    for (g in gaps[order(par[["k"]][gaps], par[["mod"]][gaps])]) {
      k <- par[["k"]][g]
      if (identical(model[["threshold_spacing"]], "loglinear"))
        add("intercepts", "ratio", gettextf("Spacing of thresholds %1$d and %2$d: %3$s (ratio)", k - 1L, k,
                                            term(par[["mod"]][g])), g, indicatorLabel = item(j))
      else
        add("intercepts", "moderation", gettextf("Spacing of thresholds %1$d and %2$d: %3$s", k - 1L, k,
                                                 term(par[["mod"]][g])), g, indicatorLabel = item(j))
    }
  }

  # Residual variances (continuous items): baseline exp(omega0), moderation rows as ratios exp(omega); at a verified
  # boundary in one group whose other group is not the reference, that group's variance (no parameter of the model).
  groupRows  <- .mnlfaBoundaryGroupRows(fit, standardErrors)
  groupLabel <- .mnlfaGroupLabeller(fit, columnLabel)
  for (j in seq_along(model[["items"]]))
    for (i in rowsOf("omega0", item = j)) {
      add("residualVariances", "baseline", gettext("Baseline"), i, indicatorLabel = item(j))
      for (m in byMod(rowsOf("omega", item = j)))
        add("residualVariances", "ratio", gettextf("%s (ratio)", term(par[["mod"]][m])), m, indicatorLabel = item(j))
      for (r in which(groupRows[["item"]] == model[["items"]][j])) {
        lv <- groupRows[["estimate"]][r]; s <- if (inference) groupRows[["se"]][r] else NA_real_
        out[[length(out) + 1]] <- list(table = "residualVariances", factor = "", indicator = item(j),
          effect = gettextf("Group %s", groupLabel(groupRows[["moderator"]][r], groupRows[["value"]][r])),
          estimate = exp(lv), se = exp(lv) * s, z = NA_real_,
          p = NA_real_, lower = exp(lv - q * s), upper = exp(lv + q * s), kind = "groupVariance", parameter = NA_integer_,
          seMissing = inference && !is.finite(s), note = "",
          noteText = gettext("The residual variance in this group is not a parameter of the model: in the other group it is 0 (at the boundary of the parameter space), so the baseline and the ratio cannot express it. Its estimate, standard error and interval come from the model with that variance at 0."))
      }
    }

  # Factor variances (baseline 1, fixed) and means (baseline 0, fixed); not of the residual factor of a residual
  # correlation (its variance is shown as the residual correlation).
  for (d in .mnlfaFactorIndices(model)) {
    add("factorVariances", "fixed", gettext("Baseline"), factorLabel = factorTitle(d), fixed = 1)
    for (m in byMod(rowsOf("delta", factor = d)))
      add("factorVariances", "ratio", gettextf("%s (ratio)", term(par[["mod"]][m])), m, factorLabel = factorTitle(d))
  }
  for (d in .mnlfaFactorIndices(model)) {
    add("factorMeans", "fixed", gettext("Baseline"), factorLabel = factorTitle(d), fixed = 0)
    for (m in byMod(rowsOf("gamma", factor = d)))
      add("factorMeans", "moderation", term(par[["mod"]][m]), m, factorLabel = factorTitle(d))
  }

  # Factor correlations: per pair (rows of model$pairs), Fisher z baseline, r, moderation on the Fisher-z scale.
  pairs <- model[["pairs"]]
  for (p in seq_len(NROW(pairs))) {
    pairLabel <- paste(factorTitle(pairs[p, 1]), factorTitle(pairs[p, 2]), sep = " \u2013 ")
    for (i in rowsOf("r0", pair = p)) {
      add("factorCorrelations", "baseline", gettext("Baseline (Fisher z)"), i, factorLabel = pairLabel)
      add("factorCorrelations", "correlation", gettext("Baseline (r)"), i, factorLabel = pairLabel)
    }
    for (m in byMod(rowsOf("r1", pair = p)))
      add("factorCorrelations", "moderation", gettextf("%s (Fisher z)", term(par[["mod"]][m])), m, factorLabel = pairLabel)
  }

  rows <- if (length(out) == 0) .mnlfaEmptyParameterRows() else
    do.call(rbind, lapply(out, as.data.frame, stringsAsFactors = FALSE))
  # psi (the variance of the residual factor of a residual correlation) is reported in the residual-correlation table
  known <- c("lambda0", "lambda1", "nu0", "tau", "beta", "gap", "omega0", "omega", "gamma", "delta", "r0", "r1", "psi")
  list(rows = rows, categoryNotes = categoryNotes, unknownBlocks = unique(setdiff(par[["block"]], known)),
       spacing = if (any(par[["block"]] == "gap")) model[["threshold_spacing"]],
       hasThresholds = any(rows[["kind"]] == "threshold"), hasIntercepts = any(rows[["table"]] == "intercepts" &
                                                                                 rows[["kind"]] == "baseline"))
}

#' The rows of the anchor sensitivity table of one fit
#'
#' For each factor: the factor-mean effects implied by each eligible indicator as the anchor, gamma + beta / lambda,
#' with delta-method intervals. Eligible: loads only on this factor and its loading is not moderated by any term. Each
#' moderator term of a factor's mean is judged on its own, and it has rows only if exactly one of the factor's
#' indicators has intercepts or thresholds that are not moderated by this term (the anchor), the anchor is eligible and
#' so is at least one other indicator. Otherwise `reasons` says why not: one row per factor and reason, `mods` the terms
#' concerned (none: the whole factor). Never refits. Relies on JASP's variance identification. `V`: the covariance
#' matrix of the selected standard errors, NULL without inference. A row that uses a parameter without a finite
#' estimate (separation, `.mnlfaParameterNotes`) keeps its estimate without an interval; `note` is the kind of note of
#' the row's parameters ("separation", "notInformed", "largeShift" or ""; Heywood parameters are residual variances,
#' never used here).
#' @noRd
.mnlfaAnchorSensitivityRows <- function(fit, V, alpha) {
  model <- fit[["model"]]
  par   <- model[["par"]]
  theta <- unname(fit[["coefficients"]])
  q     <- stats::qnorm(1 - alpha / 2)
  notes <- .mnlfaParameterNotes(fit)
  at    <- function(block, column, value, mod = NULL) {
    sel <- par[["block"]] == block & par[[column]] %in% value
    if (!is.null(mod))
      sel <- sel & par[["mod"]] %in% mod
    which(sel)
  }
  # gamma + beta / lambda and its interval; the gradient has only these three elements
  implied <- function(g, b, l) {
    active   <- c(g, b, l)
    estimate <- theta[g]
    gradient <- 1
    if (length(b) == 1) {
      estimate <- estimate + theta[b] / theta[l]
      gradient <- c(1, 1 / theta[l], -theta[b] / theta[l]^2)
    } else {
      active <- g
    }
    if (!all(is.finite(c(theta[active], estimate))))
      return(rep(NA_real_, 3))
    if (any(notes[["withheld"]][active]))
      return(c(estimate, NA_real_, NA_real_))
    S        <- if (!is.null(V)) V[active, active, drop = FALSE]
    usable   <- !is.null(S) && all(is.finite(S)) && all(diag(S) >= 0)
    variance <- if (usable) drop(gradient %*% S %*% gradient) else NA_real_
    se       <- if (is.finite(variance) && variance >= 0) sqrt(variance) else NA_real_
    c(estimate, estimate - q * se, estimate + q * se)
  }

  rows    <- list()
  reasons <- list()
  omitted <- list()
  across  <- integer(0)
  for (d in .mnlfaFactorIndices(model)) {
    means      <- at("gamma", "factor", d)
    means      <- means[order(par[["mod"]][means])]
    indicators <- par[["item"]][at("lambda0", "factor", d)]
    moderated  <- indicators[vapply(indicators, function(j) length(at("lambda1", "item", j)) > 0, TRUE)]
    crossed    <- indicators[vapply(indicators, function(j) length(at("lambda0", "item", j)) > 1, TRUE)]
    eligible   <- setdiff(indicators, c(moderated, crossed))
    anchors    <- lapply(par[["mod"]][means], function(m)
      indicators[vapply(indicators, function(j) length(at("beta", "item", j, m)) == 0, TRUE)])
    reason     <- vapply(anchors, function(anchor)
      if (length(anchor) != 1) "anchor" else if (!anchor %in% eligible || length(eligible) < 2) "eligible" else "", "")
    if (length(means) == 0)
      reasons[[length(reasons) + 1]] <- list(factor = d, reason = "mean", mods = integer(0))
    for (why in setdiff(unique(reason), ""))
      reasons[[length(reasons) + 1]] <- list(factor = d, reason = why, mods = if (all(reason == why)) integer(0) else
                                                                              par[["mod"]][means][reason == why])
    shown <- which(reason == "")
    if (length(shown) == 0)
      next
    if (length(moderated) > 0)
      omitted[[as.character(d)]] <- moderated
    across <- union(across, crossed)
    for (k in shown)
      for (j in c(anchors[[k]], setdiff(eligible, anchors[[k]]))) {
        g      <- means[k]
        anchor <- j == anchors[[k]]
        l      <- intersect(at("lambda0", "factor", d), at("lambda0", "item", j))
        b      <- if (anchor) integer(0) else at("beta", "item", j, par[["mod"]][g])
        values <- implied(g, b, l)
        kinds  <- notes[["kind"]][c(g, b, l)]
        rows[[length(rows) + 1]] <- data.frame(factor = d, mod = par[["mod"]][g], item = j, fitted = anchor,
                                               estimate = values[1], lower = values[2], upper = values[3],
                                               weak = !is.null(V) && isTRUE(theta[l]^2 < q^2 * V[l, l]),
                                               note = if ("separation" %in% kinds) "separation"
                                                      else if ("notInformed" %in% kinds) "notInformed"
                                                      else if ("largeShift" %in% kinds) "largeShift" else "",
                                               stringsAsFactors = FALSE)
      }
  }
  list(rows = do.call(rbind, rows), reasons = reasons,
       moderated = omitted, crossed = across)
}

# The anchor sensitivity table of one model. A model without one gets the reasons below its factor means instead.
.mnlfaAnchorSensitivityTable <- function(modelContainer, fit, standardErrors, alpha, labels, titles, decoded,
                                         modelNotes, coding) {
  built <- .mnlfaAnchorSensitivityRows(fit, if (isTRUE(standardErrors[["available"]])) standardErrors[["vcov"]], alpha)
  rows    <- built[["rows"]]
  model   <- fit[["model"]]
  item    <- function(j) unname(unlist(decoded[model[["items"]][j]]))
  factor  <- function(d) unname(titles[model[["factors"]][d]])
  term    <- function(m) {
    column <- colnames(model[["X"]])[m]
    if (column %in% names(labels)) labels[[column]] else column
  }
  # one note per reason; a factor that has rows for other terms is listed with the terms concerned
  reasons <- vapply(unique(vapply(built[["reasons"]], `[[`, "", "reason")), function(reason) {
    factors <- paste(vapply(Filter(function(x) x[["reason"]] == reason, built[["reasons"]]), function(x) {
      if (length(x[["mods"]]) == 0)
        return(factor(x[["factor"]]))
      gettextf("%1$s (%2$s)", factor(x[["factor"]]), paste(vapply(x[["mods"]], term, ""), collapse = ", "))
    }, ""), collapse = ", ")
    switch(reason,
      mean     = gettextf("Anchor sensitivity is not shown for: %s. The factor mean must depend on the moderators.", factors),
      anchor   = gettextf("Anchor sensitivity is not shown for: %s. Exactly one indicator of a factor must have intercepts or thresholds that are constant for the effect (the anchor).", factors),
      eligible = gettextf("Anchor sensitivity is not shown for: %s. The anchor and at least one other indicator must load only on the factor and have constant loadings.", factors))
  }, "")
  if (is.null(rows)) {
    for (reason in reasons)
      modelContainer[["factorMeans"]]$addFootnote(reason)
    return()
  }

  table   <- createJaspTable(gettext("Factor-Mean Effects Implied by Each Indicator"))
  ciTitle <- gettextf("%s%% CI", format(100 * (1 - alpha)))
  table$position <- length(.mnlfaParameterSwitches) + 1
  table$addColumnInfo(name = "factor",   title = gettext("Factor"),   type = "string", combine = TRUE)
  table$addColumnInfo(name = "effect",   title = gettext("Effect"),   type = "string")
  table$addColumnInfo(name = "anchor",   title = gettext("Anchor"),   type = "string")
  table$addColumnInfo(name = "estimate", title = gettext("Estimate"), type = "number")
  table$addColumnInfo(name = "lower",    title = gettext("Lower"),    type = "number", overtitle = ciTitle)
  table$addColumnInfo(name = "upper",    title = gettext("Upper"),    type = "number", overtitle = ciTitle)
  modelContainer[["anchorSensitivity"]] <- table

  for (i in seq_len(nrow(rows))) {
    row     <- rows[i, ]
    rowName <- paste0("row", i)
    anchor  <- if (row[["fitted"]]) gettextf("%s (fitted model)", item(row[["item"]])) else item(row[["item"]])
    table$addRows(list(factor = factor(row[["factor"]]), effect = term(row[["mod"]]), anchor = anchor,
                       estimate = row[["estimate"]], lower = row[["lower"]], upper = row[["upper"]]),
                  rowNames = rowName)
    if (is.na(row[["estimate"]]))
      table$addFootnote(gettext("Not defined, because the loading of this indicator is zero or a parameter has no finite estimate."),
                        colNames = "anchor", rowNames = rowName)
    else if (row[["note"]] == "separation")
      table$addFootnote(gettext("This row uses a threshold shift without a finite estimate (separation); its interval is not shown."),
                        colNames = "anchor", rowNames = rowName)
    else if (row[["note"]] == "notInformed")
      table$addFootnote(gettext("This row uses a loading that the data do not inform (separation); its interval is not shown."),
                        colNames = "anchor", rowNames = rowName)
    else if (isTRUE(standardErrors[["available"]]) && is.na(row[["lower"]]))
      table$addFootnote(gettext("The estimated sampling variance of this row or of one of its parameters is negative or not finite; its interval is not shown."),
                        colNames = "anchor", rowNames = rowName)
    else if (row[["weak"]])
      table$addFootnote(gettext("The loading of this indicator is not distinguishable from zero; this row is unreliable."),
                        colNames = "anchor", rowNames = rowName)
    if (row[["note"]] == "largeShift" && !is.na(row[["estimate"]]))
      table$addFootnote(gettext("This row uses a large threshold shift that may diverge; its interval may not be valid."),
                        colNames = "anchor", rowNames = rowName)
  }

  table$addFootnote(gettext("Each row is the factor-mean effect in the fitted model if the intercept or thresholds of that indicator are taken as invariant for this effect. The data cannot show for which indicator this holds: rows can differ by sampling error alone, and similar rows can share the same bias. Intervals are pointwise. The loading decisions are taken as given."))
  if (any(model[["par"]][["block"]] == "gap"))
    table$addFootnote(gettext("For ordinal indicators, this calculation holds the average threshold constant and retains the fitted threshold gaps. Changing the anchor in Moderation Options can also change which gaps vary, so refitting may give different results."))
  for (d in names(built[["moderated"]]))
    table$addFootnote(gettextf("Not shown for factor '%1$s' because their loadings are moderated: %2$s. Refitting the model with another anchor for this factor can change the fit, the estimates, their signs and their intervals.",
                               factor(as.integer(d)), paste(item(built[["moderated"]][[d]]), collapse = ", ")))
  # Without an interaction, unticking a box exchanges the anchor of terms that have the same indicators.
  beta <- model[["par"]][model[["par"]][["block"]] == "beta", ]
  if (any(attr(stats::terms(model[["design"]][["terms"]]), "order") > 1) &&
      any(table(beta[["item"]]) < ncol(model[["X"]])))
    table$addFootnote(gettext("A row exchanges the anchor for one effect only. Changing the moderator boxes of an indicator can also change an interaction, so a model with other boxes can differ from a row."))
  if (length(built[["crossed"]]) > 0)
    table$addFootnote(gettextf("Not shown because they load on several factors: %s.",
                               paste(item(built[["crossed"]]), collapse = ", ")))
  for (reason in reasons)
    table$addFootnote(reason)
  for (note in unique(c(coding[nzchar(coding)], modelNotes)))
    table$addFootnote(note)
  return()
}

#' A group's residual variance at a verified boundary in the other group
#'
#' When the residual variance of an item is 0 in one group of a two-valued moderator and the other group is not coded
#' 0, the other group's variance is no parameter of the model; MoFIA's `summary()` gives it as a row of type
#' "lv_group" (its log variance and standard error for the SE type `standardErrors$type`, exact information). Returns
#' a data frame (`item`, `moderator` (a model-matrix column), `value`, `estimate`, `se`), with no rows if there is
#' none.
#' @noRd
.mnlfaBoundaryGroupRows <- function(fit, standardErrors) {
  none <- data.frame(item = character(0), moderator = character(0), value = numeric(0), estimate = numeric(0),
                     se = numeric(0))
  if (is.null(fit[["boundary"]]))
    return(none)
  type <- standardErrors[["type"]]
  s    <- tryCatch(summary(fit, se = if (is.null(type)) "MLR" else type), error = function(e) NULL)
  rows <- s[["boundary_rows"]]
  if (!is.data.frame(rows) || nrow(rows) == 0)
    return(none)
  coef <- s[["coefficients"]]
  data.frame(item = as.character(rows[["item"]]), moderator = as.character(rows[["moderator"]]), value = rows[["value"]],
             estimate = coef[rows[["name"]], "estimate"], se = coef[rows[["name"]], "se"], stringsAsFactors = FALSE)
}

.mnlfaEmptyParameterRows <- function() {
  data.frame(table = character(0), factor = character(0), indicator = character(0), effect = character(0),
             estimate = numeric(0), se = numeric(0), z = numeric(0), p = numeric(0), lower = numeric(0),
             upper = numeric(0), kind = character(0), parameter = integer(0), seMissing = logical(0),
             note = character(0), noteText = character(0), stringsAsFactors = FALSE)
}

#' Parameters whose inference the fit knows to be invalid or doubtful
#'
#' Per coefficient (row of `fit$model$par`) the kind of note: "separation" (`fit$separation`, role "diverges": no
#' finite estimate), "notInformed" (role "not_informed": a loading that only the separated cases informed), "heywood"
#' (a residual-variance parameter at a verified boundary, the variance 0, or held at its value by MoFIA; see
#' `.mnlfaHeywoodInfo`), "heywoodUnverified" (practically 0, not verified: inference kept with a note), "largeShift"
#' (`fit$large_shift$parameters`: a threshold shift that may diverge) or "". Separation, not-informed and "heywood"
#' parameters are `withheld` (no SE, test or interval anywhere); "heywoodUnverified" and "largeShift" keep their
#' inference with a note. MoFIA's parameter names are matched exactly to `fit$model$par$name`, never parsed. Also
#' returns `heywoodWhere` (where the residual variances are at the boundary, see `.mnlfaHeywoodInfo`), `limits` (the
#' estimates of verified boundary parameters as MoFIA's `summary()` gives them: -Inf, Inf or NA on the log scale, by
#' parameter name; `coef()` holds a computational convention for them) and `unmatched` (names of MoFIA's lists that
#' are not parameters of the fit).
#' @noRd
.mnlfaParameterNotes <- function(fit) {
  par        <- fit[["model"]][["par"]]
  kind       <- rep("", nrow(par))
  heywood    <- .mnlfaHeywoodInfo(fit)
  separation <- fit[["separation"]]
  sepPars    <- as.character(separation[["parameters"]])
  sepRole    <- if ("role" %in% names(separation)) as.character(separation[["role"]]) else rep("diverges", length(sepPars))
  withheldHw <- if (heywood[["verified"]]) heywood[["parameters"]] else intersect(heywood[["parameters"]], heywood[["held"]])
  named <- list(largeShift        = as.character(fit[["large_shift"]][["parameters"]]),
                heywoodUnverified = setdiff(heywood[["parameters"]], withheldHw),
                heywood           = withheldHw,
                notInformed       = sepPars[sepRole == "not_informed"],
                separation        = sepPars[sepRole != "not_informed"])
  for (k in names(named))                              # a later kind takes precedence
    kind[par[["name"]] %in% named[[k]]] <- k
  limits <- numeric(0)
  if (heywood[["verified"]]) {
    estimates <- tryCatch(summary(fit)[["coefficients"]], error = function(e) NULL)
    if (!is.null(estimates)) {
      k      <- intersect(heywood[["parameters"]], rownames(estimates))
      limits <- stats::setNames(estimates[k, "estimate"], k)
    }
  }
  list(kind = kind, withheld = kind %in% c("separation", "notInformed", "heywood"),
       heywoodWhere = heywood[["where"]], heywoodVerified = heywood[["verified"]], limits = limits,
       unmatched = setdiff(unlist(named, use.names = FALSE), par[["name"]]))
}

#' The row footnote of each parameter with a note
#'
#' `notes` from `.mnlfaParameterNotes`, `columnLabel` from `.mnlfaColumnLabeller`. Returns one text per parameter (""
#' if none). The Heywood texts name where the residual variance is at the boundary (all cases, or the groups as
#' "moderator = value", `.mnlfaHeywoodGroups`); the large shift text gives the span MoFIA computed over the cases that
#' answered the item.
#' @noRd
.mnlfaParameterNoteTexts <- function(fit, notes, columnLabel) {
  model <- fit[["model"]]
  par   <- model[["par"]]
  texts <- rep("", nrow(par))
  texts[notes[["kind"]] == "separation"] <- gettext("Separation: in a group of cases, or along a moderator, all responses to this indicator are in its lowest or in its highest category, so this parameter has no finite estimate (it diverges). The value shown is where the estimation stopped; its standard error, test and interval are not shown.")
  texts[notes[["kind"]] == "notInformed"] <- gettext("Separation: only the cases whose responses to this indicator are all in one category informed this loading parameter, so the data do not determine it. The value shown is arbitrary; its standard error, test and interval are not shown.")

  held <- as.character(fit[["se_conditional"]])
  for (i in which(notes[["kind"]] %in% c("heywood", "heywoodUnverified"))) {
    groups <- .mnlfaHeywoodGroups(notes[["heywoodWhere"]], model[["items"]][par[["item"]][i]],
                                  .mnlfaGroupLabeller(fit, columnLabel))
    where  <- if (length(groups) == 0) gettext("all cases") else paste(groups, collapse = "; ")
    texts[i] <- if (notes[["kind"]][i] == "heywood" && isTRUE(notes[["heywoodVerified"]]))
      gettextf("Heywood case: the residual variance of this indicator is 0 at the maximum for %s (at the boundary of the parameter space; verified with the likelihood at 0). The value shown is its limit (an infinite ratio is left empty); this parameter has no standard error, test or interval. The data may support no residual variance for this indicator, or the model may be misspecified.",
               where)
    else if (par[["name"]][i] %in% held)
      gettextf("Heywood case: the residual variance of this indicator is practically 0 for %s (possibly at the boundary of the parameter space; not verified for this model), and its information is numerically unstable, so this parameter has no standard error, test or interval. The data may support no residual variance for this indicator, or the model may be misspecified.",
               where)
    else
      gettextf("Heywood case: the residual variance of this indicator is practically 0 for %s (possibly at the boundary of the parameter space; not verified for this model). The standard error, test and interval of this parameter may not be valid. The data may support no residual variance for this indicator, or the model may be misspecified.",
               where)
  }

  shift <- fit[["large_shift"]]
  for (i in which(notes[["kind"]] == "largeShift")) {
    span <- shift[["span"]][match(par[["name"]][i], shift[["parameters"]])]
    texts[i] <- gettextf("Large threshold shift: the thresholds of this indicator shift by %1$s %2$s units across the cases that answered it, so its response probabilities are practically 0 or 1 for some cases. If its responses are separated there, this effect diverges and its test and interval are not valid; check the indicator's responses across the moderator.",
                         format(round(span, 1), nsmall = 1), fit[["link"]])
  }
  return(texts)
}

#' MoFIA's names of model-matrix columns
#'
#' MoFIA names its moderator columns after the model matrix, with ", " (a comma and any following white space)
#' written as "; ", because commas separate the indices in its parameter names (MoFIA R/model.R,
#' `.moderator_design`, MoFIA 2553b5b). The same rule is applied to JASP's own model matrices before they are matched
#' to MoFIA's columns or issue texts; displayed labels keep the original levels.
#' @noRd
.mnlfaMofiaColumnNames <- function(x) gsub(",[[:space:]]*", "; ", x)

#' Display labels of the moderator terms
#'
#' Parameter tables use `compactBinary` to show the sole contrast of a two-level factor in the coding footnote.
#' `Age`, `Age` squared and cubed (superscripts), `Gender (female)`, `Age x Gender (female)`, derived structurally from
#' a design (`terms`, `xlevels`, `contrasts`, as in `fit$model$design`). Per term: the
#' model matrix of the terms is evaluated on a grid of the level combinations of the nominal moderators of that term
#' only (other nominal moderators at their first level, numeric moderators at 1, so no product vanishes); the term's
#' columns are those with its `assign` index, its variables come from the terms' `factors` matrix, `I(x^k)` is read
#' from its call, and the level of a dummy is the one level at which the column is not zero. The grid of a term has
#' as many rows as the level combinations of its own nominal variables, never the product over all nominal
#' moderators. Never from the column names. `columns` are the model's columns (`colnames(fit$model$X)`, or the
#' prepared design's columns in MoFIA's naming): the model matrix's columns without the intercept, written with
#' `.mnlfaMofiaColumnNames`, must equal them in order. Returns the labels named by `columns`; NULL when the columns
#' differ or a column cannot be labelled (callers then show the decoded column names).
#' @noRd
.mnlfaTermLabels <- function(design, columns, decoded, compactBinary = FALSE) {
  if (length(columns) == 0)
    return(stats::setNames(character(0), character(0)))
  out <- tryCatch(.mnlfaTermLabelsImpl(design, columns, decoded, compactBinary), error = function(e) NULL)
  if (is.null(out) || !identical(names(out), columns) || anyNA(out))
    return(NULL)
  return(out)
}

.mnlfaTermLabelsImpl <- function(design, columns, decoded, compactBinary) {
  tt      <- stats::delete.response(design[["terms"]])
  factors <- attr(tt, "factors")
  exprs   <- as.list(attr(tt, "variables"))[-1]
  xlev    <- design[["xlevels"]]
  if (is.null(factors) || nrow(factors) != length(exprs) || ncol(factors) == 0)
    return(NULL)

  name    <- function(x) if (x %in% names(decoded)) decoded[[x]] else x
  numeric <- setdiff(unique(unlist(lapply(exprs, all.vars))), names(xlev))

  variableLabel <- function(expr, values, nonZero) {
    if (is.symbol(expr)) {
      v <- as.character(expr)
      if (!v %in% names(xlev) || (compactBinary && length(xlev[[v]]) == 2L))
        return(name(v))
      level <- unique(as.character(values[[v]])[nonZero])
      if (length(level) != 1)
        return(NA_character_)
      return(gettextf("%1$s (%2$s)", name(v), level))
    }
    if (is.call(expr) && identical(expr[[1]], as.name("I")) && length(expr) == 2) {
      inner <- expr[[2]]
      if (is.call(inner) && identical(inner[[1]], as.name("^")) && is.symbol(inner[[2]]) && is.numeric(inner[[3]])) {
        power <- inner[[3]]
        suffix <- if (power == 2) "\u00B2" else if (power == 3) "\u00B3" else paste0("^", power)
        return(paste0(name(as.character(inner[[2]])), suffix))
      }
    }
    return(NA_character_)
  }

  labels <- character(0)
  keys   <- character(0)
  for (term in seq_len(ncol(factors))) {
    inTerm  <- which(factors[, term] > 0)
    nominal <- intersect(unique(unlist(lapply(exprs[inTerm], all.vars))), names(xlev))
    grid    <- if (length(nominal) > 0)
      expand.grid(xlev[nominal], stringsAsFactors = FALSE, KEEP.OUT.ATTRS = FALSE)
    else
      data.frame(row.names = 1L)
    n  <- max(1L, nrow(grid))
    nd <- data.frame(row.names = seq_len(n))
    for (v in names(xlev))
      nd[[v]] <- factor(if (v %in% nominal) grid[[v]] else rep(xlev[[v]][1], n), levels = xlev[[v]])
    for (v in numeric)
      nd[[v]] <- rep(1, n)
    mf     <- stats::model.frame(tt, nd, xlev = xlev)
    mm     <- stats::model.matrix(tt, mf, contrasts.arg = design[["contrasts"]])
    assign <- attr(mm, "assign")
    if (term == 1) {
      # The columns of the model matrix in MoFIA's naming must be the model's columns, in order.
      if (!identical(.mnlfaMofiaColumnNames(colnames(mm)[assign > 0]), columns))
        return(NULL)
    }
    for (column in which(assign == term)) {
      nonZero <- mm[, column] != 0
      parts   <- vapply(inTerm, function(r) variableLabel(exprs[[r]], nd, nonZero), "")
      labels  <- c(labels, if (anyNA(parts)) NA_character_ else paste(parts, collapse = " \u00D7 "))
      keys    <- c(keys, .mnlfaMofiaColumnNames(colnames(mm)[column]))
    }
  }
  if (!identical(keys, columns))
    return(NULL)
  return(stats::setNames(labels, columns))
}

#' The design of the prepared data, for labels before or without a MoFIA model
#'
#' The same stats functions as MoFIA (terms, model frame, model matrix with the moderators' explicit contrasts) on
#' the masked data; standardization does not change the labels. Used for the moderator terms of the
#' identification messages, which also exist when MoFIA refuses the model. The columns are written in MoFIA's naming
#' (`.mnlfaMofiaColumnNames`), so that they match the columns MoFIA lists in its issues also for nominal levels that
#' contain a comma; the labels keep the original levels. `variables`: per column, the moderators of its term.
#' @noRd
.mnlfaPreparedDesign <- function(prepared) {
  tt <- stats::terms(prepared[["formula"]])
  mf <- stats::model.frame(tt, prepared[["data"]])
  mm <- stats::model.matrix(tt, mf)
  assign <- attr(mm, "assign")
  list(terms = tt, xlevels = stats::.getXlevels(tt, mf), contrasts = attr(mm, "contrasts"),
       columns = .mnlfaMofiaColumnNames(colnames(mm)[assign > 0]),
       variables = .mnlfaTermVariables(tt, assign[assign > 0]))
}

# The moderators of the terms with the numbers `assign`.
.mnlfaTermVariables <- function(tt, assign) {
  exprs <- as.list(attr(tt, "variables"))[-1]
  lapply(assign, function(term) unique(unlist(lapply(exprs[attr(tt, "factors")[, term] > 0], all.vars))))
}

# The labels of the prepared design, or NULL if they cannot be derived.
.mnlfaPreparedTermLabels <- function(prepared, decoded) {
  design <- tryCatch(.mnlfaPreparedDesign(prepared), error = function(e) NULL)
  if (is.null(design))
    return(NULL)
  return(.mnlfaTermLabels(design, design[["columns"]], decoded))
}

#' MoFIA's list of moderator columns ("a, b, c") as model-matrix columns
#'
#' The ways to write `text` as columns of `columns` joined by ", " (exact matches only). Returns the columns when
#' there is exactly one way, otherwise NULL.
#' @noRd
.mnlfaSplitColumns <- function(text, columns) {
  solve <- function(rest) {
    out <- list()
    for (cn in columns) {
      if (!nzchar(cn) || !startsWith(rest, cn))
        next
      after <- substring(rest, nchar(cn) + 1L)
      if (!nzchar(after))
        out <- c(out, list(cn))
      else if (startsWith(after, ", "))
        for (tail in solve(substring(after, 3L)))
          out <- c(out, list(c(cn, tail)))
      if (length(out) > 1)
        break
    }
    out
  }
  solutions <- if (nzchar(text)) solve(text) else list()
  if (length(solutions) != 1)
    return(NULL)
  return(solutions[[1]])
}
