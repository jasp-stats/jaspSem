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

# MNLFA with MoFIA: the fit table. The information criteria, the choice of the
# compared pairs and the test selection are pure functions on fit objects; tests call them via jaspSem:::.

# The columns of the fit table, in order.
.mnlfaFitTableColumns <- function(table, showComparisons) {
  table$addColumnInfo(name = "model",         title = gettext("Model"),          type = "string")
  table$addColumnInfo(name = "npar",          title = gettext("n(par)"),         type = "integer")
  table$addColumnInfo(name = "minus2LL",      title = "\u22122LL",               type = "number")
  table$addColumnInfo(name = "aic",           title = gettext("AIC"),            type = "number")
  table$addColumnInfo(name = "saaic",         title = gettext("SAAIC"),          type = "number")
  table$addColumnInfo(name = "bic",           title = gettext("BIC"),            type = "number")
  table$addColumnInfo(name = "sabic",         title = gettext("SABIC"),          type = "number")
  if (!showComparisons)
    return()
  table$addColumnInfo(name = "comparedWith",  title = gettext("Compared with"),  type = "string")
  table$addColumnInfo(name = "deltaMinus2LL", title = "\u0394(\u22122LL)",       type = "number")
  table$addColumnInfo(name = "deltaDf",       title = "\u0394df",                type = "integer")
  table$addColumnInfo(name = "scalingFactor", title = gettext("Scaling factor"), type = "number")
  table$addColumnInfo(name = "statistic",     title = gettext("Statistic"),      type = "number")
  table$addColumnInfo(name = "p",             title = "p",                       type = "pvalue")
  return()
}

.mnlfaFitTableDeps <- function() c(.mnlfaMofiaDisplayDeps, "errorCalculationMethod", "warnings",
                                   "transposeGlobalInvarianceFitTable")

# The table is built with one row per model. By default JASP shows it transposed (one column per model), which keeps it
# narrow when models are compared; the option shows the models as rows.
.mnlfaFitTableTranspose <- function(table, options) {
  table$transpose <- !isTRUE(options[["transposeGlobalInvarianceFitTable"]])
  return()
}

#' The empty fit table
#'
#' Shown when the analysis cannot yet fit any model. It has one row per selected model.
#' With `waitForSync` it also depends on the Sync box, so that checking the box rebuilds and fills it.
#' @noRd
.mnlfaEmptyFitTable <- function(jaspResults, options, waitForSync = FALSE) {
  if (!is.null(jaspResults[["mofiaFitTable"]]))
    return()
  modelKeys <- .mnlfaModelKeys[vapply(.mnlfaModelKeys, function(key) options[[key]], logical(1))]
  showComparisons <- length(modelKeys) > 1L
  table <- createJaspTable(gettext("Global Invariance Fit"))
  table$dependOn(c(.mnlfaFitTableDeps(), if (waitForSync) "syncAnalysisBox"))
  table$position <- 101
  .mnlfaFitTableTranspose(table, options)
  .mnlfaFitTableColumns(table, showComparisons)
  for (key in modelKeys)
    table$addRows(.mnlfaEmptyFitRow(.mnlfaModelLabel(key), showComparisons), rowNames = key)
  jaspResults[["mofiaFitTable"]] <- table
  return()
}

#' The fit table
#'
#' One row per enabled model, in the order configural, metric, scalar, strict, custom. n(par) and -2LL for
#' every fitted model; information criteria only for converged and not-converged fits; refused models show their
#' refusal messages and every model its identification warnings as footnotes of its row. Comparisons: see
#' `.mnlfaComparisonPartners()` and `.mnlfaSelectTest()`. The table is rebuilt from the cached fits when the SE choice
#' or a display option changes; it never fits. While any models are pending, it displays available fits,
#' marks the first pending model as in progress, and leaves comparisons blank until all fits are available.
#' @noRd
.mnlfaMofiaFitTable <- function(jaspResults, spec, prepared, models, fits, options, pending = character(0)) {
  showComparisons <- length(models) > 1L
  table <- createJaspTable(gettext("Global Invariance Fit"))
  table$dependOn(.mnlfaFitTableDeps())
  table$position <- 101
  .mnlfaFitTableTranspose(table, options)
  .mnlfaFitTableColumns(table, showComparisons)

  seChoice <- options[["errorCalculationMethod"]]
  rows     <- list()
  notes    <- list()
  outcomes <- list()
  for (key in names(models)) {
    label <- .mnlfaModelLabel(key)
    row   <- .mnlfaEmptyFitRow(label, showComparisons)
    note  <- character(0)
    if (length(models[[key]][["errors"]]) > 0) {
      note <- models[[key]][["errors"]]
    } else if (key %in% pending) {
      note <- if (key == pending[1L]) gettext("Fit in progress.") else gettext("Waiting to fit.")
    } else if (is.null(fits[[key]])) {
      note <- gettext("Not fitted: check 'Start/Sync Analysis' to fit this model.")
    } else {
      outcome <- .mnlfaFitOutcome(fits[[key]], label, spec[["decoded"]])
      if (!is.null(outcome[["error"]])) {
        note <- c(outcome[["error"]], outcome[["footnotes"]])        # quadrature notes are kept
      } else {
        fit <- fits[[key]][["fit"]]
        row[["npar"]]     <- as.integer(fit[["npar"]])
        row[["minus2LL"]] <- -2 * fit[["loglik"]]
        if (outcome[["outcome"]] %in% c("converged", "notConverged"))
          row[c("aic", "saaic", "bic", "sabic")] <- .mnlfaInformationCriteria(row[["minus2LL"]], fit[["npar"]],
                                                                              fit[["nobs"]])
        note <- c(outcome[["footnotes"]], .mnlfaStandardErrors(fits[[key]], outcome, seChoice)[["footnotes"]])
        outcomes[[key]] <- outcome[["outcome"]]
      }
    }
    rows[[key]]  <- row
    notes[[key]] <- c(note, models[[key]][["warnings"]])
  }

  # A pending fit can change the choice of comparison partner.
  converged  <- if (length(pending) == 0) names(outcomes)[vapply(outcomes, identical, TRUE, "converged")]
  candidates <- lapply(stats::setNames(converged, converged), function(key) {
    fit <- fits[[key]][["fit"]]
    list(npar = fit[["npar"]], names = names(fit[["coefficients"]]))
  })
  partners  <- .mnlfaComparisonPartners(candidates)
  testNotes <- list()
  nestNotes <- list()           # models that a larger model exists for but none they are nested in: why not compared
  notNested <- .mnlfaNotNested(candidates, partners)
  for (key in names(notNested))
    nestNotes[[key]] <- .mnlfaNotNestedFootnote(.mnlfaModelLabel(key), .mnlfaModelLabel(notNested[[key]][["larger"]]),
                                                notNested[[key]][["kinds"]])
  for (key in names(partners)) {
    larger <- partners[[key]]
    if (is.na(larger))
      next
    fit0   <- fits[[key]][["fit"]]
    fit1   <- fits[[larger]][["fit"]]
    result <- .mnlfaSelectTest(fit0, fit1, seChoice)
    rows[[key]][["comparedWith"]]  <- .mnlfaModelLabel(larger)
    rows[[key]][["deltaMinus2LL"]] <- -2 * fit0[["loglik"]] - (-2 * fit1[["loglik"]])
    rows[[key]][["deltaDf"]]       <- result[["df"]]
    rows[[key]][["scalingFactor"]] <- result[["scalingFactor"]]
    rows[[key]][["statistic"]]     <- result[["statistic"]]
    rows[[key]][["p"]]             <- result[["p"]]
    testNotes[[key]] <- c(.mnlfaTestFootnotes(result, .mnlfaModelLabel(key), .mnlfaModelLabel(larger),
                                              options[["warnings"]]),
                          .mnlfaComparisonNotes(list(fit0, fit1), c(.mnlfaModelLabel(key), .mnlfaModelLabel(larger)),
                                                spec[["decoded"]]))
  }

  for (key in names(rows)) {
    table$addRows(rows[[key]], rowNames = key)
    for (note in unique(notes[[key]]))
      table$addFootnote(note, colNames = "model", rowNames = key)
    for (note in unique(testNotes[[key]]))
      table$addFootnote(note, colNames = "statistic", rowNames = key)
    for (note in nestNotes[[key]])
      table$addFootnote(note, colNames = "comparedWith", rowNames = key)
  }

  for (note in .mnlfaFitTableNotes(spec, prepared, models, hasFit = length(outcomes) > 0L,
                                   anyComparison = any(!is.na(partners)), seChoice))
    table$addFootnote(note)
  jaspResults[["mofiaFitTable"]] <- table
  return()
}

.mnlfaEmptyFitRow <- function(label, showComparisons) {
  row <- list(model = label, npar = NA_integer_, minus2LL = NA_real_, aic = NA_real_, saaic = NA_real_,
              bic = NA_real_, sabic = NA_real_)
  if (showComparisons)
    row <- c(row, list(comparedWith = "", deltaMinus2LL = NA_real_, deltaDf = NA_integer_, scalingFactor = NA_real_,
                       statistic = NA_real_, p = NA_real_))
  return(row)
}

#' Information criteria (formulas of the old `.mxSummaryFixed`)
#'
#' k = n(par), N = number of analysed cases (after the mask). SAAIC only when N > k + 1.
#' @noRd
.mnlfaInformationCriteria <- function(minus2LL, k, N) {
  aic <- minus2LL + 2 * k
  list(aic   = aic,
       saaic = if (N > k + 1) aic + 2 * k * (k + 1) / (N - k - 1) else NA_real_,
       bic   = minus2LL + k * log(N),
       sabic = minus2LL + k * log((N + 2) / 24))
}

#' The compared pairs
#'
#' `candidates`: named list (model key -> list(npar, names)) of the converged fits, in the order configural,
#' metric, scalar, strict, custom. Each model is compared with the smallest strictly larger candidate in which
#' it is nested by parameter names; ties in n(par) go to the earlier model. Returns the partner key per model
#' (NA without a partner). p-values play no part.
#' @noRd
.mnlfaComparisonPartners <- function(candidates) {
  partners <- stats::setNames(rep(NA_character_, length(candidates)), names(candidates))
  for (m in names(candidates)) {
    larger <- Filter(function(M) candidates[[M]][["npar"]] > candidates[[m]][["npar"]] &&
                       all(candidates[[m]][["names"]] %in% candidates[[M]][["names"]]), names(candidates))
    if (length(larger) > 0) {
      npar <- vapply(larger, function(M) as.numeric(candidates[[M]][["npar"]]), 0)
      partners[[m]] <- larger[which.min(npar)]       # first minimum = earliest model on ties
    }
  }
  return(partners)
}

#' Models without a partner that a larger model exists for: why they are not compared
#'
#' `candidates` as in `.mnlfaComparisonPartners()`, `partners` its result. For each model without a partner and with a
#' strictly larger candidate, the smallest such candidate (`larger`; the earliest on ties) and the kinds of parameters
#' the model has and that candidate lacks (`kinds`, translated; empty when they are not moderation effects). Returns a
#' named list (model key -> list(larger, kinds)).
#' @noRd
.mnlfaNotNested <- function(candidates, partners) {
  kindOf <- c(lambda1 = gettext("loadings"), beta = gettext("intercepts or thresholds"),
              omega = gettext("residual variances"), gamma = gettext("factor means"), delta = gettext("factor variances"),
              zcor1 = gettext("factor correlations"), cov1 = gettext("factor correlations"))
  out <- list()
  for (m in names(partners)[is.na(partners)]) {
    larger <- Filter(function(M) candidates[[M]][["npar"]] > candidates[[m]][["npar"]], names(candidates))
    if (length(larger) == 0)
      next
    npar  <- vapply(larger, function(M) as.numeric(candidates[[M]][["npar"]]), 0)
    other <- larger[which.min(npar)]
    extra <- setdiff(candidates[[m]][["names"]], candidates[[other]][["names"]])
    kinds <- unique(kindOf[sub("\\[.*$", "", extra)])
    out[[m]] <- list(larger = other, kinds = if (anyNA(kinds)) character(0) else unname(kinds))
  }
  return(out)
}

#' The footnote of a model that is not compared (see `.mnlfaNotNested()`)
#' @noRd
.mnlfaNotNestedFootnote <- function(model, larger, kinds) {
  if (length(kinds) == 0)
    return(gettextf("%1$s is not compared with %2$s: the models are not nested (%1$s has parameters that %2$s does not have).",
                    model, larger))
  return(gettextf("%1$s is not compared with %2$s: the models are not nested, because %1$s moderates parameters that %2$s does not (%3$s).",
                  model, larger, paste(kinds, collapse = ", ")))
}

#' The test of one nested pair
#'
#' `fit0` the smaller, `fit1` the larger model. Standard: the unscaled LR test. Sandwich choices: the
#' Satorra-Bentler (2001) scaled test; if its scaling factor cd is not positive, the 2010 version; if neither, no test
#' ("none"). Never the unscaled test with a sandwich choice. A comparison that MoFIA shows without a p-value because of
#' residual variances at the boundary (its column `reason`: "boundary_differs", "boundary_tested") gives the
#' statistic without p ("boundary"; never the 2010 version, which MoFIA does not compute at a boundary). A comparison
#' MoFIA refuses (error of class `mofia_lrt_unavailable`, field `reason`: "not_converged", "not_verified",
#' "boundary_unverified", "separation", "pair_heywood") gives no test and that reason ("unavailable"); any other `mofia_lrt` error gives
#' no test and its message ("error"). MoFIA's warnings are kept (`warnings`). `lrt` is a seam for tests only.
#' Returns `branch` ("LR", "SB2001", "SB2010", "boundary", "none", "unavailable" or "error"), `statistic`,
#' `scalingFactor`, `df` (MoFIA's), `p`, `reason`, `error`, `warnings` and, for the 2010 version, `scaling2010`: the
#' scaling factor of `fit1` at the estimates of `fit0` (`restricted`) and at its own (`own`).
#' @noRd
.mnlfaSelectTest <- function(fit0, fit1, seChoice, lrt = MoFIA::mofia_lrt) {
  out <- list(branch = "error", statistic = NA_real_, scalingFactor = NA_real_,
              df = as.integer(fit1[["npar"]] - fit0[["npar"]]), p = NA_real_, reason = NA_character_, error = NULL,
              warnings = character(0), scaling2010 = NULL, rescorBound = "none")
  run <- function(...) {
    value <- tryCatch(
      withCallingHandlers(lrt(fit0, fit1, ...), warning = function(w) {
        out[["warnings"]] <<- unique(c(out[["warnings"]], conditionMessage(w)))
        invokeRestart("muffleWarning")
      }),
      error = function(e) e)
    if (inherits(value, "mofia_lrt_unavailable")) {
      out[["branch"]] <<- "unavailable"
      out[["reason"]] <<- if (is.null(value[["reason"]])) NA_character_ else as.character(value[["reason"]])
    }
    if (inherits(value, "error"))
      out[["error"]] <<- conditionMessage(value)
    else if (!is.null(value[["df"]]))
      out[["df"]] <<- as.integer(value[["df"]][1])
    return(value)
  }
  boundary <- function(r) {                           # MoFIA withheld the p-value because of a boundary
    reason <- if ("reason" %in% names(r)) as.character(r[["reason"]][1]) else NA_character_
    if (is.na(reason) || !startsWith(reason, "boundary"))
      return(FALSE)
    out[["branch"]]    <<- "boundary"
    out[["reason"]]    <<- reason
    out[["statistic"]] <<- if (is.finite(r[["statistic"]][1])) r[["statistic"]][1] else NA_real_
    if ("cd" %in% names(r) && is.finite(r[["cd"]][1]))
      out[["scalingFactor"]] <<- r[["cd"]][1]
    return(TRUE)
  }

  source <- .mnlfaSeSource(seChoice)
  atBound <- function(r) if (!inherits(r, "error") && "psi_at_bound" %in% names(r)) as.character(r[["psi_at_bound"]][1]) else "none"
  if (seChoice == "standard") {
    r <- run(scaled = FALSE)
    out[["rescorBound"]] <- atBound(r)
    if (inherits(r, "error") || boundary(r))
      return(out)
    out[["branch"]]    <- "LR"
    out[["statistic"]] <- r[["statistic"]][1]
    out[["p"]]         <- r[["p_value"]][1]
    return(out)
  }

  r01 <- run(scaled = TRUE, information = source[["information"]], sb2010 = FALSE)
  if (inherits(r01, "error") || boundary(r01))
    return(out)
  # The residual correlation at its bound (psi = 0) in "fit0", "fit1", "both" or "none" of the models. With exactly one
  # at the bound the 2010 version is used (Henrik, 12 Dec 2026; E7b): the 2001 correction uses each model's own trace,
  # which leaves the bound parameter out of one model only, while the 2010 correction is computed in the larger model at
  # the smaller model's estimates.
  out[["rescorBound"]] <- atBound(r01)
  oneAtBound <- out[["rescorBound"]] %in% c("fit0", "fit1")
  if (!oneAtBound && is.finite(r01[["p_value"]][1])) {
    out[["branch"]]        <- "SB2001"
    out[["statistic"]]     <- r01[["statistic"]][1]
    out[["scalingFactor"]] <- r01[["cd"]][1]
    out[["p"]]             <- r01[["p_value"]][1]
    return(out)
  }
  if (!oneAtBound && !(is.finite(r01[["cd"]][1]) && r01[["cd"]][1] <= 0)) {   # else the 2010 version only for cd <= 0
    out[["branch"]] <- "none"
    return(out)
  }

  r10 <- run(scaled = TRUE, information = source[["information"]], sb2010 = TRUE)
  if (inherits(r10, "error"))
    return(out)
  row <- r10[r10[["test"]] == "Satorra-Bentler (2010)", , drop = FALSE]
  if (nrow(row) == 1 && is.finite(row[["p_value"]])) {
    out[["branch"]]        <- "SB2010"
    out[["statistic"]]     <- row[["statistic"]]
    out[["scalingFactor"]] <- row[["cd"]]
    out[["p"]]             <- row[["p_value"]]
    own                    <- r10[["c1"]][r10[["test"]] == "Satorra-Bentler (2001)"]
    if (length(own) == 1)
      out[["scaling2010"]] <- c(restricted = row[["c1"]], own = own)
    return(out)
  }
  out[["branch"]] <- "none"
  return(out)
}

#' Footnotes of one comparison
#'
#' The SB2010, "boundary", "none" and "unavailable" branches (by MoFIA's reason) and any other `mofia_lrt` error
#' (translated frame with MoFIA's message); MoFIA's quadrature warnings always, its other warnings with "Show
#' warnings". The SB2010 note gives the larger model's two scaling factors (no threshold: MoFIA's warning uses a
#' heuristic factor of 1.5).
#' @noRd
.mnlfaTestFootnotes <- function(result, label, largerLabel, showWarnings) {
  scaling <- result[["scaling2010"]]
  reason  <- result[["reason"]]
  bound <- result[["rescorBound"]]
  boundLabel <- switch(if (is.null(bound)) "none" else bound, fit0 = label, fit1 = largerLabel, NA_character_)
  notes <- switch(result[["branch"]],
    SB2010 = if (!is.na(boundLabel))
      gettextf("The Satorra-Bentler (2010) scaled test is used: in %1$s the residual correlation is at its bound (0) and in the other model it is not, and the correction of the 2001 version depends on whether the parameter at the bound is counted.",
               boundLabel)
    else paste(c(gettext("The 2001 scaling factor was not positive; the strictly positive 2010 version is used."),
                     if (length(scaling) == 2 && all(is.finite(scaling)))
                       gettextf("Its scaling factor for %1$s is %2$s at the estimates of %3$s and %4$s at its own; a large difference means that %3$s fits much worse, and the 2010 test can then be very conservative.",
                                largerLabel, format(scaling[["restricted"]], digits = 3), label,
                                format(scaling[["own"]], digits = 3))),
                   collapse = " "),
    boundary = if (identical(reason, "boundary_tested"))
      gettextf("No p-value for the test against %s: both models have the same residual variances at 0 (at the boundary of the parameter space), and the parameters tested include parameters at that boundary, so the test is about the boundary itself, whose reference distribution is not established.",
               largerLabel)
    else
      gettextf("No p-value for the test against %s: the models differ in which residual variances are 0 (at the boundary of the parameter space). Both maxima are verified, so the statistic is shown, but its reference distribution is not established when the boundary differs between the models.",
               largerLabel),
    none   = if (!is.na(boundLabel)) gettext("No scaled test is available: the 2010 scaling factor is not positive.")
             else gettext("No scaled test is available: neither the 2001 nor the 2010 scaling factor is positive."),
    unavailable = switch(if (is.na(reason)) "" else reason,
      not_converged       = gettextf("The test against %s is not available: a likelihood-ratio test needs the maximum of both models, and one of them has not converged.",
                                     largerLabel),
      not_verified        = gettextf("The test against %s is not available: one of the models was fitted without standard errors, so its maximum is not verified.",
                                     largerLabel),
      boundary_unverified = gettextf("The test against %s is not available: one of the models has a parameter at its bound whose maximum is not verified.",
                                     largerLabel),
      pair_heywood        = gettextf("The test against %s is not available: in one of the models, the residual variance of an indicator of the residual correlation is practically 0 for some or all cases, so its maximum is not verified (see 'Residual Correlation').",
                                     largerLabel),
      separation          = gettextf("The test against %s is not available: one of the models has separation (some estimates diverge), so its likelihood has no finite maximum, and the supremum the fit approaches is not verified.",
                                     largerLabel),
      gettextf("The test against %1$s is not available. MoFIA reported: %2$s", largerLabel, result[["error"]])),
    error  = gettextf("The test against %1$s is not available. MoFIA reported: %2$s", largerLabel, result[["error"]]),
    character(0))
  if (!is.na(boundLabel) && result[["branch"]] %in% c("SB2001", "LR", "none"))
    notes <- c(notes, gettextf("In %s the residual correlation is at its bound (0) and in the other model it is not; whether a model ends at the bound depends on the data, so the test is conditional on that event.",
                               boundLabel))
  if (identical(bound, "both"))
    notes <- c(notes, gettext("In both models the residual correlation is at its bound (0), so the comparison corresponds to that of the models without it; whether the models end at the bound depends on the data, so the test is conditional on that event."))
  warnings   <- result[["warnings"]]
  # The finer-rule check measures sensitivity at the fitted estimates, not error against the true integral.
  nodes      <- grepl("use different numbers of quadrature nodes", warnings, fixed = TRUE)
  quadrature <- grepl("quadrature", warnings, ignore.case = TRUE) & !nodes
  if (any(nodes))
    notes <- c(notes, gettextf("The log-likelihoods for %1$s and %2$s were approximated using different numbers of quadrature points. For each model, a finer rule changed the log-likelihood by at most 0.005 at the fitted estimates. Changes of this size can shift \u0394(\u22122LL) by up to 0.02.",
                               label, largerLabel))
  if (any(quadrature))
    notes <- c(notes, gettextf("Test of %1$s (fit0) against %2$s (fit1): MoFIA reported a quadrature problem: %3$s",
                               label, largerLabel, warnings[quadrature]))
  if (isTRUE(showWarnings) && any(!quadrature & !nodes))
    notes <- c(notes, gettextf("Test of %1$s (fit0) against %2$s (fit1): MoFIA warning: %3$s",
                               label, largerLabel, warnings[!quadrature & !nodes]))
  return(notes)
}

#' Notes on one comparison from its two fits
#'
#' For each model with separation, a Heywood case or a large threshold shift (MoFIA's `fit$separation`, `fit$heywood`,
#' `fit$large_shift`; the same facts as MoFIA's warnings of `mofia_lrt()`, which are listed only under "Show
#' warnings"). `labels`: the models' display labels.
#' @noRd
.mnlfaComparisonNotes <- function(fits, labels, decoded) {
  notes <- character(0)
  for (k in seq_along(fits)) {
    fit         <- fits[[k]]
    columnLabel <- .mnlfaColumnLabeller(fit, decoded)
    separation  <- .mnlfaSeparationLabels(fit, decoded, columnLabel)
    heywood     <- .mnlfaHeywoodLabels(fit, decoded, columnLabel)
    shift       <- .mnlfaLargeShiftLabels(fit, decoded, columnLabel)
    if (length(separation) > 0)
      notes <- c(notes, gettextf("%1$s has separation (%2$s): some estimates diverge.", labels[k],
                                 paste(separation, collapse = ", ")))
    if (length(heywood) > 0 && .mnlfaHeywoodInfo(fit)[["verified"]])
      notes <- c(notes, sprintf(ngettext(length(heywood),
        "%1$s has a Heywood case: the residual variance of %2$s is 0 at the maximum (at the boundary of the parameter space; verified). The test compares the models with this variance at 0, a data-selected event.",
        "%1$s has Heywood cases: the residual variances of %2$s are 0 at the maximum (at the boundary of the parameter space; verified). The test compares the models with these variances at 0, a data-selected event."),
        labels[k], paste(heywood, collapse = ", ")))
    else if (length(heywood) > 0)
      notes <- c(notes, sprintf(ngettext(length(heywood),
        "%1$s has a Heywood case: the residual variance of %2$s is practically 0 (possibly at the boundary of the parameter space; not verified for this model). A test that involves this residual variance may not be valid.",
        "%1$s has Heywood cases: the residual variances of %2$s are practically 0 (possibly at the boundary of the parameter space; not verified for this model). A test that involves these residual variances may not be valid."),
        labels[k], paste(heywood, collapse = ", ")))
    if (length(shift) > 0)
      notes <- c(notes, gettextf("%1$s has a large threshold shift that may diverge (%2$s): if its responses are separated, this test is not valid.",
                                 labels[k], paste(shift, collapse = ", ")))
  }
  return(notes)
}

#' General footnotes of the fit table
#'
#' Exact likelihood integration for continuous-only fits, exclusions, binary and nominal moderator coding,
#' the scalar = strict note for categorical-only models, and the meaning of the difference column with the
#' test of the SE choice `seChoice` (the rows that use the 2010 version or have no test say so in their own notes).
#' @noRd
.mnlfaFitTableNotes <- function(spec, prepared, models, hasFit, anyComparison, seChoice) {
  notes    <- character(0)
  # With continuous indicators, the factor posterior is normal and MoFIA checks its adapted rule against the closed form.
  if (hasFit && length(spec[["categorical"]]) == 0L)
    notes <- gettext("With only continuous indicators, the model log-likelihood is calculated by integrating over the factors exactly, up to rounding.")

  excluded <- prepared[["nExcludedModerator"]] + prepared[["nExcludedResponse"]]
  if (length(excluded) == 1 && excluded > 0)
    notes <- c(notes, sprintf(ngettext(excluded,
      "%1$d case was excluded: %2$d with a missing moderator value and %3$d without any observed indicator.",
      "%1$d cases were excluded: %2$d with a missing moderator value and %3$d without any observed indicator."),
      excluded, prepared[["nExcludedModerator"]], prepared[["nExcludedResponse"]]))

  coding <- .mnlfaModeratorCodingNote(spec, prepared, includeContinuous = FALSE)
  if (nzchar(coding))
    notes <- c(notes, coding)

  if (length(spec[["continuous"]]) == 0) {
    # The models share the data and factor structure. Compare the parameters MoFIA actually built,
    # since spacing selections for items with only two observed categories have no effect.
    scalar <- models[["invarianceTestScalar"]][["mofiaModel"]][["par"]]
    strict <- models[["invarianceTestStrict"]][["mofiaModel"]][["par"]]
    if (!is.null(scalar) && identical(scalar, strict))
      notes <- c(notes, gettext("With only categorical indicators, the scalar and strict models are identical."))
  }

  if (anyComparison)
    notes <- c(notes, if (seChoice == "standard")
      gettext("\u0394(\u22122LL) is the difference in \u22122 log-likelihood. Test: likelihood-ratio test; Statistic = \u0394(\u22122LL).")
    else
      gettext("\u0394(\u22122LL) is the difference in \u22122 log-likelihood. Test: Satorra-Bentler (2001) scaled likelihood-ratio test; Statistic = \u0394(\u22122LL) / Scaling factor."))
  return(notes)
}

# A moderator value for a note: up to 6 significant digits, without trailing zeros.
.mnlfaFormatValue <- function(x) format(signif(x, 6), trim = TRUE)

# How the moderators enter the model, for the classes present.
.mnlfaModeratorCodingNote <- function(spec, prepared, includeContinuous = TRUE) {
  info    <- prepared[["moderatorInfo"]]
  classes <- vapply(info, function(x) x[["class"]], "")
  parts   <- character(0)
  if (includeContinuous && any(classes == "continuous"))
    parts <- c(parts, gettext("Continuous moderators were standardized on the analysed sample; their effects are per standard deviation."))
  if (any(classes == "binary")) {
    codes <- vapply(info[classes == "binary"], function(x)
      gettextf("%1$s: %2$s = 0 (reference group), %3$s = 1", spec[["decoded"]][[x[["variable"]]]],
               .mnlfaFormatValue(x[["binaryValues"]][1]), .mnlfaFormatValue(x[["binaryValues"]][2])), "")
    parts <- c(parts, gettextf("Two-valued moderators are coded 0 for the lower value (the reference group: the baselines refer to it) and 1 for the higher value (%s).",
                               paste(codes, collapse = "; ")))
  }
  nominal <- info[classes == "nominal"]
  twoLevels <- vapply(nominal, function(x) length(x[["levels"]]) == 2L, TRUE)
  for (x in nominal[twoLevels]) {
    parts <- c(parts, gettextf("Estimates involving %1$s compare the group with %1$s = %2$s to the reference group (%1$s = %3$s).",
                               spec[["decoded"]][[x[["variable"]]]], x[["levels"]][2], x[["levels"]][1]))
  }
  if (any(!twoLevels)) {
    references <- vapply(nominal[!twoLevels], function(x)
      gettextf("%1$s: %2$s", spec[["decoded"]][[x[["variable"]]]], x[["levels"]][1]), "")
    parts <- c(parts, gettextf("Nominal moderators are dummy-coded against the reference level (%s).",
                               paste(references, collapse = "; ")))
  }
  return(paste(parts, collapse = " "))
}
