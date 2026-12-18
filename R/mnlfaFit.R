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

# MNLFA with MoFIA: fitting, the convergence policy, the check of the factor correlation matrix and the standard
# errors per SE choice.
# Pure functions on fit objects; tests call them via jaspSem:::.

#' Fit one MoFIA model
#'
#' One mofia() call with the chosen link; every other argument stays at MoFIA's default (automatic quadrature,
#' no restarts, one thread). Warnings are kept verbatim, an error as its message.
#' `fitter` is a seam for tests; production always uses MoFIA::mofia.
#' @noRd
.mnlfaFitModel <- function(mofiaModel, link, fitter = MoFIA::mofia) {
  warnings <- character(0)
  fit <- tryCatch(
    withCallingHandlers(
      fitter(mofiaModel, link = link),
      warning = function(w) {
        warnings <<- c(warnings, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    ),
    error = function(e) e
  )
  if (inherits(fit, "error"))
    return(list(fit = NULL, error = conditionMessage(fit), errorClass = class(fit), warnings = warnings))
  return(list(fit = fit, error = NULL, errorClass = NULL, warnings = warnings))
}

# MoFIA's estimation failure (class "mofia_estimation_error", since MoFIA 2553b5b).
.mnlfaIsEstimationError <- function(fitResult) {
  return(!is.null(fitResult[["error"]]) && "mofia_estimation_error" %in% fitResult[["errorClass"]])
}

#' What JASP shows for one fit
#'
#' `outcome` is one of "error", "converged", "notConverged", "saddle", "singular", "failed" (factor correlation
#' matrix not positive definite) or "unknown". `estimates`: estimates and -2LL can be shown; `inference`: standard
#' errors, intervals, p-values and tests can be shown. `footnotes` are always shown: the status, the correlation-matrix
#' check, the notes on separation and Heywood cases, and model-specific quadrature notes and warnings.
#' `statusFootnotes` are only the status and the correlation-matrix notes, i.e. why inference is withheld (the
#' parameter tables carry these). A singular fit is explained by a Heywood case (MoFIA's `fit$heywood`), else by
#' separation (`fit$separation`), else as not identified; a moderator far from 0 is named. `decoded`: display names.
#' @noRd
.mnlfaFitOutcome <- function(fitResult, label, decoded) {
  out <- list(outcome = "error", estimates = FALSE, inference = FALSE, footnotes = character(0), error = NULL,
              statusFootnotes = character(0))

  # Quadrature warnings are always shown, also when the fit then failed. A check that failed at its limit gets its own
  # note below (MoFIA's warning advises arguments, nq and accuracy, that JASP does not offer).
  warnings           <- fitResult[["warnings"]]
  quadratureWarnings <- unique(warnings[grepl("quadrature", warnings, ignore.case = TRUE) &
                                        !grepl("quadrature check failed at its limit", warnings, fixed = TRUE)])
  quadratureNotes    <- if (length(quadratureWarnings) > 0)
    gettextf("MoFIA reported a quadrature problem: %s", quadratureWarnings) else character(0)

  if (.mnlfaIsEstimationError(fitResult)) {
    # MoFIA's own text is long and advises restarts that JASP does not offer; it is listed under "Show warnings".
    # A closed threshold gap (threshold spacing) has its own cause and remedies.
    out[["error"]]     <- if (grepl("A threshold gap is (nearly) zero", fitResult[["error"]], fixed = TRUE))
      gettextf("Model %s could not be fitted: the distance between two adjacent thresholds of an indicator reached zero at some moderator values. Log-linear threshold spacing keeps the thresholds ordered; fewer moderator terms (squares, cubes, interactions) or merging sparse categories can also help.",
               label)
    else
      gettextf("Model %s could not be fitted: the estimation did not reach a valid solution. The model may not be identified by these data; check the anchor indicators.",
               label)
    out[["footnotes"]] <- quadratureNotes
    return(out)
  }
  if (!is.null(fitResult[["error"]]) || is.null(fitResult[["fit"]])) {
    out[["error"]]     <- gettextf("Model %1$s could not be fitted. MoFIA reported: %2$s", label,
                                   if (is.null(fitResult[["error"]])) gettext("no result") else fitResult[["error"]])
    out[["footnotes"]] <- quadratureNotes
    return(out)
  }

  fit         <- fitResult[["fit"]]
  status      <- if (is.null(fit[["status"]])) NA_character_ else as.character(fit[["status"]])[1]
  columnLabel <- .mnlfaColumnLabeller(fit, decoded)
  heywood     <- .mnlfaHeywoodLabels(fit, decoded, columnLabel)
  heywoodInfo <- .mnlfaHeywoodInfo(fit)
  separation  <- .mnlfaSeparationLabels(fit, decoded, columnLabel)
  out[["estimates"]] <- TRUE
  quadratureNote     <- .mnlfaQuadratureFailedNote(fit)
  if (isTRUE(fit[["converged"]]) && identical(status, "ok")) {
    out[["outcome"]]   <- "converged"
    out[["inference"]] <- TRUE
  } else if (identical(status, "ok") && length(quadratureNote) > 0) {
    out[["outcome"]]   <- "notConverged"
    out[["footnotes"]] <- quadratureNote
    quadratureNote     <- character(0)
  } else if (identical(status, "ok") && length(fit[["pair_heywood"]]) > 0) {
    # MoFIA stops a fit whose continuous pair indicator keeps a residual variance of practically 0 (where the residual
    # correlation has no effect) as not converged after its refits: say why, not "did not converge"
    name <- function(v) if (v %in% names(decoded)) unname(decoded[[v]]) else v
    out[["outcome"]]   <- "notConverged"
    out[["footnotes"]] <- gettextf("The residual variance of %s, an indicator of the residual correlation, is practically 0 for some or all cases, where the residual correlation has no effect; refits from other starting values did not resolve this, so the solution is not a verified maximum. Standard errors and tests are not shown.",
                                   paste(vapply(fit[["pair_heywood"]], name, ""), collapse = ", "))
  } else if (identical(status, "ok")) {
    out[["outcome"]]   <- "notConverged"
    out[["footnotes"]] <- gettextf("The model did not converge (Newton decrement %s). Standard errors and tests are not shown.",
                                   format(fit[["newton_decrement"]], digits = 3))
  } else if (identical(status, "saddle")) {
    out[["outcome"]]   <- "saddle"
    out[["footnotes"]] <- gettext("The solution is a saddle point, not a maximum. Standard errors and tests are not available.")
  } else if (identical(status, "singular")) {
    out[["outcome"]]   <- "singular"
    out[["footnotes"]] <- if (length(heywood) > 0)
      sprintf(ngettext(length(heywood),
        "The residual variance of %s is practically 0 (possibly a maximum at the boundary of the parameter space, a Heywood case, not verified for this model), and the information matrix is singular or unstable in that direction, so standard errors and tests are not available. The data may support no residual variance for this indicator, or the model may be misspecified.",
        "The residual variances of %s are practically 0 (possibly maxima at the boundary of the parameter space, Heywood cases, not verified for this model), and the information matrix is singular or unstable in those directions, so standard errors and tests are not available. The data may support no residual variance for these indicators, or the model may be misspecified."),
        paste(heywood, collapse = ", "))
    else if (length(separation) > 0)
      gettext("The information matrix is singular, so standard errors and tests are not available. Separation can make it singular, e.g. when the group with the extreme responses is the reference level or the moderator is not coded 0/1.")
    else
      gettext("The information matrix is singular: the model is not identified by these data. Standard errors and tests are not available. Check the anchor indicators.")
    far <- .mnlfaFarModerators(fit, columnLabel)
    if (length(heywood) == 0 && length(far) > 0)
      out[["footnotes"]] <- c(out[["footnotes"]], gettextf("A moderator is far from 0 relative to its spread (%s); this can make an identified model look singular. Recoding it, e.g. to 0/1, helps.",
                                                           paste(far, collapse = ", ")))
  } else {
    # Never silent: a status this version does not know withholds inference with a footnote.
    out[["outcome"]]   <- "unknown"
    out[["footnotes"]] <- gettextf("MoFIA reported the fit status '%s', which this version does not recognize. Standard errors and tests are not shown.",
                                   status)
  }
  out[["footnotes"]] <- c(out[["footnotes"]], quadratureNote)       # a saddle or singular fit whose check failed too

  # With three or more (substantive) factors the constant correlations must form a positive definite matrix.
  if (length(.mnlfaFactorIndices(fit[["model"]])) >= 3) {
    R <- .mnlfaCorrelationMatrix(fit)
    if (!.mnlfaIsPositiveDefinite(R)) {
      out[["outcome"]]   <- "failed"
      out[["inference"]] <- FALSE
      out[["footnotes"]] <- c(out[["footnotes"]], gettext("The estimated factor correlation matrix is not positive definite."))
    }
  }

  out[["statusFootnotes"]] <- out[["footnotes"]]
  # Shown for the model at any status (the parameter tables mark the parameters concerned).
  if (length(separation) > 0)
    out[["footnotes"]] <- c(out[["footnotes"]], .mnlfaSeparationFootnote(fit, separation, decoded, columnLabel))
  if (length(heywood) > 0 && !identical(out[["outcome"]], "singular"))
    out[["footnotes"]] <- c(out[["footnotes"]], .mnlfaHeywoodFootnote(heywoodInfo, heywood))
  out[["footnotes"]] <- c(out[["footnotes"]], .mnlfaQuadratureFootnote(fit), quadratureNotes)
  return(out)
}

#' The display label of a model-matrix column of a fit
#'
#' Returns a function of MoFIA's column name: the term label (`.mnlfaTermLabels`), else the decoded name, else the
#' name itself.
#' @noRd
.mnlfaColumnLabeller <- function(fit, decoded) {
  columns <- colnames(fit[["model"]][["X"]])
  labels  <- .mnlfaTermLabels(fit[["model"]][["design"]], columns, decoded)
  function(column) {
    if (!is.null(labels) && column %in% names(labels))
      return(labels[[column]])
    if (column %in% names(decoded))
      return(decoded[[column]])
    return(column)
  }
}

#' The Heywood cases of a fit
#'
#' From MoFIA's `fit$heywood_parameters` (MoFIA 6e67339 and later: a data frame with one row per residual-variance
#' parameter at the boundary, `parameter`, `item`, `moderator` (a model-matrix column, NA = all cases), `value` (of the
#' group) and `verified`) and `fit$se_conditional` (parameters held at their values because their information was
#' numerically unstable). Returns `parameters`, `verified` (TRUE: the variance is 0 at the maximum, decided by MoFIA with
#' the likelihood at 0, so these parameters have no standard error, test or interval; FALSE: practically 0, not
#' verified, so inference is kept with a note unless `held`), `held` and `where` (one row per item and group: `item`,
#' `moderator`, `value`; NULL if there is none).
#' @noRd
.mnlfaHeywoodInfo <- function(fit) {
  hp <- fit[["heywood_parameters"]]
  if (!is.data.frame(hp) || nrow(hp) == 0)
    return(list(parameters = character(0), verified = FALSE, held = character(0), where = NULL))
  where <- unique(hp[, c("item", "moderator", "value"), drop = FALSE])
  return(list(parameters = as.character(hp[["parameter"]]), verified = isTRUE(any(hp[["verified"]])),
              held = as.character(fit[["se_conditional"]]), where = where))
}

#' The label of a group of cases of a moderator column
#'
#' Returns a function of a model-matrix column and its value: "moderator = value" with the column's display label
#' (`columnLabel`). A two-valued moderator enters the model coded 0/1; its original value is shown, from
#' `attr(fit, "jaspBinaryValues")` (its lower and higher value by variable, set by `.mnlfaOutput` from
#' `prepared$moderatorInfo`); without that attribute the coded value is shown.
#' @noRd
.mnlfaGroupLabeller <- function(fit, columnLabel) {
  binary <- attr(fit, "jaspBinaryValues")
  function(column, value) {
    original <- binary[[column]]
    shown    <- if (length(original) == 2 && isTRUE(value %in% c(0, 1))) original[value + 1] else value
    sprintf("%s = %s", columnLabel(column), .mnlfaFormatValue(shown))
  }
}

#' Where the residual variance of a Heywood item is at the boundary
#'
#' From `where` of `.mnlfaHeywoodInfo` (one row per item and group: `item`, `moderator` (a model-matrix column, NA = all
#' cases), `value`). NULL if not known, character(0) for all cases, else the groups as "moderator = value"
#' (`groupLabel`, from `.mnlfaGroupLabeller`).
#' @noRd
.mnlfaHeywoodGroups <- function(where, item, groupLabel) {
  rows <- if (is.data.frame(where)) where[as.character(where[["item"]]) == item, , drop = FALSE]
  if (is.null(rows) || nrow(rows) == 0)
    return(NULL)
  if (any(is.na(rows[["moderator"]])))
    return(character(0))
  return(vapply(seq_len(nrow(rows)), function(r)
    groupLabel(as.character(rows[["moderator"]][r]), rows[["value"]][r]), ""))
}

# The Heywood items of a fit (MoFIA's fit$heywood) by display name, with their groups when MoFIA gives them.
.mnlfaHeywoodLabels <- function(fit, decoded, columnLabel) {
  items <- as.character(fit[["heywood"]])
  where <- .mnlfaHeywoodInfo(fit)[["where"]]
  vapply(items, function(item) {
    name   <- if (item %in% names(decoded)) decoded[[item]] else item
    groups <- .mnlfaHeywoodGroups(where, item, .mnlfaGroupLabeller(fit, columnLabel))
    if (length(groups) == 0) name else gettextf("%1$s (%2$s)", name, paste(groups, collapse = "; "))
  }, "", USE.NAMES = FALSE)
}

#' The Heywood footnote of a fit whose information is not singular
#'
#' `info` from `.mnlfaHeywoodInfo`, `labels` from `.mnlfaHeywoodLabels`. Verified (MoFIA decided the boundary with the
#' likelihood at 0): the variance is 0, its parameters have no inference, the other standard errors are conditional on
#' the boundary. Not verified: possibly at the boundary; inference is kept with a note, unless MoFIA held the
#' parameters at their values (unstable information): then they have no standard error and the others are conditional.
#' @noRd
.mnlfaHeywoodFootnote <- function(info, labels) {
  n     <- length(labels)
  where <- paste(labels, collapse = ", ")
  if (isTRUE(info[["verified"]]))
    return(sprintf(ngettext(n,
      "Heywood case: the residual variance of %s is 0 at the maximum (at the boundary of the parameter space; verified with the likelihood at 0). Its parameters have no standard error, test or interval, and the other standard errors are conditional on this boundary. The data may support no residual variance for this indicator, or the model may be misspecified.",
      "Heywood cases: the residual variances of %s are 0 at the maximum (at the boundary of the parameter space; verified with the likelihood at 0). Their parameters have no standard error, test or interval, and the other standard errors are conditional on this boundary. The data may support no residual variance for these indicators, or the model may be misspecified."),
      where))
  if (length(info[["held"]]) > 0)
    return(sprintf(ngettext(n,
      "Heywood case: the residual variance of %s is practically 0 (possibly at the boundary of the parameter space; not verified for this model). Its information is numerically unstable, so its parameters have no standard error, test or interval, and the other standard errors are conditional on these parameters held at their values. The data may support no residual variance for this indicator, or the model may be misspecified.",
      "Heywood cases: the residual variances of %s are practically 0 (possibly at the boundary of the parameter space; not verified for this model). Their information is numerically unstable, so their parameters have no standard error, test or interval, and the other standard errors are conditional on these parameters held at their values. The data may support no residual variance for these indicators, or the model may be misspecified."),
      where))
  return(sprintf(ngettext(n,
    "Heywood case: the residual variance of %s is practically 0 (possibly at the boundary of the parameter space; not verified for this model). The standard errors and tests of its parameters may not be valid. The data may support no residual variance for this indicator, or the model may be misspecified.",
    "Heywood cases: the residual variances of %s are practically 0 (possibly at the boundary of the parameter space; not verified for this model). The standard errors and tests of their parameters may not be valid. The data may support no residual variance for these indicators, or the model may be misspecified."),
    where))
}

#' The separated parameters of a fit (MoFIA's fit$separation) as "item by moderator term"
#'
#' MoFIA gives one row per parameter with its `role`: "diverges" (no finite estimate: thresholds and threshold shifts)
#' or "not_informed" (loadings that only the separated cases informed). `role` keeps the rows of one role (NULL: all).
#' `moderator` is a model-matrix column, or several joined by ", " for a group across columns (e.g. a level of a nominal
#' moderator); MoFIA writes a comma inside a column name as "; " (`.mnlfaMofiaColumnNames`), so ", " separates columns.
#' @noRd
.mnlfaSeparationLabels <- function(fit, decoded, columnLabel, role = NULL) {
  separation <- fit[["separation"]]
  if (!is.data.frame(separation) || nrow(separation) == 0)
    return(character(0))
  if (!is.null(role) && "role" %in% names(separation))
    separation <- separation[as.character(separation[["role"]]) %in% role, , drop = FALSE]
  if (nrow(separation) == 0)
    return(character(0))
  unique(vapply(seq_len(nrow(separation)), function(r) {
    item    <- as.character(separation[["item"]][r])
    columns <- strsplit(as.character(separation[["moderator"]][r]), ", ", fixed = TRUE)[[1]]
    gettextf("%1$s by %2$s", if (item %in% names(decoded)) decoded[[item]] else item,
             paste(vapply(columns, columnLabel, ""), collapse = ", "))
  }, ""))
}

#' The separation footnote of a fit
#'
#' `labels` from `.mnlfaSeparationLabels` (all roles). Names the items and moderator terms concerned, says what has no
#' finite estimate (role "diverges") and, if any, which loadings the data do not inform (role "not_informed").
#' @noRd
.mnlfaSeparationFootnote <- function(fit, labels, decoded, columnLabel) {
  uninformed <- .mnlfaSeparationLabels(fit, decoded, columnLabel, "not_informed")
  note <- gettextf("Separation (%s): in a group of cases, or along a moderator, all responses to the indicator are in its lowest or in its highest category, so its thresholds or threshold shifts concerned have no finite estimate (they diverge).",
                   paste(labels, collapse = ", "))
  if (length(uninformed) > 0)
    note <- paste(note, gettextf("Loadings that only these cases informed are not informed by the data (%s).",
                                 paste(uninformed, collapse = ", ")))
  return(paste(note, gettext("Their standard errors, tests and intervals are not shown, and likelihood-ratio tests that involve this model are not available. Remove that moderation, or combine groups or categories.")))
}

# The large threshold shifts of a fit (MoFIA's fit$large_shift) as "item by moderator term".
.mnlfaLargeShiftLabels <- function(fit, decoded, columnLabel) {
  shift <- fit[["large_shift"]]
  if (!is.data.frame(shift) || nrow(shift) == 0)
    return(character(0))
  par     <- fit[["model"]][["par"]]
  columns <- colnames(fit[["model"]][["X"]])
  unique(vapply(seq_len(nrow(shift)), function(r) {
    item <- as.character(shift[["item"]][r])
    name <- if (item %in% names(decoded)) decoded[[item]] else item
    i    <- match(as.character(shift[["parameters"]][r]), par[["name"]])
    if (is.na(i) || is.na(par[["mod"]][i]))
      return(name)
    gettextf("%1$s by %2$s", name, columnLabel(columns[par[["mod"]][i]]))
  }, ""))
}

#' Moderator columns used by the fit and far from 0 relative to their spread
#'
#' MoFIA's rule (mofia_model(): |mean| > 10 SD over the model's moderator matrix), by display label. With standardized
#' continuous moderators and 0/1 dummies only a binary numeric moderator coded far from 0 (e.g. two years) qualifies.
#' @noRd
.mnlfaFarModerators <- function(fit, columnLabel) {
  model <- fit[["model"]]
  X <- model[["X"]]
  if (is.null(X) || NCOL(X) == 0)
    return(character(0))
  used <- sort(unique(stats::na.omit(model[["par"]][["mod"]])))
  if (length(used) == 0)
    return(character(0))
  X <- X[, used, drop = FALSE]
  far <- colnames(X)[apply(X, 2, function(x) {
    s <- stats::sd(x)
    is.finite(s) && s > 0 && abs(mean(x)) > 10 * s
  })]
  return(vapply(far, columnLabel, "", USE.NAMES = FALSE))
}

#' The substantive factors of a MoFIA model (indices)
#'
#' All factors except the residual factor of a residual correlation (`model$rescor$factor`), which has no loadings,
#' means or correlations of its own (its variance is the residual correlation's psi). Never shown as a factor.
#' @noRd
.mnlfaFactorIndices <- function(model) setdiff(seq_along(model[["factors"]]), model[["rescor"]][["factor"]])

#' The factor correlation matrix from the baseline Fisher-z correlations
#'
#' Built structurally from `model$par` (block "r0", column `pair`) and `model$pairs`; never from names.
#' @noRd
.mnlfaCorrelationMatrix <- function(fit) {
  model <- fit[["model"]]
  par   <- model[["par"]]
  if (length(fit[["coefficients"]]) != nrow(par))
    stop(gettext("The coefficients of the MoFIA fit do not match its parameter table."))
  R <- diag(length(model[["factors"]]))
  for (i in which(par[["block"]] == "r0")) {
    factors <- model[["pairs"]][par[["pair"]][i], ]
    R[factors[1], factors[2]] <- R[factors[2], factors[1]] <- tanh(unname(fit[["coefficients"]][i]))
  }
  keep <- .mnlfaFactorIndices(model)                 # without the residual factor of a residual correlation
  return(R[keep, keep, drop = FALSE])
}

.mnlfaIsPositiveDefinite <- function(R) {
  if (!all(is.finite(R)))
    return(FALSE)
  return(min(eigen(R, symmetric = TRUE, only.values = TRUE)[["values"]]) > 1e-8)
}

#' The model-specific quadrature footnote for ordinal and mixed fits
#'
#' Refits = position of the fitted node count in the recorded sequence minus one; 0 when no check was
#' recorded. The fit table reports exact integration for continuous-only fits in a general note.
#' @noRd
.mnlfaQuadratureFootnote <- function(fit) {
  if (all(fit[["model"]][["cont"]]))
    return(character(0))
  quadrature <- fit[["quadrature"]]
  refits <- if (is.null(quadrature) || NROW(quadrature) == 0) 0L else match(fit[["nq"]], quadrature[["nq"]]) - 1L
  if (is.na(refits))
    return(gettextf("The model log-likelihood was approximated using %d quadrature points per factor. The number of refits after the accuracy check could not be determined.",
                    as.integer(fit[["nq"]])))
  return(sprintf(ngettext(as.integer(refits),
                          "The model log-likelihood was approximated using %1$d quadrature points per factor. The model was refitted %2$d time after the accuracy check.",
                          "The model log-likelihood was approximated using %1$d quadrature points per factor. The model was refitted %2$d times after the accuracy check."),
                 as.integer(fit[["nq"]]), as.integer(refits)))
}

#' The note of a fit whose quadrature check failed at its limit (MoFIA's `quadrature_failed`, since MoFIA a5b2b8e)
#'
#' Such a fit is not a verified maximum: MoFIA reports it as not converged and refuses tests that need a maximum, and
#' JASP shows its estimates without standard errors and tests. The numbers are those of the last check
#' (`$quadrature_checks`). Empty when the check passed.
#' @noRd
.mnlfaQuadratureFailedNote <- function(fit) {
  if (!isTRUE(fit[["quadrature_failed"]]))
    return(character(0))
  checks <- fit[["quadrature_checks"]]
  last   <- if (NROW(checks) > 0) checks[NROW(checks), , drop = FALSE]
  if (is.null(last) || !isTRUE(is.finite(last[["abs_change"]])))
    return(gettext("The quadrature check failed at its limit, so the estimates may miss the maximum; standard errors and tests are not shown. Very discriminating indicators can cause this."))
  # MoFIA checks the total log-likelihood with an intermediate rule when the finer rule passes.
  if (last[["abs_change"]] <= 0.005 && isTRUE(is.finite(last[["nq_mid"]]))) {
    if (!isTRUE(is.finite(last[["change_mid"]])))
      return(gettextf("The quadrature check failed at its limit. The log-likelihood could not be evaluated with the intermediate rule of %d quadrature points per factor. The estimates may therefore miss the maximum, so standard errors and tests are not shown. Very discriminating indicators can cause this.",
                      as.integer(last[["nq_mid"]])))
    return(gettextf("The quadrature check failed at its limit. Using %1$d instead of %2$d quadrature points per factor changed the total log-likelihood by %3$s in absolute value (allowed maximum 0.005). The estimates may therefore miss the maximum, so standard errors and tests are not shown. Very discriminating indicators can cause this.",
                    as.integer(last[["nq_mid"]]), as.integer(last[["nq"]]), format(signif(abs(last[["change_mid"]]), 2))))
  }
  return(gettextf("The quadrature check failed at its limit. Using %1$d instead of %2$d quadrature points per factor changed the log-likelihood by %3$s, summed over cases in absolute value (allowed maximum 0.005). The estimates may therefore miss the maximum, so standard errors and tests are not shown. Very discriminating indicators can cause this.",
                  as.integer(last[["nq_finer"]]), as.integer(last[["nq"]]), format(signif(last[["abs_change"]], 2))))
}

# The covariance matrix of each SE choice; MLF is never used.
.mnlfaSeSource <- function(seChoice) {
  switch(seChoice,
         robustHuberWhite                   = list(information = "exact",   type = "MLR"),
         robustHuberWhiteReducedInformation = list(information = "reduced", type = "MLR"),
         standard                           = list(information = "exact",   type = "ML"),
         stop(gettextf("Unknown standard error choice: %s", seChoice)))
}

#' Standard errors of one fit for the selected SE choice
#'
#' Returns `available`, the covariance matrix `vcov`, the standard errors `se` (aligned with the
#' coefficients; NA where the variance is negative or not finite), `footnotes` (why no standard errors
#' are available, e.g. a reduced information matrix that is not positive definite) and
#' `varianceFootnotes` (single parameters without a standard error). Inference is never taken from
#' another SE type: when the selected matrix is unavailable there are no standard errors.
#' @noRd
.mnlfaStandardErrors <- function(fitResult, outcome, seChoice) {
  out <- list(available = FALSE, vcov = NULL, se = NULL, footnotes = character(0), varianceFootnotes = character(0),
              type = NULL)
  if (!isTRUE(outcome[["inference"]]))
    return(out)        # the status footnote of the outcome explains why

  fit    <- fitResult[["fit"]]
  source <- .mnlfaSeSource(seChoice)
  block  <- fit[["vcov"]][[source[["information"]]]]
  if (is.null(block)) {
    out[["footnotes"]] <- if (source[["information"]] == "reduced" && !is.null(fit[["boundary"]]))
      gettext("Standard errors with reduced information are not computed for a model with a residual variance at the boundary of the parameter space (see the Heywood note). The default (exact information) standard errors are available.")
    else if (source[["information"]] == "reduced")
      gettext("Standard errors with reduced information are not available for this model, because the reduced information matrix is not positive definite. The default (exact information) standard errors are available.")
    else
      gettext("Standard errors are not available for this model.")
    return(out)
  }
  V <- block[[source[["type"]]]]
  k <- length(fit[["coefficients"]])
  if (!is.matrix(V) || nrow(V) != k || ncol(V) != k) {
    out[["footnotes"]] <- gettext("Standard errors are not available for this model.")
    return(out)
  }

  # MoFIA pads the rows and columns of parameters without a standard error with zeros (a residual variance at a verified
  # boundary, or held at its value; see .mnlfaHeywoodInfo): a sampling variance of 0 is an unavailable standard error.
  # Those parameters have their own note; only other variances that are not positive get the footnote here.
  variances <- diag(V)
  se        <- rep(NA_real_, k)
  ok        <- is.finite(variances) & variances > 0
  se[ok]    <- sqrt(variances[ok])
  names(se) <- names(fit[["coefficients"]])
  heywood   <- .mnlfaHeywoodInfo(fit)
  explained <- names(se) %in% c(if (heywood[["verified"]]) heywood[["parameters"]], heywood[["held"]])
  if (any(!ok & !explained))
    out[["varianceFootnotes"]] <- sprintf(ngettext(sum(!ok & !explained),
      "The estimated sampling variance of %s is not positive or not finite; its standard error is not shown.",
      "The estimated sampling variances of %s are not positive or not finite; their standard errors are not shown."),
      paste(names(fit[["coefficients"]])[!ok & !explained], collapse = ", "))
  out[["available"]] <- TRUE
  out[["vcov"]]      <- V
  out[["se"]]        <- se
  out[["type"]]      <- source[["type"]]
  return(out)
}
