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

# MNLFA with MoFIA: the residual correlation of a pair of indicators, continuous, ordinal or one of each (MoFIA's
# `rescor`). It is part of every model's definition and reported as its estimate only (no standard error, test or
# interval; MoFIA's mofia_rescor()).

#' The residual-correlation table: one row per enabled model and residual correlation
#'
#' Shown only when a pair is defined (`spec$rescor`). The estimates come from MoFIA's public `mofia_rescor()`, one row per
#' residual correlation of the fit (so several pairs would need no change here), shown for every model
#' that has estimates; footnotes: at the bound (verified or not), not verified because a continuous indicator of the pair
#' has a residual variance of practically 0 (MoFIA's `fit$pair_heywood`), poorly determined (internal SE > .10), and why
#' a model has no estimate. Rebuilt from the cached fits; never fits.
#' @noRd
.mnlfaRescorTable <- function(jaspResults, spec, models, fits) {
  if (is.null(spec[["rescor"]])) {
    if (!is.null(jaspResults[["mofiaRescorTable"]]))
      jaspResults[["mofiaRescorTable"]] <- NULL
    return()
  }
  if (!is.null(jaspResults[["mofiaRescorTable"]]))
    return()

  table <- createJaspTable(gettext("Residual Correlation"))
  table$dependOn(.mnlfaMofiaDisplayDeps)
  table$position <- 101.5
  jaspResults[["mofiaRescorTable"]] <- table
  table$addColumnInfo(name = "model",      title = gettext("Model"),      type = "string")
  table$addColumnInfo(name = "indicators", title = gettext("Indicators"), type = "string")
  table$addColumnInfo(name = "sign",       title = gettext("Sign"),       type = "string")
  table$addColumnInfo(name = "rho",        title = gettext("Estimate"),   type = "number")

  decode <- function(item) if (item %in% names(spec[["decoded"]])) unname(spec[["decoded"]][[item]]) else item
  pairLabel <- function(items) paste(vapply(items, decode, ""), collapse = " \u2013 ")
  signLabel <- function(sign) if (sign < 0) gettext("Negative") else gettext("Positive")
  notes     <- .mnlfaRescorNotes()

  for (key in names(models)) {
    label   <- .mnlfaModelLabel(key)
    fit     <- if (!is.null(fits[[key]])) fits[[key]][["fit"]]
    outcome <- if (!is.null(fits[[key]])) .mnlfaFitOutcome(fits[[key]], label, spec[["decoded"]])
    # One row per pair, from MoFIA's public mofia_rescor() (one row per residual correlation of the fit)
    pairs   <- if (length(models[[key]][["errors"]]) == 0 && !is.null(fit) && isTRUE(outcome[["estimates"]]) &&
                   !is.null(fit[["model"]][["rescor"]]))
      tryCatch(MoFIA::mofia_rescor(fit), error = function(e) NULL)
    if (is.null(pairs) || nrow(pairs) == 0) {
      table$addRows(list(model = label, indicators = pairLabel(spec[["rescor"]][["items"]]),
                         sign = signLabel(spec[["rescor"]][["sign"]]), rho = NA_real_), rowNames = key)
      table$addFootnote(notes[["none"]], colNames = "rho", rowNames = key)
      next
    }
    for (k in seq_len(nrow(pairs))) {
      rowName <- if (k == 1) key else paste0(key, "_pair", k)
      status  <- as.character(pairs[["status"]][k])
      rowNote <- character(0)
      heywood <- fit[["pair_heywood"]]          # a continuous member at T = 0 that MoFIA's refits did not resolve
      if (length(heywood) > 0)
        rowNote <- c(rowNote, sprintf(notes[["pairHeywood"]], paste(vapply(heywood, decode, ""), collapse = ", ")))
      else if (identical(status, "boundary"))
        rowNote <- c(rowNote, notes[["boundary"]])
      else if (identical(status, "boundary_unverified"))
        rowNote <- c(rowNote, notes[["boundaryUnverified"]])
      if (isTRUE(pairs[["poorly_determined"]][k]) && !identical(status, "boundary"))
        rowNote <- c(rowNote, notes[["poorlyDetermined"]])
      if (!identical(outcome[["outcome"]], "converged") && length(heywood) == 0)
        rowNote <- c(rowNote, notes[["notConverged"]])
      table$addRows(list(model = if (k == 1) label else "", indicators = pairLabel(c(pairs[["item1"]][k], pairs[["item2"]][k])),
                         sign = signLabel(pairs[["sign"]][k]), rho = pairs[["rho"]][k]), rowNames = rowName)
      for (note in rowNote)
        table$addFootnote(note, colNames = "rho", rowNames = rowName)
    }
  }
  table$addFootnote(notes[["general"]])
  return()
}

# The texts of the residual-correlation table.
.mnlfaRescorNotes <- function() {
  list(
    general            = gettext("The correlation of the two indicators' residuals (for an ordinal indicator, its latent-response residual), conditional on the factors and moderators. It is part of each model's definition, not a hypothesis the model tests, so it is reported without standard error, test or interval."),
    boundary           = gettext("At its bound (0): the data show no dependence in the chosen direction. There may be little dependence, the opposite sign, or a small dependence that ends at 0 by sampling variation. At the bound the model equals the model without the pair."),
    boundaryUnverified = gettext("At its bound (0), but this solution is not verified as a maximum, so comparisons with this model are not available."),
    pairHeywood        = gettext("Not verified as a maximum: the residual variance of %s, an indicator of the pair, is practically 0 for some or all cases, where the residual correlation has no effect, and refits from other starting values did not resolve this. Comparisons with this model are not available."),
    poorlyDetermined   = gettext("Poorly determined by these data: its internal standard error exceeds 0.10."),
    notConverged       = gettext("The model did not reach a verified maximum (see 'Global Invariance Fit'); the estimate is shown for information only."),
    none               = gettext("No estimate: the model was not fitted or not accepted (see 'Global Invariance Fit').")
  )
}
