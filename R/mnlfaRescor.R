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

# MNLFA with MoFIA: the residual correlation of a pair of categorical indicators (MoFIA's `rescor`). It is part of every
# model's definition and reported as its estimate only (no standard error, test or interval; MoFIA's mofia_rescor()).

#' The residual-correlation table: one row per enabled model
#'
#' Shown only when a pair is defined (`spec$rescor`). The estimate is MoFIA's `fit$rescor$rho`, shown for every model
#' that has estimates; footnotes: at the bound (verified or not), poorly determined (internal SE > .10), and why a model
#' has no estimate. Rebuilt from the cached fits; never fits.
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

  items      <- unname(spec[["decoded"]][spec[["rescor"]][["items"]]])
  indicators <- paste(items, collapse = " – ")
  sign       <- if (spec[["rescor"]][["sign"]] < 0) gettext("Negative") else gettext("Positive")
  notes      <- .mnlfaRescorNotes()

  for (key in names(models)) {
    label   <- .mnlfaModelLabel(key)
    row     <- list(model = label, indicators = indicators, sign = sign, rho = NA_real_)
    rowNote <- character(0)
    fit     <- if (!is.null(fits[[key]])) fits[[key]][["fit"]]
    outcome <- if (!is.null(fits[[key]])) .mnlfaFitOutcome(fits[[key]], label, spec[["decoded"]])
    if (length(models[[key]][["errors"]]) > 0 || is.null(fit) || !isTRUE(outcome[["estimates"]]) ||
        is.null(fit[["rescor"]])) {
      rowNote <- notes[["none"]]
    } else {
      rc         <- fit[["rescor"]]
      row[["rho"]] <- rc[["rho"]]
      status     <- as.character(rc[["status"]])
      if (identical(status, "boundary"))
        rowNote <- c(rowNote, notes[["boundary"]])
      else if (identical(status, "boundary_unverified"))
        rowNote <- c(rowNote, notes[["boundaryUnverified"]])
      if (isTRUE(rc[["poorly_determined"]]) && !identical(status, "boundary"))
        rowNote <- c(rowNote, notes[["poorlyDetermined"]])
      if (!identical(outcome[["outcome"]], "converged"))
        rowNote <- c(rowNote, notes[["notConverged"]])
    }
    table$addRows(row, rowNames = key)
    for (note in rowNote)
      table$addFootnote(note, colNames = "rho", rowNames = key)
  }
  table$addFootnote(notes[["general"]])
  return()
}

# The texts of the residual-correlation table.
.mnlfaRescorNotes <- function() {
  list(
    general            = gettext("The correlation of the two indicators' latent-response residuals, conditional on the factors and moderators. It is part of each model's definition, not a hypothesis the model tests, so it is reported without standard error, test or interval. It is not the residual correlation of 'Check model fit per group', which compares observed and model-implied correlations."),
    boundary           = gettext("At its bound (0): the data show no dependence in the chosen direction. There may be little dependence, the opposite sign, or a small dependence that ends at 0 by sampling variation. At the bound the model equals the model without the pair."),
    boundaryUnverified = gettext("At its bound (0), but this solution is not verified as a maximum, so comparisons with this model are not available."),
    poorlyDetermined   = gettext("Poorly determined by these data: its internal standard error exceeds 0.10."),
    notConverged       = gettext("The model did not reach a verified maximum (see 'Global Invariance Fit'); the estimate is shown for information only."),
    none               = gettext("No estimate: the model was not fitted or not accepted (see 'Global Invariance Fit').")
  )
}
