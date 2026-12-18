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

# MNLFA with MoFIA: "Show syntax". Runnable R code that reproduces one model from a
# data frame `data` with the original (decoded) column names.

.mnlfaQuote <- function(x) encodeString(x, quote = "\"")

# Wrap between arguments so that a quoted name or level is never split.
.mnlfaSyntaxCall <- function(name, arguments) {
  inline <- paste0(name, "(", paste(arguments, collapse = ", "), ")")
  if (nchar(inline) <= 56L && !grepl("\n", inline, fixed = TRUE))
    return(inline)
  body <- paste(arguments, collapse = ",\n")
  return(paste0(name, "(\n  ", gsub("\n", "\n  ", body, fixed = TRUE), "\n)"))
}

.mnlfaChr <- function(x) {
  if (length(x) == 0)
    return("character(0)")
  return(.mnlfaSyntaxCall("c", .mnlfaQuote(x)))
}

.mnlfaColumn <- function(x) {
  ifelse(make.names(x) == x, paste0("dat$", x), paste0("dat[[", .mnlfaQuote(x), "]]"))
}

.mnlfaListName <- function(x) .mnlfaFormulaName(x)

# The fitted moderation arguments, with item keys decoded for the shown data and moderator
# columns already named as MoFIA names them for the shown formula and data.
.mnlfaModerationText <- function(x, decodeKeys = identity) {
  if (isTRUE(x)) return("TRUE")
  if (isFALSE(x)) return("FALSE")
  if (is.character(x)) return(.mnlfaChr(decodeKeys(x)))
  if (length(x) == 0) return("list()")
  entries <- vapply(x, .mnlfaModerationText, "")
  return(.mnlfaSyntaxCall("list", paste0(.mnlfaListName(decodeKeys(names(x))), " = ", entries)))
}

.mnlfaSeArguments <- function(seChoice) {
  switch(seChoice,
         robustHuberWhite                   = c(se = "MLR", information = "exact"),
         robustHuberWhiteReducedInformation = c(se = "MLR", information = "reduced"),
         standard                           = c(se = "ML",  information = "exact"))
}

#' R code for one model; the tests evaluate it on the fixture data
#'
#' Only for models whose moderation settings were read without errors. With `fit = FALSE` (a model
#' JASP refuses) the code reproduces the specification and stops before any fit.
#' @noRd
.mnlfaSyntax <- function(spec, prepared, model, fit = TRUE) {
  m       <- spec[["models"]][[model]]
  dec     <- function(x) unname(spec[["decoded"]][x])
  items   <- spec[["indicators"]]
  modVars <- spec[["moderatorVariables"]]
  tag     <- tolower(sub("^invarianceTest", "", model))
  itemText <- function(x) if (identical(x, items)) "items" else .mnlfaChr(dec(x))

  lines <- c("library(MoFIA)", "",
             paste("#", gettext("Prepare the data")),
             sprintf("items <- %s", .mnlfaChr(dec(items))),
             sprintf("moderators <- %s", .mnlfaChr(dec(modVars))),
             "dat <- as.data.frame(data)[, c(items, moderators), drop = FALSE]")

  nominal <- Filter(function(info) info[["class"]] == "nominal", prepared[["moderatorInfo"]])
  if (length(nominal) || length(spec[["categorical"]]))
    lines <- c(lines, "", paste("#", gettext("Use the level order from JASP")))
  for (info in nominal) {
    column <- .mnlfaColumn(dec(info[["variable"]]))
    lines  <- c(lines, sprintf("%s <- factor(%s, levels = %s)",
                               column, column, .mnlfaChr(info[["inputLevels"]])))
  }
  for (item in spec[["categorical"]]) {
    column <- .mnlfaColumn(dec(item))
    lines  <- c(lines, sprintf("%s <- as.integer(factor(%s, levels = %s))",
                               column, column, .mnlfaChr(prepared[["categoryLevels"]][[item]])))
  }

  lines <- c(lines, "",
             "keep <- stats::complete.cases(dat[moderators]) &",
             "  rowSums(!is.na(dat[items])) > 0",
             "dat <- dat[keep, , drop = FALSE]")
  binary <- Filter(function(info) info[["class"]] == "binary", prepared[["moderatorInfo"]])
  if (length(nominal) || length(binary))
    lines <- c(lines, "", paste("#", gettext("Set the reference groups")))
  for (info in nominal) {
    column <- .mnlfaColumn(dec(info[["variable"]]))
    lines  <- c(lines,
                sprintf("%s <- droplevels(%s)", column, column),
                sprintf("contrasts(%s) <- contr.treatment(levels(%s))", column, column))
  }
  for (info in binary) {
    column <- .mnlfaColumn(dec(info[["variable"]]))
    high   <- sprintf("%.17g", info[["binaryValues"]][2])
    lines  <- c(lines, sprintf("%s <- as.numeric(%s == %s)", column, column, high))
  }
  continuous <- itemText(spec[["continuous"]])
  if (spec[["preprocessing"]] != "none" && length(spec[["continuous"]])) {
    center <- spec[["preprocessing"]] == "center"
    heading <- if (center) gettext("Center the continuous indicators") else gettext("Standardize the continuous indicators")
    lines <- c(lines, "", paste("#", heading), sprintf("for (item in %s) {", continuous),
               "  x <- dat[[item]]",
               if (center)
                 "  dat[[item]] <- x - mean(x, na.rm = TRUE)"
               else
                 "  dat[[item]] <- (x - mean(x, na.rm = TRUE)) / sd(x, na.rm = TRUE)",
               "}")
  }

  loadings <- vapply(seq_along(spec[["factors"]]), function(k) {
    paste0(.mnlfaListName(spec[["factorNames"]][k]), " = ", itemText(spec[["factors"]][[k]][["indicators"]]))
  }, "")
  formula <- .mnlfaFormulaText(prepared[["formulaParts"]], dec, wrap = TRUE)
  se      <- .mnlfaSeArguments(spec[["seChoice"]])
  design  <- .mnlfaPreparedDesign(prepared)
  columns <- design[["columns"]]
  if (length(m[["excluded"]]) > 0) {
    shown <- list(formula = .mnlfaFormula(prepared[["formulaParts"]], dec),
                  data    = stats::setNames(prepared[["data"]][modVars], dec(modVars)))
    columns <- tryCatch(.mnlfaPreparedDesign(shown)[["columns"]], error = function(e) NULL)
    if (is.null(columns) || length(columns) != length(design[["columns"]]))
      return(sprintf("stop(%s)", .mnlfaQuote(gettext("The single moderators cannot be written as code with these variable names."))))
  }
  itemMod <- function(parameter) .mnlfaItemModeration(m, parameter, design, columns)
  itemModText <- function(x) if (is.character(x)) itemText(x) else .mnlfaModerationText(x, dec)
  factorMod <- function(parameter) .mnlfaModerationText(.mnlfaModerationList(m, parameter, design, columns))
  thresholdMod <- itemMod("intercepts")
  corMod <- .mnlfaCorrelationModeration(spec, m, design, columns)

  arguments <- c(
    "data = dat",
    "items = items",
    paste("loadings =", .mnlfaSyntaxCall("list", loadings)),
    paste("continuous =", continuous),
    paste("moderators =", formula),
    "standardize = TRUE",
    paste("loading_moderation =", itemModText(itemMod("loadings"))),
    paste("threshold_moderation =", itemModText(thresholdMod))
  )
  if (!identical(spec[["thresholdSpacing"]] %||% "constant", "constant")) {
    spacing <- .mnlfaSpacingModeration(spec, prepared, thresholdMod)
    arguments <- c(arguments,
                   paste("threshold_spacing =", .mnlfaQuote(spec[["thresholdSpacing"]])),
                   paste("spacing_moderation =", .mnlfaModerationText(spacing, dec)))
  }
  arguments <- c(arguments,
                 paste("resvar_moderation =", itemModText(itemMod("residualVariances"))),
                 paste("mean_moderation =", factorMod("means")),
                 paste("var_moderation =", factorMod("variances")),
                 paste("cor_moderation =", .mnlfaModerationText(corMod)))
  if (!is.null(spec[["rescor"]])) {
    rescor <- c(paste("items =", .mnlfaChr(dec(spec[["rescor"]][["items"]]))),
                if (spec[["rescor"]][["sign"]] < 0) "sign = -1" else "sign = 1")
    arguments <- c(arguments, paste("rescor =", .mnlfaSyntaxCall("list", rescor)))
  }
  arguments <- c(arguments, "identification = \"variance\"", "cov_param = \"fisherz\"", "sparse = 5")

  lines <- c(lines, "", paste("#", gettext("Specify the model")),
             sprintf("model_%s <- %s", tag, .mnlfaSyntaxCall("mofia_model", arguments)))
  if (fit) {
    lines <- c(lines, "", paste("#", gettext("Fit the model and summarize the estimates")),
               sprintf("fit_%s <- mofia(model_%s, link = %s)", tag, tag, .mnlfaQuote(spec[["link"]])),
               sprintf("summary(fit_%s, se = %s, information = %s)", tag, .mnlfaQuote(se[["se"]]),
                       .mnlfaQuote(se[["information"]])))
  } else {
    lines <- c(paste("#", gettext("See Global Invariance Fit for the reason JASP could not fit this model.")), "", lines)
  }
  return(paste(lines, collapse = "\n"))
}

# Escape for display in a jasp-code HTML element.
.mnlfaHtmlEscape <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  return(gsub(">", "&gt;", x, fixed = TRUE))
}
