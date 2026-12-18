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

# MNLFA with MoFIA: from the specification to mofia_model().

#' The exact argument list of mofia_model() for one enabled model
#'
#' All six moderation arguments are always explicit (MoFIA's defaults for mean_moderation and
#' var_moderation are TRUE). Names are the internal (encoded) column names.
#' @noRd
.mnlfaModelArgs <- function(spec, prepared, model) {
  m      <- spec[["models"]][[model]]
  design <- .mnlfaPreparedDesign(prepared)
  thresholdModeration <- .mnlfaItemModeration(m, "intercepts", design)
  args <- list(
    data                 = prepared[["data"]],
    items                = spec[["indicators"]],
    loadings             = stats::setNames(lapply(spec[["factors"]], `[[`, "indicators"), spec[["factorNames"]]),
    moderators           = prepared[["formula"]],
    standardize          = TRUE,
    continuous           = spec[["continuous"]],
    loading_moderation   = .mnlfaItemModeration(m, "loadings", design),
    threshold_moderation = thresholdModeration,
    resvar_moderation    = .mnlfaItemModeration(m, "residualVariances", design),
    mean_moderation      = .mnlfaModerationList(m, "means", design),
    var_moderation       = .mnlfaModerationList(m, "variances", design),
    cor_moderation       = .mnlfaCorrelationModeration(spec, m, design),
    identification       = "variance",
    cov_param            = "fisherz",
    sparse               = 5,
    rescor               = spec[["rescor"]]
  )
  if (!identical(spec[["thresholdSpacing"]] %||% "constant", "constant")) {
    args[["threshold_spacing"]]  <- spec[["thresholdSpacing"]]
    args[["spacing_moderation"]] <- .mnlfaSpacingModeration(spec, prepared, thresholdModeration)
  }
  return(args)
}

#' The spacing moderation of a model with Linear or Log-linear threshold spacing
#'
#' One setting for all ordinal indicators: every ordinal indicator with at least three observed categories, anchors
#' included, gets gap effects for the moderator columns that any intercept or threshold of the model depends on (TRUE:
#' all columns). FALSE if no intercept or threshold of the model is moderated (e.g. Scalar): then all thresholds are
#' invariant. The intercept (thresholds) settings of an indicator then concern its average threshold (MoFIA centres
#' the gap effects on it). `thresholdModeration` as returned by .mnlfaItemModeration(); binary indicators have no gaps.
#' @noRd
.mnlfaSpacingModeration <- function(spec, prepared, thresholdModeration) {
  ordinal  <- setdiff(spec[["indicators"]], spec[["continuous"]])
  eligible <- ordinal[vapply(ordinal, function(item) length(unique(stats::na.omit(prepared[["data"]][[item]]))) >= 3, TRUE)]
  if (length(thresholdModeration) == 0 || length(eligible) == 0)
    return(FALSE)
  columns <- if (!is.list(thresholdModeration) || any(vapply(thresholdModeration, isTRUE, TRUE))) TRUE
             else unique(unlist(thresholdModeration, use.names = FALSE))
  return(stats::setNames(rep(list(columns), length(eligible)), eligible))
}

#' The moderated loadings, intercepts (thresholds), or residual variances as mofia_model() takes them
#'
#' The ticked indicators, if every moderator moderates them. Otherwise a list with the moderator columns per indicator
#' (TRUE: all). An indicator has a term if all moderators of the term moderate it: squares and cubes follow their
#' moderator, an interaction needs both. `columns`: the names to use, one per column of `design`.
#' @noRd
.mnlfaItemModeration <- function(m, parameter, design, columns = design[["columns"]]) {
  if (length(m[["excluded"]][[parameter]]) == 0)
    return(m[[parameter]])
  return(.mnlfaModerationList(m, parameter, design, columns))
}

# For item or factor moderation, a named list maps each checked row to its moderator columns.
.mnlfaModerationList <- function(m, parameter, design, columns = design[["columns"]]) {
  rows <- m[[parameter]]
  if (length(rows) == 0)
    return(list())
  excluded <- m[["excluded"]][[parameter]]
  return(lapply(stats::setNames(rows, rows), function(row) {
    .mnlfaModerationColumns(excluded[[row]], design, columns)
  }))
}

.mnlfaCorrelationModeration <- function(spec, m, design, columns = design[["columns"]]) {
  if (length(spec[["factors"]]) != 2 || !m[["covariances"]])
    return(FALSE)
  excluded <- m[["excluded"]][["covariances"]][[.mnlfaFactorPairKey(spec)]]
  return(.mnlfaModerationColumns(excluded, design, columns))
}

.mnlfaModerationColumns <- function(excluded, design, columns) {
  if (length(excluded) == 0)
    return(TRUE)
  return(columns[!vapply(design[["variables"]], function(v) any(v %in% excluded), TRUE)])
}

#' Build the MoFIA model and collect its conditions
#'
#' MoFIA's identification diagnostics arrive as typed conditions (classes
#' `mofia_identification_error` / `mofia_identification_warning`, data frame `$issues`; MoFIA
#' 2f7556a). The condition objects are kept whole (class, message, issues) and translated by the
#' caller; other warnings are kept verbatim for "Show warnings". `constructor` is a seam for
#' tests of malformed conditions; production always uses `MoFIA::mofia_model`.
#' @noRd
.mnlfaBuildMofiaModel <- function(args, constructor = MoFIA::mofia_model) {
  identificationWarnings <- list()
  rescorWarnings         <- list()
  otherWarnings          <- character(0)
  result <- tryCatch(
    withCallingHandlers(
      do.call(constructor, args),
      mofia_identification_warning = function(w) {
        identificationWarnings[[length(identificationWarnings) + 1]] <<- w
        invokeRestart("muffleWarning")
      },
      mofia_rescor_warning = function(w) {
        rescorWarnings[[length(rescorWarnings) + 1]] <<- w
        invokeRestart("muffleWarning")
      },
      warning = function(w) {
        otherWarnings <<- c(otherWarnings, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    ),
    mofia_identification_error = function(e) e,
    error                      = function(e) e
  )
  out <- list(model = NULL, identificationError = NULL, identificationWarnings = identificationWarnings,
              rescorWarnings = rescorWarnings, error = NULL, warnings = otherWarnings)
  if (inherits(result, "mofia_identification_error"))
    out[["identificationError"]] <- result
  else if (inherits(result, "error"))
    out[["error"]] <- result
  else
    out[["model"]] <- result
  return(out)
}

#' A translated message for MoFIA's typed residual-correlation conditions
#'
#' `condition`: a `mofia_rescor_error` or `mofia_rescor_warning` (field `reason`; `n` for the warning). The indicator
#' and factor names come from the specification (display names); an unknown reason keeps MoFIA's text.
#' @noRd
.mnlfaRescorMessage <- function(condition, spec) {
  items  <- spec[["rescor"]][["items"]]
  shown  <- if (length(items) == 2) unname(spec[["decoded"]][items]) else c("", "")
  onF    <- function(item) Filter(function(f) item %in% f[["indicators"]], spec[["factors"]])
  title  <- function(item) { f <- onF(item); if (length(f) == 1) f[[1]][["title"]] else "" }
  pure   <- function(factor) {
    others <- unlist(lapply(Filter(function(f) !identical(f[["name"]], factor[["name"]]), spec[["factors"]]),
                            `[[`, "indicators"))
    setdiff(factor[["indicators"]], c(items, others))
  }
  reason <- if (is.null(condition[["reason"]])) "" else as.character(condition[["reason"]])
  switch(reason,
    cross_loading = {
      k <- which(vapply(items, function(i) length(onF(i)) != 1, TRUE))[1]
      gettextf("Residual correlation: both indicators must load on one factor only; '%s' loads on more than one factor.", shown[k])
    },
    different_factors = gettextf("Residual correlation: both indicators must belong to the same factor ('%1$s' is in '%2$s', '%3$s' in '%4$s').",
                                 shown[1], title(items[1]), shown[2], title(items[2])),
    too_few_pure_anchors = {
      f <- onF(items[1])
      gettextf("Residual correlation of '%1$s' and '%2$s': '%3$s' needs at least two further indicators that load only on it (it has %4$d). The residual correlation is fitted only under this condition, which guarantees that it is identified.",
               shown[1], shown[2], title(items[1]), if (length(f) == 1) length(pure(f[[1]])) else 0L)
    },
    quartet_not_observed = gettextf("Residual correlation of '%1$s' and '%2$s': no case answers both of them and two further indicators of '%3$s', so it cannot be estimated from these data.",
                                    shown[1], shown[2], title(items[1])),
    few_quartet_observations = gettextf("Residual correlation of '%1$s' and '%2$s': only %3$s cases answer both of them and two further indicators of '%4$s', so it is poorly determined by these data.",
                                        shown[1], shown[2], if (is.null(condition[["n"]])) "?" else condition[["n"]], title(items[1])),
    gettextf("Residual correlation: MoFIA reported: %s", conditionMessage(condition)))
}

#' Identification pre-checks of one model
#'
#' JASP's structural checks (fewer than two indicators; the distinct-anchor check) plus the
#' per-factor mean/variance classification read from MoFIA's typed conditions. Returns translated
#' errors (the model is refused) and warnings, the built MoFIA model and other MoFIA warnings.
#' @noRd
.mnlfaCheckIdentification <- function(spec, prepared, model, args = .mnlfaModelArgs(spec, prepared, model),
                                      constructor = MoFIA::mofia_model) {

  m      <- spec[["models"]][[model]]
  label  <- m[["label"]]
  titles <- stats::setNames(spec[["factorTitles"]], spec[["factorNames"]])
  out    <- list(errors = character(0), warnings = character(0), mofiaModel = NULL, mofiaWarnings = character(0))

  for (factor in spec[["factors"]])
    if (length(unique(factor[["indicators"]])) < 2)
      out[["errors"]] <- c(out[["errors"]], gettextf("Factor '%s' needs at least two indicators.", factor[["title"]]))
  if (length(out[["errors"]]) > 0)
    return(out)

  built <- .mnlfaBuildMofiaModel(args, constructor)
  out[["mofiaWarnings"]] <- built[["warnings"]]
  for (w in built[["rescorWarnings"]])
    out[["warnings"]] <- c(out[["warnings"]], .mnlfaRescorMessage(w, spec))

  if (inherits(built[["error"]], "mofia_rescor_error")) {
    out[["errors"]] <- .mnlfaRescorMessage(built[["error"]], spec)
    return(out)
  }
  if (!is.null(built[["error"]])) {
    out[["errors"]] <- gettextf("Model %1$s could not be set up. MoFIA reported: %2$s", label,
                                conditionMessage(built[["error"]]))
    return(out)
  }

  # Every typed condition is translated; a typed error always refuses the model, and a typed warning
  # always gives at least one warning, also when its $issues are missing or unusable.
  conditions <- c(if (!is.null(built[["identificationError"]])) list(built[["identificationError"]]),
                  built[["identificationWarnings"]])
  reported   <- list(means = NULL, variances = NULL)
  variables  <- if (length(conditions) > 0)
    tryCatch(with(.mnlfaPreparedDesign(prepared), stats::setNames(variables, columns)), error = function(e) NULL)
  # The moderator terms are named with their display labels (as in the parameter tables): from the MoFIA model's design
  # and columns when MoFIA built the model, otherwise (a refused model) from the prepared design.
  labels     <- if (length(conditions) > 0) {
    if (!is.null(built[["model"]]))
      .mnlfaTermLabels(built[["model"]][["design"]], colnames(built[["model"]][["X"]]), spec[["decoded"]])
    else
      .mnlfaPreparedTermLabels(prepared, spec[["decoded"]])
  }
  for (condition in conditions) {
    fromError  <- inherits(condition, "mofia_identification_error")
    translated <- .mnlfaIdentificationMessages(condition[["issues"]], m, titles, spec, fromError = fromError,
                                               conditionText = conditionMessage(condition), labels = labels,
                                               variables = variables)
    if (fromError && length(translated[["errors"]]) == 0)
      translated[["errors"]] <- gettextf("Model %1$s is not identified. MoFIA reported: %2$s", label,
                                         conditionMessage(condition))
    if (!fromError && length(translated[["warnings"]]) + length(translated[["errors"]]) == 0)
      translated[["warnings"]] <- gettextf("Model %1$s: MoFIA reported an identification problem: %2$s", label,
                                           conditionMessage(condition))
    out[["errors"]]   <- c(out[["errors"]], translated[["errors"]])
    out[["warnings"]] <- c(out[["warnings"]], translated[["warnings"]])
    reported[["means"]]     <- rbind(reported[["means"]], translated[["reported"]][["means"]])
    reported[["variances"]] <- rbind(reported[["variances"]], translated[["reported"]][["variances"]])
  }

  anchors <- .mnlfaDistinctAnchorMessages(spec, model, reported = reported)
  out[["errors"]]   <- unique(c(out[["errors"]], anchors[["errors"]]))
  out[["warnings"]] <- unique(c(out[["warnings"]], anchors[["warnings"]]))

  if (!is.null(built[["model"]])) {
    # JASP applies the mask itself: MoFIA must have kept every row it received.
    if (!identical(as.integer(built[["model"]][["cases"]][["index"]]), seq_len(nrow(args[["data"]]))))
      out[["errors"]] <- c(out[["errors"]], gettextf(
        "Model %s: MoFIA excluded cases that the analysis had kept. Please report this problem.", label))
    out[["mofiaModel"]] <- built[["model"]]
  }
  return(out)
}

# Translate MoFIA's $issues rows (columns factor, parameter, status; never the message text, except
# inside the generic frame for rows that cannot be classified). `labels`: display labels of the model-matrix columns;
# `variables`: the moderators of each. `reported`: the factors with a message, and the moderators it is about.
.mnlfaIdentificationMessages <- function(issues, m, titles, spec, fromError, conditionText = NULL, labels = NULL,
                                         variables = NULL) {
  label    <- m[["label"]]
  errors   <- character(0)
  warnings <- character(0)
  reported <- list(means = NULL, variances = NULL)

  usable <- is.data.frame(issues) && all(c("factor", "parameter", "status") %in% names(issues))
  if (!usable)
    return(list(errors = errors, warnings = warnings, reported = reported))

  field <- function(column, i) {
    if (!column %in% names(issues)) return(NA_character_)
    x <- issues[[column]][i]
    if (length(x) != 1 || is.na(x)) return(NA_character_)
    return(as.character(x))
  }

  for (i in seq_len(nrow(issues))) {
    factor    <- field("factor", i)
    parameter <- field("parameter", i)
    status    <- field("status", i)
    title     <- if (!is.na(factor) && factor %in% names(titles)) titles[[factor]] else NA_character_
    known     <- !is.na(title) && !is.na(parameter) && !is.na(status) && (
      (parameter == "mean"     && status %in% c("not_identified", "identified_by_loading_moderation")) ||
      (parameter == "variance" && status %in% c("not_identified", "identified_by_functional_form")) ||
      (parameter == "loadings" && status %in% c("not_identified", "identified_by_moderation",
                                                "identified_by_functional_form")))

    if (!known) {
      message <- field("message", i)
      if (is.na(message)) message <- conditionText
      text <- gettextf("Model %1$s: MoFIA reported an identification problem: %2$s", label, message)
      isError <- identical(status, "not_identified") ||
        (fromError && !(status %in% c("identified_by_loading_moderation", "identified_by_functional_form")))
      if (isError) errors <- c(errors, text) else warnings <- c(warnings, text)
      next
    }

    # A lone factor with fewer than three indicators (MoFIA's check of a single factor; JASP refuses fewer than two).
    if (parameter == "loadings") {
      if (status == "not_identified")
        errors <- c(errors, gettextf("Model %1$s is not identified: factor '%2$s' has only two indicators, all continuous, and neither its mean, its variance, its loadings nor its indicators' residual variances depend on the moderators, so its loadings and residual variances cannot be told apart. Use at least three indicators.",
                                     label, title))
      else if (status == "identified_by_moderation")
        warnings <- c(warnings, gettextf("Model %1$s: factor '%2$s' has only two indicators. Its loadings are identified only through the moderation of its mean, variance or loadings, or of its indicators' residual variances; estimates can be unstable. Check the fit status and the standard errors.",
                                         label, title))
      else
        warnings <- c(warnings, gettextf("Model %1$s: factor '%2$s' has only two indicators and nothing about it depends on the moderators. Its loadings are identified only through the shape of the logistic link: not with the probit link, nor with two binary indicators. Estimates can be unstable; check the fit status and the standard errors.",
                                         label, title))
      next
    }

    # Every text names the moderator terms of its issue row, with their display labels.
    terms <- .mnlfaIssueTerms(field("moderators", i), spec[["decoded"]], labels)
    issueModerators <- .mnlfaIssueModerators(field("moderators", i), variables)
    about <- data.frame(factor = rep(factor, length(issueModerators)), moderator = issueModerators)
    if (parameter == "mean") {
      reported[["means"]] <- rbind(reported[["means"]], about)
      if (status == "not_identified") {
        text <- gettextf("Model %1$s is not identified: the mean of factor '%2$s' and the intercepts or thresholds of all its indicators depend on the moderators (%3$s), and a shift of the mean is offset exactly by shifts of the intercepts or thresholds. Keep at least one anchor indicator (leave its intercepts unchecked) or uncheck the factor mean.",
                         label, title, terms)
        onFactor <- spec[["factors"]][[match(factor, spec[["factorNames"]])]][["indicators"]]
        if (any(onFactor %in% m[["loadings"]]))
          text <- paste(text, gettext("Moderating the loadings does not help here, because their products with these moderators are absorbed by the intercepts or thresholds."))
        errors <- c(errors, text)
      } else {
        warnings <- c(warnings, gettextf("Model %1$s: the mean of factor '%2$s' and the intercepts or thresholds of all its indicators depend on the moderators (%3$s). The mean is identified only through the moderated loadings (only if those effects are not zero). Consider keeping an anchor indicator.",
                                         label, title, terms))
      }
    } else {
      reported[["variances"]] <- rbind(reported[["variances"]], about)
      if (status == "not_identified")
        errors <- c(errors, gettextf("Model %1$s is not identified: the variance of factor '%2$s' and the loadings of all its indicators depend on the binary moderator (%3$s), and a larger factor variance is offset exactly by smaller loadings. Keep at least one anchor indicator (leave its loadings unchecked) or uncheck the factor variance.",
                                     label, title, terms))
      else
        warnings <- c(warnings, gettextf("Model %1$s: the variance of factor '%2$s' and the loadings of all its indicators depend on the moderators (%3$s). The variance is identified only through the functional form of the moderation (if at all). Consider keeping an anchor indicator.",
                                         label, title, terms))
    }
  }
  return(list(errors = unique(errors), warnings = unique(warnings), reported = reported))
}

# The single-variable terms of one MoFIA issue row. NA (any) if its columns cannot be read.
# An interaction-only report does not cover the single-variable terms of its constituents.
.mnlfaIssueModerators <- function(terms, variables) {
  columns <- if (!is.null(variables) && !is.na(terms)) .mnlfaSplitColumns(terms, names(variables))
  if (is.null(columns))
    return(NA_character_)
  return(unique(as.character(unlist(Filter(function(v) length(v) == 1, variables[columns]), use.names = FALSE))))
}

# The moderator terms of one MoFIA issue row for display. MoFIA lists its model-matrix columns (comma separated);
# when the list consists exactly of the model's columns (`names(labels)`), their display labels are shown.
# Otherwise MoFIA's text with the encoded variable names replaced by their display names (longest first). Display
# only; the classification never depends on it.
.mnlfaIssueTerms <- function(terms, decoded, labels = NULL) {
  if (is.na(terms) || !nzchar(terms))
    return(gettext("moderator terms not reported"))
  columns <- if (!is.null(labels)) .mnlfaSplitColumns(terms, names(labels))
  if (!is.null(columns))
    return(paste(labels[columns], collapse = ", "))
  for (encoded in names(decoded)[order(-nchar(names(decoded)))])
    terms <- gsub(encoded, decoded[[encoded]], terms, fixed = TRUE)
  return(terms)
}

# Distinct-anchor check: can every factor whose mean (variance) is moderated have
# its own anchor indicator with unmoderated intercept (loading)? The deficient set is split into its
# connected groups (factors linked through shared eligible anchors); each group is judged on its own,
# so a moderated loading on an unrelated factor cannot soften the verdict for another group.
# Factors already reported by a per-factor rule for the same parameter (and moderator) are reported only there.
# With moderators excluded for an anchor or factor parameter, every moderator is checked on its own.
# A square or cube has the same eligible anchors as its main effect; an interaction needs both constituents,
# so it can have more eligible anchors and fewer affected factors than either constituent.
.mnlfaDistinctAnchorMessages <- function(spec, model, reported) {
  m        <- spec[["models"]][[model]]
  label    <- m[["label"]]
  errors   <- character(0)
  warnings <- character(0)
  indicatorsOf <- stats::setNames(lapply(spec[["factors"]], `[[`, "indicators"), spec[["factorNames"]])

  anchorParameters <- c("loadings", "intercepts", "means", "variances")
  moderators <- if (any(lengths(m[["excluded"]][anchorParameters]) > 0)) spec[["moderatorVariables"]] else NA_character_
  moderated <- function(parameter, v) {
    Filter(function(row) !v %in% m[["excluded"]][[parameter]][[row]], m[[parameter]])
  }
  alreadyReported <- function(x, v) x[["factor"]][is.na(v) | is.na(x[["moderator"]]) | x[["moderator"]] == v]
  found      <- list()                                # per message and severity: the moderators
  for (v in moderators) {
    checks <- list(
      list(factors = moderated("means", v),     free = setdiff(spec[["indicators"]], moderated("intercepts", v)),
           reported = alreadyReported(reported[["means"]], v),     what = gettext("means"),     anchorPar = gettext("intercepts"),
           isMeans = TRUE),
      list(factors = moderated("variances", v), free = setdiff(spec[["indicators"]], moderated("loadings", v)),
           reported = alreadyReported(reported[["variances"]], v), what = gettext("variances"), anchorPar = gettext("loadings"),
           isMeans = FALSE))

    for (check in checks) {
      if (length(check[["factors"]]) == 0)
        next
      eligible <- stats::setNames(lapply(check[["factors"]], function(f) intersect(indicatorsOf[[f]], check[["free"]])),
                                  check[["factors"]])
      owner   <- .mnlfaMaxMatching(eligible)
      deficit <- .mnlfaDeficientSet(eligible, owner)
      for (group in .mnlfaAnchorGroups(deficit, eligible)) {
        report <- spec[["factorNames"]][spec[["factorNames"]] %in% setdiff(group, check[["reported"]])]
        if (length(report) == 0)
          next
        sharedAnchors <- spec[["indicators"]][spec[["indicators"]] %in% unlist(eligible[group], use.names = FALSE)]
        # A loading can distinguish a mean through products with its moderator terms.
        loadingMod    <- any(unique(unlist(indicatorsOf[group], use.names = FALSE)) %in% m[["loadings"]])
        reportTitles  <- spec[["factorTitles"]][match(report, spec[["factorNames"]])]
        isError <- check[["isMeans"]] && !loadingMod
        factorList <- paste(sprintf("'%s'", reportTitles), collapse = ", ")
        anchorList <- paste(spec[["decoded"]][sharedAnchors], collapse = ", ")
        text    <- if (isError)
          gettextf("Model %1$s: the factors %2$s share their anchor indicators (%3$s), so their %4$s cannot all be separated. Give one of these factors an additional anchor (leave the %5$s of another of its indicators unchecked) or uncheck the %4$s of one of them.",
                   label, factorList, anchorList, check[["what"]], check[["anchorPar"]])
        else
          gettextf("Model %1$s: the factors %2$s share their anchor indicators (%3$s), so their %4$s can be hard or impossible to separate. Consider giving one of these factors an additional anchor (leave the %5$s of another of its indicators unchecked) or unchecking the %4$s of one of them.",
                   label, factorList, anchorList, check[["what"]], check[["anchorPar"]])
        known   <- match(TRUE, vapply(found, function(x) x[["text"]] == text && x[["isError"]] == isError, TRUE))
        if (is.na(known))
          known <- length(found) + 1
        found[[known]] <- list(text = text, isError = isError,
                               moderators = c(if (known <= length(found)) found[[known]][["moderators"]], v))
      }
    }
  }
  for (x in found) {
    message <- if (setequal(x[["moderators"]], moderators)) x[["text"]] else
      paste(x[["text"]], gettextf("This concerns the moderators: %s.",
                                  paste(spec[["decoded"]][x[["moderators"]]], collapse = ", ")))
    if (x[["isError"]])
      errors <- c(errors, message)
    else
      warnings <- c(warnings, message)
  }
  return(list(errors = errors, warnings = warnings))
}

# Connected groups of the deficient set: factors are linked when they share an eligible indicator.
# Each group contains an unmatched factor, so each group is deficient on its own.
.mnlfaAnchorGroups <- function(deficit, eligible) {
  groups <- list()
  remaining <- deficit
  while (length(remaining) > 0) {
    group <- remaining[1]
    repeat {
      anchors <- unique(unlist(eligible[group], use.names = FALSE))
      linked  <- remaining[vapply(remaining, function(f) any(eligible[[f]] %in% anchors), TRUE)]
      added   <- setdiff(linked, group)
      if (length(added) == 0) break
      group <- c(group, added)
    }
    groups[[length(groups) + 1]] <- group
    remaining <- setdiff(remaining, group)
  }
  return(groups)
}

# Maximum bipartite matching of factors to indicators (augmenting paths).
.mnlfaMaxMatching <- function(eligible) {     # named list: factor -> eligible indicator names
  owner <- character(0)                       # names: indicators; values: matched factor
  augment <- function(f, seen) {
    for (j in eligible[[f]]) {
      if (j %in% seen$v) next
      seen$v <- c(seen$v, j)
      if (!(j %in% names(owner)) || augment(owner[[j]], seen)) {
        owner[[j]] <<- f
        return(TRUE)
      }
    }
    FALSE
  }
  for (f in names(eligible)) {
    seen <- new.env()
    seen$v <- character(0)
    augment(f, seen)
  }
  owner
}

# The deficient set: unmatched factors and, repeatedly, the owners of indicators they could use.
.mnlfaDeficientSet <- function(eligible, owner) {
  S <- setdiff(names(eligible), unname(owner))
  repeat {
    nb  <- unique(unlist(eligible[S], use.names = FALSE))
    add <- setdiff(unname(owner[intersect(nb, names(owner))]), S)
    if (!length(add)) break
    S <- c(S, add)
  }
  S
}
