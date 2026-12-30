test_that("Global Invariance Fit shows models in rows unless transposed", {
  default <- formals(jaspSem::ModeratedNonLinearFactorAnalysis)[["fitTableTransposed"]]
  expect_false(default)
  expect_true("fitTableTransposed" %in% jaspSem:::.mnlfaFitTableDeps())

  table <- new.env(parent = emptyenv())
  table$addColumnInfo <- function(name, title, type) {
    table$titles[[name]] <- title
  }
  jaspSem:::.mnlfaFitTableTranspose(table, list(fitTableTransposed = default))
  jaspSem:::.mnlfaFitTableColumns(table, showComparisons = FALSE)
  expect_false(table$transpose)
  expect_identical(table$titles[["model"]], gettext("Model"))

  jaspSem:::.mnlfaFitTableTranspose(table, list(fitTableTransposed = TRUE))
  jaspSem:::.mnlfaFitTableColumns(table, showComparisons = TRUE)
  expect_true(table$transpose)
  expect_identical(table$titles[["model"]], "")
})

test_that("Scalar and Strict ignore spacing differences only for indicators without threshold gaps", {
  data <- utils::read.csv(testthat::test_path("mnlfa", "ordinal.csv"))
  data$o5 <- ifelse(data$o5 > 2, 2L, 1L)
  items <- c("o1", "o2", "o4", "o5")
  prepared <- list(data = data, formula = ~ Age)
  spec <- list(indicators = items, continuous = character(0), categorical = items, thresholdSpacing = "linear",
               factors = list(list(indicators = items)), factorNames = "Factor1")
  keys <- c("invarianceTestScalar", "invarianceTestStrict")
  spec$models <- stats::setNames(lapply(keys, jaspSem:::.mnlfaEmptyModelSpec), keys)

  hasNote <- function(item) {
    spec$models$invarianceTestScalar$thresholdSpacing <- item
    models <- lapply(stats::setNames(keys, keys), function(key) {
      args <- jaspSem:::.mnlfaModelArgs(spec, prepared, key)
      list(mofiaModel = do.call(MoFIA::mofia_model, args))
    })
    notes <- jaspSem:::.mnlfaFitTableNotes(spec, prepared, models, FALSE, FALSE, "standard")
    any(grepl("scalar and strict models are identical", notes, fixed = TRUE))
  }
  expect_true(hasNote("o5"))
  expect_false(hasNote("o2"))
})

test_that("Retiring the group column preserves factor scores and columns owned by others", {
  expect_false("addGroupVariableToData" %in% names(formals(jaspSem::ModeratedNonLinearFactorAnalysis)))
  results <- new.env(parent = emptyenv())
  results$createdGroupNames <- list(object = c("oldGroup", "userColumn", "score"))
  results$mofiaScoreColumnNames <- list(object = "score")
  columns <- results$createdGroupNames$object
  testthat::local_mocked_bindings(
    columnExists = function(name) name %in% columns,
    columnIsMine = function(name) name != "userColumn",
    columnDelete = function(name) columns <<- setdiff(columns, name),
    .package = "jaspBase"
  )

  jaspSem:::.mnlfaRemoveLegacyGroupColumn(results)
  expect_identical(columns, c("userColumn", "score"))
  expect_null(results$createdGroupNames)
})
