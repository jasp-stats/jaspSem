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
