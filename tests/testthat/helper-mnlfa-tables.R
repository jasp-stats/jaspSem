# Optimizer and numerical-Hessian differences across CI platforms can move parameter cells by about 0.00021.
expect_mnlfa_parameter_table <- function(rows, reference) {
  actual <- jaspTools:::collapseTestTable(rows)
  testthat::expect_length(actual, length(reference))

  columns <- names(unlist(rows))
  for (i in which(columns %in% c("estimate", "se", "z", "p", "lower", "upper"))) {
    observed <- actual[[i]]
    expected <- reference[[i]]
    if (is.numeric(observed) && is.numeric(expected) && isTRUE(abs(observed - expected) <= 2.2e-4))
      actual[[i]] <- expected
  }
  testthat::expect_identical(actual, reference)
}
