# Allow for optimizer and numerical-Hessian differences when comparing fitted statistics.
expect_mnlfa_parameter_table <- function(rows, reference, tolerance = 2.2e-4) {
  actual <- jaspTools:::collapseTestTable(rows)
  testthat::expect_length(actual, length(reference))

  columns <- names(unlist(rows))
  for (i in which(columns %in% c("estimate", "se", "z", "p", "lower", "upper"))) {
    observed <- actual[[i]]
    expected <- reference[[i]]
    if (is.numeric(observed) && is.numeric(expected) && isTRUE(abs(observed - expected) <= tolerance))
      actual[[i]] <- expected
  }
  testthat::expect_identical(actual, reference)
}
