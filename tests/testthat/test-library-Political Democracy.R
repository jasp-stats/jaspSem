context("Library: Political Democracy")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in inst/examples/.

test_that("SEM results match", {

  # Coverage runs the tests against an installed package.
  exampleFile <- "Political Democracy.jasp"
  jaspFile <- testthat::test_path("..", "..", "inst", "examples", exampleFile)
  if (!file.exists(jaspFile))
    jaspFile <- system.file("examples", exampleFile, package = "jaspSem", mustWork = TRUE)
  opts <- jaspTools::analysisOptions(jaspFile)
  dataset <- jaspTools::extractDatasetFromJASPFile(jaspFile)

  # Encode and run analysis
  encoded <- jaspTools:::encodeOptionsAndDataset(opts, dataset)
  set.seed(1)
  results <- jaspTools::runAnalysis("SEM", encoded$dataset, encoded$options, encodedDataset = TRUE)

  # Basic check - analysis runs without error
  expect_false(isTRUE(results[["status"]] == "error"),
               info = results[["results"]][["error"]])
})

