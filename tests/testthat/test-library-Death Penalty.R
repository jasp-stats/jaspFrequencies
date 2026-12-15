context("Library: Death Penalty")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in inst/examples/.

libraryExamplePath <- function(filename) {
  path <- testthat::test_path("..", "..", "inst", "examples", filename)
  if (file.exists(path))
    return(path)

  system.file("examples", filename, package = "jaspFrequencies", mustWork = TRUE)
}

test_that("RegressionLogLinearBayesian results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- libraryExamplePath("Death Penalty.jasp")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspFrequencies::RegressionLogLinearBayesian(
          data = NULL,
          version = "0.96.5",
          formula =  ~ RaceVictim * RaceDefendant * Death,
          bayesFactorType = "BF01",
          count = ~ Count,
          modelCutOffBestDisplayed = 10,
          modelCutOffPosteriorProbability = 0,
          regressionCoefficientsSubmodelNo = 3))

  snapshotTableNode <- results[["results"]][["Container"]][["collection"]][["Container_MainTable"]]
  # With seed 1, the 1,600 draws after burn-in visit the four models this many times.
  visitsAfterBurnin <- c(801L, 595L, 201L, 3L)
  posterior <- vapply(snapshotTableNode[["data"]], `[[`, numeric(1L), "pMdata")
  testthat::expect_equal(posterior, visitsAfterBurnin / 1600L)
  jaspTools::expect_snapshot_table(snapshotTableNode, "main")

})

