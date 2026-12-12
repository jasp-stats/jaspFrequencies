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

  table <- results[["results"]][["Container"]][["collection"]][["Container_MainTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(1, "RaceVictim + RaceDefendant + Death + RaceVictim<unicode><unicode><unicode>RaceDefendant + RaceVictim<unicode><unicode><unicode>Death",
     1, 0.500625, 1.34621848739496, "RaceVictim + RaceDefendant + Death + RaceVictim<unicode><unicode><unicode>RaceDefendant + RaceVictim<unicode><unicode><unicode>Death + RaceDefendant<unicode><unicode><unicode>Death",
     2, 0.371875, 3.98507462686567, "RaceVictim + RaceDefendant + Death + RaceVictim<unicode><unicode><unicode>RaceDefendant + RaceVictim<unicode><unicode><unicode>Death + RaceDefendant<unicode><unicode><unicode>Death + RaceVictim<unicode><unicode><unicode>RaceDefendant<unicode><unicode><unicode>Death",
     3, 0.125625, 267, "RaceVictim + RaceDefendant + Death + RaceVictim<unicode><unicode><unicode>RaceDefendant",
     4, 0.001875))

})

