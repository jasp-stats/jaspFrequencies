context("Library: Dancing Cats and Dogs")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in inst/examples/.

libraryExamplePath <- function(filename) {
  path <- testthat::test_path("..", "..", "inst", "examples", filename)
  if (file.exists(path))
    return(path)

  system.file("examples", filename, package = "jaspFrequencies", mustWork = TRUE)
}

test_that("RegressionLogLinear (analysis 2) results match", {

  # Run the R syntax of analysis 2 of the JASP example file on the data of the file
  jaspFile <- libraryExamplePath("Dancing Cats and Dogs.jasp")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspFrequencies::RegressionLogLinear(
          data = NULL,
          version = "0.96.5",
          formula =  ~ Animal * Training * Dance,
          regressionCoefficientsEstimates = TRUE))

  snapshotTableNode <- results[["results"]][["AnovaTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-anova")

  snapshotTableNode <- results[["results"]][["CoefficientsTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-coefficients")

})

test_that("ContingencyTables (analysis 3) results match", {

  # Run the R syntax of analysis 3 of the JASP example file on the data of the file
  jaspFile <- libraryExamplePath("Dancing Cats and Dogs.jasp")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspFrequencies::ContingencyTables(
          data = NULL,
          version = "0.96.5",
          formula = Training ~ Dance,
          countsExpected = TRUE,
          layers = list(list(name = "Layer 1", variables = "Animal")),
          oddsRatio = TRUE,
          rowOrder = "descending"))

  snapshotTableNode <- results[["results"]][["container_Training_Dance"]][["collection"]][["container_Training_Dance_crossTabChisq"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-3-training-dance-cross-tab-chisq")

  snapshotTableNode <- results[["results"]][["container_Training_Dance"]][["collection"]][["container_Training_Dance_crossTabLogOdds"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-3-training-dance-cross-tab-log-odds")

  snapshotTableNode <- results[["results"]][["container_Training_Dance"]][["collection"]][["container_Training_Dance_crossTabMain"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-3-training-dance-cross-tab-main")

})

