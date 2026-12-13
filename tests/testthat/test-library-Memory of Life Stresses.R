context("Library: Memory of Life Stresses")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in inst/examples/.

libraryExamplePath <- function(filename) {
  path <- testthat::test_path("..", "..", "inst", "examples", filename)
  if (file.exists(path))
    return(path)

  system.file("examples", filename, package = "jaspFrequencies", mustWork = TRUE)
}

test_that("MultinomialTest (analysis 1) results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- libraryExamplePath("Memory of Life Stresses.jasp")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspFrequencies::MultinomialTest(
          data = NULL,
          version = "0.96.5",
          count = ~ Stress.frequency,
          descriptivesPlot = TRUE,
          descriptivesTable = TRUE,
          descriptivesTableCi = TRUE,
          factor = ~ Month,
          plotHeight = 300,
          plotWidth = 450,
          testValues = "custom",
          testValuesCustom = list(list(levels = list("1", "2", "3", "4", "5", "6", "7", "8", "9", "10", "11", "12", "13", "14", "15", "16", "17", "18"), name = "H₀ (a)", values = list(1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1)), list(levels = list("1", "2", "3", "4", "5", "6", "7", "8", "9", "10", "11", "12", "13", "14", "15", "16", "17", "18"), name = "H₀ (b)", values = list(17, 5, 7, 15, 4, 10, 9, 2, 10, 15, 6, 5, 2, 15, 4, 2, 7, 12)))))

  snapshotTableNode <- results[["results"]][["chisqTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-1-chisq")

  plotName <- results[["results"]][["descriptivesPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_descriptives-plot")

  snapshotTableNode <- results[["results"]][["descriptivesTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-1-descriptives")

})

test_that("MultinomialTest (analysis 2) results match", {

  # Run the R syntax of analysis 2 of the JASP example file on the data of the file
  jaspFile <- libraryExamplePath("Memory of Life Stresses.jasp")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspFrequencies::MultinomialTest(
          data = NULL,
          version = "0.96.5",
          count = ~ Stress.frequency,
          expectedCount = ~ Expected.proportions,
          factor = ~ Month,
          plotHeight = 300,
          plotWidth = 450,
          testValuesCustom = list(list(levels = list("1", "2", "3", "4", "5", "6", "7", "8", "9", "10", "11", "12", "13", "14", "15", "16", "17", "18"), name = "H1", values = list(1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1)))))

  snapshotTableNode <- results[["results"]][["chisqTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-chisq")

})

