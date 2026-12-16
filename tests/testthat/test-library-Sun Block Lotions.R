context("Library: Sun Block Lotions")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in inst/examples/.

test_that("BinomialTest results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- jaspTools::examplePath("Sun Block Lotions.jasp", source = "library")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspFrequencies::BinomialTest(
          data = NULL,
          version = "0.96.5",
          formula =  ~ Product,
          ci = TRUE,
          descriptivesPlot = TRUE))

  snapshotTableNode <- results[["results"]][["binomialTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "binomial")

  plotName <- results[["results"]][["containerPlots"]][["collection"]][["containerPlots_Product"]][["collection"]][["containerPlots_Product_Theirs"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_theirs")

  plotName <- results[["results"]][["containerPlots"]][["collection"]][["containerPlots_Product"]][["collection"]][["containerPlots_Product_Yours"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-2_yours")

})

