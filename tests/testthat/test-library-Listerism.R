context("Library: Listerism")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in inst/examples/.

test_that("ContingencyTablesBayesian results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- jaspTools::examplePath("Listerism.jasp", source = "library")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspFrequencies::ContingencyTablesBayesian(
          data = NULL,
          version = "0.96.5",
          formula = Method ~ Outcome,
          alternative = "greater",
          columnOrder = "descending",
          counts = ~ Count,
          posteriorOddsRatioPlot = TRUE))

  snapshotTableNode <- results[["results"]][["container_Method_Outcome"]][["collection"]][["container_Method_Outcome_contTabBasBF"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "method-outcome-cont-tab-bas-bf")

  snapshotTableNode <- results[["results"]][["container_Method_Outcome"]][["collection"]][["container_Method_Outcome_crossTabMain"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "method-outcome-cross-tab-main")

  plotName <- results[["results"]][["oddsRatioPlots"]][["collection"]][["oddsRatioPlots_container_Method_Outcome"]][["collection"]][["oddsRatioPlots_container_Method_Outcome_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_method-outcome")

})

