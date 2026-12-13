context("Library: Health Habits")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in inst/examples/.

libraryExamplePath <- function(filename) {
  path <- testthat::test_path("..", "..", "inst", "examples", filename)
  if (file.exists(path))
    return(path)

  system.file("examples", filename, package = "jaspFrequencies", mustWork = TRUE)
}

test_that("ContingencyTables results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- libraryExamplePath("Health Habits.jasp")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspFrequencies::ContingencyTables(
          data = NULL,
          version = "0.96.5",
          formula = `Fruit Consumption` ~ `Physical Activity`,
          countsExpected = TRUE,
          gamma = TRUE,
          kendallsTauB = TRUE,
          percentagesColumn = TRUE,
          vovkSellke = TRUE))

  snapshotTableNode <- results[["results"]][["container_Fruit Consumption_Physical Activity"]][["collection"]][["container_Fruit Consumption_Physical Activity_crossTabChisq"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "fruit-consumption-physical-activity-cross-tab-chisq")

  snapshotTableNode <- results[["results"]][["container_Fruit Consumption_Physical Activity"]][["collection"]][["container_Fruit Consumption_Physical Activity_crossTabGamma"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "fruit-consumption-physical-activity-cross-tab-gamma")

  snapshotTableNode <- results[["results"]][["container_Fruit Consumption_Physical Activity"]][["collection"]][["container_Fruit Consumption_Physical Activity_crossTabKendallTau"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "fruit-consumption-physical-activity-cross-tab-kendall-tau")

  snapshotTableNode <- results[["results"]][["container_Fruit Consumption_Physical Activity"]][["collection"]][["container_Fruit Consumption_Physical Activity_crossTabMain"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "fruit-consumption-physical-activity-cross-tab-main")

})

