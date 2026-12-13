context("Library: Dancing Cats")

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
  jaspFile <- libraryExamplePath("Dancing Cats.jasp")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspFrequencies::ContingencyTables(
          data = NULL,
          version = "0.96.5",
          formula = Training ~ Dance,
          chiSquaredContinuityCorrection = TRUE,
          counts = ~ Counts,
          countsExpected = TRUE,
          likelihoodRatio = TRUE,
          percentagesColumn = TRUE,
          percentagesRow = TRUE,
          percentagesTotal = TRUE))

  snapshotTableNode <- results[["results"]][["container_Training_Dance"]][["collection"]][["container_Training_Dance_crossTabChisq"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "training-dance-cross-tab-chisq")

  snapshotTableNode <- results[["results"]][["container_Training_Dance"]][["collection"]][["container_Training_Dance_crossTabMain"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "training-dance-cross-tab-main")

})

