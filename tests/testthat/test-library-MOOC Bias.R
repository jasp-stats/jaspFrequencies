context("Library: MOOC Bias")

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
  jaspFile <- libraryExamplePath("MOOC Bias.jasp")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspFrequencies::ContingencyTables(
          data = NULL,
          version = "0.96.5",
          formula = Group ~ Answer,
          columnOrder = "descending",
          counts = ~ Count,
          percentagesRow = TRUE))

  snapshotTableNode <- results[["results"]][["container_Group_Answer"]][["collection"]][["container_Group_Answer_crossTabChisq"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "group-answer-cross-tab-chisq")

  snapshotTableNode <- results[["results"]][["container_Group_Answer"]][["collection"]][["container_Group_Answer_crossTabMain"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "group-answer-cross-tab-main")

})

