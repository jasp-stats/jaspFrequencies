context("Binomial Test -- Verification project")

# https://jasp-stats.github.io/jasp-verification-project/frequencies.html#binomial-test
test_that("Main table results match R, SPSS, SAS and MiniTab", {
  options <- jaspTools::analysisOptions("BinomialTest")
  options$variables <- "Guesses"
  options$variables.types <- "nominal"
  options$testValue <- 0.25

  results <- jaspTools::runAnalysis("BinomialTest", "BinomialTest.csv", options)
  resultTable <- results[["results"]][["binomialTable"]]

  jaspTools::expect_snapshot_table(resultTable, "binomial-test")
})
