context("Binomial Test Bayesian")

test_that("Main table results match", {
  options <- jaspTools::analysisOptions("BinomialTestBayesian")
  options$variables <- "contBinom"
  options$variables.types <- "nominal"
  options$bayesFactorType <- "BF01"
  options$alternative <- "twoSided"
  options$priorA <- 1
  options$priorB <- 2
  options$testValue <- 0.2
  results <- jaspTools::runAnalysis("BinomialTestBayesian", "test.csv", options)
  table <- results[["results"]][["binomTable"]]
  jaspTools::expect_snapshot_table(table, "binomial-test-bayesian")
})

test_that("Prior posterior plots match", {
  options <- jaspTools::analysisOptions("BinomialTestBayesian")
  options$priorA <- 1
  options$priorB <- 1
  options$testValue <- 0.5
  options$variables <- "contBinom"
  options$variables.types <- "nominal"
  options$priorPosteriorPlot <- TRUE
  options$priorPosteriorPlotAdditionalInfo <- TRUE
  results <- jaspTools::runAnalysis("BinomialTestBayesian", "test.csv", options)

  testPlot <- results[["state"]][["figures"]][[1]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "prior-posterior-1")

  testPlot <- results[["state"]][["figures"]][[2]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "prior-posterior-2")
})

test_that("Sequential analysis plots match - BF10", {
  options <- jaspTools::analysisOptions("BinomialTestBayesian")
  options$priorA <- 1
  options$priorB <- 1
  options$testValue <- 0.5
  options$variables <- "contBinom"
  options$variables.types <- "nominal"
  options$bfSequentialPlot <- TRUE
  results <- jaspTools::runAnalysis("BinomialTestBayesian", "test.csv", options)

  testPlot <- results[["state"]][["figures"]][[1]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "sequential-analysis-1")

  testPlot <- results[["state"]][["figures"]][[2]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "sequential-analysis-2")
})

test_that("Sequential analysis plots match - BF01", {
  options <- jaspTools::analysisOptions("BinomialTestBayesian")
  options$priorA <- 1
  options$priorB <- 1
  options$testValue <- 0.5
  options$variables <- "contBinom"
  options$variables.types <- "nominal"
  options$bfSequentialPlot <- TRUE
  options$bayesFactorType <- "BF01"
  results <- jaspTools::runAnalysis("BinomialTestBayesian", "test.csv", options)

  testPlot <- results[["state"]][["figures"]][[1]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "sequential-analysis-3")

  testPlot <- results[["state"]][["figures"]][[2]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "sequential-analysis-4")
})
