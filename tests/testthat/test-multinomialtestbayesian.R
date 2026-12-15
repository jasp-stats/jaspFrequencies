context("Multinomial Test Bayesian")

memoryOfLifeStressesPath <- function() {
  filename <- "Memory of Life Stresses.csv"
  path <- testthat::test_path("..", "..", "inst", "examples", filename)
  if (file.exists(path))
    return(path)

  system.file("examples", filename, package = "jaspFrequencies", mustWork = TRUE)
}

test_that("Main table results match", {
  options <- jaspTools::analysisOptions("MultinomialTestBayesian")
  options$factor          <- "contBinom"
  options$factor.types     <- "nominal"
  options$bayesFactorType <- "BF10"
  options$testValues      <- "equal"
  options$priorCounts <- list(list(levels = paste0('level', 1:2),
                                   name   = c('Counts'),
                                   values = rep(1, 2)))
  results <- jaspTools::runAnalysis("MultinomialTestBayesian", "test.csv", options)
  snapshotTableNode <- results[["results"]][["multinomialTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "multinomial-test-bayesian")
})

test_that("Descriptives table results match", {
  options <- jaspTools::analysisOptions("MultinomialTestBayesian")
  options$factor <- "debString"
  options$factor.types <- "nominal"
  options$descriptivesType <- "proportions"
  options$descriptivesTable <- TRUE
  options$descriptivesTableCi <- TRUE
  options$descriptivesTableCiLevel <- 0.10
  options$priorCounts <- list(list(levels =letters,
                                   name   = c('Counts'),
                                   values = rep(1, length(letters))))
  results <- jaspTools::runAnalysis("MultinomialTestBayesian", "test.csv", options)
  table <- results[["results"]][["multinomialDescriptivesTable"]][["data"]]
  jaspTools::expect_equal_tables(table[[1]],
                      list(0.0384615384615385, "a", 0.0439729779027027, 0.05, 0.0594407448532589)
  )
})

test_that("Descriptives plots match", {
  options <- jaspTools::analysisOptions("MultinomialTestBayesian")
  options$factor <- "contBinom"
  options$factor.types <- "nominal"
  options$descriptivesType <- "proportions"
  options$descriptivesTableCi <- TRUE
  options$descriptivesPlot <- TRUE
  options$priorCounts <- list(list(levels = c("0", "1"),
                                   name   = c('Counts'),
                                   values = rep(1, 2)))
  results <- jaspTools::runAnalysis("MultinomialTestBayesian", "test.csv", options)
  testPlot <- results[["state"]][["figures"]][[1]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "multinomialBayesianDescriptivesPlot")
})

test_that("Bayesian Multinomial Test table results match in short data format", {
  options <- jaspTools::analysisOptions("MultinomialTestBayesian")
  options$factor <- "Month"
  options$factor.types <- "nominal"
  options$count  <- "Stress.frequency"
  options$count.types <- "scale"
  options$testValuesCustom <- list(list(levels = c("1", "2", "3", "4", "5", "6", "7", "8",
                                              "9", "10", "11", "12", "13", "14", "15", "16", "17", "18"), name = "H₀ (a)",
                                   values = c(1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,
                                              1, 1)))
  options$priorCounts <- list(list(levels = c("1", "2", "3", "4", "5", "6", "7", "8",
                                              "9", "10", "11", "12", "13", "14", "15", "16", "17", "18"), name = "Counts",
                                   values = c(1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,
                                              1, 1)))
  set.seed(1)
  results <- jaspTools::runAnalysis("MultinomialTestBayesian", memoryOfLifeStressesPath(), options)
  table <- results[["results"]][["multinomialTable"]]
  jaspTools::expect_snapshot_table(table, "bayesian-multinomial-test-table-results-match-in-short-data-format")
})

test_that("Descriptives table correctly shows reordered factor levels", {
  options <- jaspTools::analysisOptions("MultinomialTestBayesian")
  options$factor <- "Month"
  options$factor.types <- "nominal"
  options$count  <- "Stress.frequency"
  options$count.types <- "scale"
  options$expectedCount <- "Expected.counts"
  options$expectedCount.types <- "scale"
  options$descriptivesTable <- TRUE
  options$testValuesCustom <- list(list(levels = c("3", "1", "2", "4", "5", "6", "7", "8",
                                              "9", "10", "11", "12", "13", "14", "15", "16", "17", "18"), name = "H₀ (a)",
                                   values = c(1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,
                                              1, 1)))
  options$priorCounts <- list(list(levels = c("3", "1", "2", "4", "5", "6", "7", "8",
                                              "9", "10", "11", "12", "13", "14", "15", "16", "17", "18"), name = "Counts",
                                   values = c(1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,
                                              1, 1)))
  results <- jaspTools::runAnalysis("MultinomialTestBayesian", memoryOfLifeStressesPath(), options)
  table <- results[["results"]][["multinomialDescriptivesTable"]][["data"]]
  jaspTools::expect_equal_tables(table[1:4], list(17, 1, 15, 5, 2, 11, 7, 3, 14, 15, 4, 17))
})


