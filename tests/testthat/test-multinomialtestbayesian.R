context("Multinomial Test Bayesian")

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
  results <- jaspTools::runAnalysis("MultinomialTestBayesian", jaspTools::examplePath("Memory of Life Stresses.csv", source = "library"), options)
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
  results <- jaspTools::runAnalysis("MultinomialTestBayesian", jaspTools::examplePath("Memory of Life Stresses.csv", source = "library"), options)
  table <- results[["results"]][["multinomialDescriptivesTable"]][["data"]]
  jaspTools::expect_equal_tables(table[1:4], list(17, 1, 15, 5, 2, 11, 7, 3, 14, 15, 4, 17))
})

test_that(".multBayesBfEquality handles zero counts and zero expected probabilities per cell", {
  bfEquality <- jaspFrequencies:::.multBayesBfEquality

  # (theta == 0, count == 0) should only omit that cell's 0 * log(0) term
  expectedLogBf <- (lgamma(1) + lgamma(11) + lgamma(1) - lgamma(13)) -
    (3 * lgamma(1) - lgamma(3)) - 10 * log(0.5)
  resZeroZero <- bfEquality(alphas = c(1, 1, 1), counts = c(0, 10, 0), thetas = c(0, 0.5, 0.5))
  expect_equal(resZeroZero$BF$LogBF10, expectedLogBf)
  expect_equal(resZeroZero$BF$BF10, 512 / 33)
  expect_equal(resZeroZero$BF$BF01, 33 / 512)

  # table-class counts behave identically
  resTable <- bfEquality(alphas = c(1, 1, 1), counts = as.table(c(A = 0L, B = 10L, C = 0L)), thetas = c(0, 0.5, 0.5))
  expect_equal(resTable$BF$BF10, 512 / 33)

  # (theta == 0, count > 0) gives BF10 = Inf even when another cell is (0, 0)
  resImpossibleWithZero <- bfEquality(alphas = c(1, 1, 1), counts = c(0, 1, 9), thetas = c(0, 0, 1))
  expect_equal(resImpossibleWithZero$BF$LogBF10, "\u221e")
  expect_equal(resImpossibleWithZero$BF$BF10, "\u221e")
  expect_equal(resImpossibleWithZero$BF$BF01, 0)

  # (theta == 0, count > 0) without any (0, 0) cell also gives BF10 = Inf
  resImpossible <- bfEquality(alphas = c(1, 1, 1), counts = c(1, 5, 4), thetas = c(0, 0.5, 0.5))
  expect_equal(resImpossible$BF$LogBF10, "\u221e")
  expect_equal(resImpossible$BF$BF10, "\u221e")
  expect_equal(resImpossible$BF$BF01, 0)

  # (theta > 0, count == 0) contributes 0
  expectedLogBfPos <- (lgamma(1) + lgamma(11) - lgamma(12)) -
    (2 * lgamma(1) - lgamma(2)) - 10 * log(0.5)
  resPosZero <- bfEquality(alphas = c(1, 1), counts = c(0, 10), thetas = c(0.5, 0.5))
  expect_equal(resPosZero$BF$LogBF10, expectedLogBfPos)
})

test_that("MultinomialTestBayesian computes exact BF10 when a cell has zero count and zero expected count", {
  df <- data.frame(f = factor(c("A", "B", "C")), count = c(0, 10, 0), exp = c(0, 1, 1))
  options <- jaspTools::analysisOptions("MultinomialTestBayesian")
  options$factor <- "f"
  options$factor.types <- "nominal"
  options$count <- "count"
  options$count.types <- "scale"
  options$expectedCount <- "exp"
  options$expectedCount.types <- "scale"
  options$priorCounts <- list(list(levels = c("A", "B", "C"), name = "Counts", values = c(1, 1, 1)))

  results <- jaspTools::runAnalysis("MultinomialTestBayesian", df, options)
  bf <- results[["results"]][["multinomialTable"]][["data"]][[1]][["BF"]]
  expect_equal(bf, 512 / 33)
})


