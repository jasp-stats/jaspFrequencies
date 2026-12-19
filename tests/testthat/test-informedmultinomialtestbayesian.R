context("Informed Multinomial Test Bayesian")

test_that(".selectAvailableBfComparison handles lowercase and capitalized model names", {
  selectBfComparison <- jaspFrequencies:::.selectAvailableBfComparison
  models <- c("Null", "Encompassing", "Model 1")

  expect_equal(selectBfComparison(list(bfComparison = "encompassing", bfVsHypothesis = "Model 1"), models), "Encompassing")
  expect_equal(selectBfComparison(list(bfComparison = "Encompassing", bfVsHypothesis = "Model 1"), models), "Encompassing")
  expect_equal(selectBfComparison(list(bfComparison = "null", bfVsHypothesis = "Model 1"), models), "Null")
  expect_equal(selectBfComparison(list(bfComparison = "Null", bfVsHypothesis = "Model 1"), models), "Null")
  expect_equal(selectBfComparison(list(bfComparison = "vs", bfVsHypothesis = "Model 1"), models), "Model 1")

  # falls back when the requested model is omitted
  expect_equal(selectBfComparison(list(bfComparison = "encompassing", bfVsHypothesis = "Model 1"), c("Null", "Model 1")), "Model 1")
  expect_equal(selectBfComparison(list(bfComparison = "encompassing", bfVsHypothesis = "Model 2"), c("Null", "Model 1")), "Null")
})

test_that("InformedMultinomialTestBayesian compares to Encompassing when bfComparison is lowercase", {
  df <- data.frame(f = factor(c("a", "a", "a", "b", "b", "c")))
  options <- jaspTools::analysisOptions("InformedMultinomialTestBayesian")
  options$factor <- "f"
  options$factor.types <- "nominal"
  options$bfComparison <- "encompassing"
  options$bfVsHypothesis <- "Model 1"
  options$models <- list(list(modelName = "Model 1", syntax = "a > b > c"))
  options$priorCounts <- list(list(levels = list("a", "b", "c"), name = "data 1", values = list(1, 1, 1)))
  options$priorModelProbability <- list(list(levels = list("Null", "Encompassing", "Model 1"), name = "data 1", values = list(1, 1, 1)))
  options$seed <- 1

  results <- jaspTools::runAnalysis("InformedMultinomialTestBayesian", df, options)
  summaryTable <- results[["results"]][["summaryTable"]]
  tableData <- summaryTable[["data"]]

  encRow <- Filter(function(r) identical(r[["model"]], "Encompassing"), tableData)[[1]]
  expect_equal(encRow[["bf"]], 1)
  expect_match(summaryTable[["footnotes"]][[1]][["text"]], "Encompassing", fixed = TRUE)
})
