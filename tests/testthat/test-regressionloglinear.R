context("Log-Linear Regression")

test_that("Main table results match", {
  options <- jaspTools::analysisOptions("RegressionLogLinear")
  options$count <- "facFifty"
  options$factors <- c("contBinom", "facGender")
  options$count.types <- "scale"
  options$factors.types <- c("nominal", "nominal")
  options$modelTerms <- list(
    list(components="contBinom"),
    list(components="facGender"),
    list(components=c("contBinom", "facGender"))
  )
  results <- jaspTools::runAnalysis("RegressionLogLinear", "test.csv", options)
  table <- results[["results"]][["AnovaTable"]]
  jaspTools::expect_snapshot_table(table, "log-linear-regression")
})

test_that("Coefficients table matches", {
  options <- jaspTools::analysisOptions("RegressionLogLinear")
  options$count <- "facFifty"
  options$factors <- c("contBinom", "facFive")
  options$count.types <- "scale"
  options$factors.types <- c("nominal", "nominal")
  options$modelTerms <- list(
    list(components="contBinom"),
    list(components="facFive"),
    list(components=c("contBinom", "facFive"))
  )
  options$regressionCoefficientsEstimates <- TRUE
  options$regressionCoefficientsCi <- TRUE
  options$regressionCoefficientsCiLevel <- 0.95
  results <- jaspTools::runAnalysis("RegressionLogLinear", "test.csv", options)
  table <- results[["results"]][["CoefficientsTable"]]
  jaspTools::expect_snapshot_table(table, "coefficients")
})

test_that("Analysis handles errors - infinity", {
  options <- jaspTools::analysisOptions("RegressionLogLinear")
  options$factors <- "facGender"
  options$factors.types <- "nominal"
  options$count <- "debInf"
  options$count.types <- "scale"
  results <- jaspTools::runAnalysis("RegressionLogLinear", "test.csv", options)
  status <- results[["status"]]
  expect_identical(status, "validationError")
})

test_that("Analysis handles errors - missing values (factors)", {
  options <- jaspTools::analysisOptions("RegressionLogLinear")
  options$factors <- "debBinMiss20"
  options$factors.types <- "nominal"
  options$modelTerms <- list(
    list(components="debBinMiss20")
  )
  results <- jaspTools::runAnalysis("RegressionLogLinear", "test.csv", options)
  status <- results[["status"]]
  expect_identical(status, "validationError")
})

test_that("Analysis handles errors - missing values (counts)", {
  options <- jaspTools::analysisOptions("RegressionLogLinear")
  options$factors <- "contBinom"
  options$factors.types <- "nominal"
  options$count <- "debMiss30"
  options$count.types <- "scale"
  results <- jaspTools::runAnalysis("RegressionLogLinear", "test.csv", options)
  status <- results[["status"]]
  expect_identical(status, "validationError")
})

test_that("Analysis handles errors - negatives", {
  options <- jaspTools::analysisOptions("RegressionLogLinear")
  options$factors <- "facGender"
  options$factors.types <- "nominal"
  options$count <- "contNormal"
  options$count.types <- "scale"
  results <- jaspTools::runAnalysis("RegressionLogLinear", "test.csv", options)
  status <- results[["status"]]
  expect_identical(status, "validationError")
})
