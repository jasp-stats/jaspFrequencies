context("Bayesian Log-Linear Regression")

initOpts <- function() {
  options <- jaspTools::analysisOptions("RegressionLogLinearBayesian")
  options$samplingMethod <- "manual"
  options$samplingMethodManualSamples <- 100
  # move factors before count for jaspTools preloadData type detection
  factorsVal <- options[["factors"]]
  options[["factors"]] <- NULL
  options <- c(list(factors = factorsVal), options)
  return(options)
}

test_that("Main table results match", {
  set.seed(0)
  options <- initOpts()
  options$count <- "facFifty"
  options$factors <- c("contBinom", "facGender")
  options$count.types <- "scale"
  options$factors.types <- c("nominal", "nominal")
  options$modelTerms <- list(
    list(components="contBinom"),
    list(components="facGender"),
    list(components=c("contBinom", "facGender"))
  )
  options$priorScale <- 1
  options$priorShape <- 0
  options$modelCutOffBestDisplayed <- 2
  options$modelCutOffPosteriorProbability <- 0.001
  results <- jaspTools::runAnalysis("RegressionLogLinearBayesian", "test.csv", options)
  table <- results[["results"]][["Container"]][["collection"]][["Container_MainTable"]][["data"]]
  # conting::bcct() and bcctu() with set.seed(0) give 2100 draws; after the burn-in of 420,
  # the main effects model has 1613 and the interaction model 67 of the 1680 draws
  jaspTools::expect_equal_tables(table,
    list(1, "contBinom + facGender", 1613 / 1680, 1, 2,
         "contBinom + facGender + contBinom<unicode><unicode><unicode>facGender",
         67 / 1680, 67 / 1613)
  )
})

test_that("General summary statistics table matches", {
  set.seed(0)
  options <- initOpts()
  options$factors <- c("contBinom", "facFive")
  options$factors.types <- c("nominal", "nominal")
  options$modelTerms <- list(
    list(components="contBinom"),
    list(components="facFive"),
    list(components=c("contBinom", "facFive"))
  )
  options$regressionCoefficientsEstimates <- TRUE
  options$regressionCoefficientsCi <- TRUE
  options$regressionCoefficientsCiLevel <- 0.90
  results <- jaspTools::runAnalysis("RegressionLogLinearBayesian", "test.csv", options)
  snapshotTableNode <- results[["results"]][["Container"]][["collection"]][["Container_SummaryTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "general-summary-statistics")
})

test_that("Submodel summary statistics table matches", {
  set.seed(0)
  options <- initOpts()
  options$factors <- c("contBinom", "facFive")
  options$factors.types <- c("nominal", "nominal")
  options$modelTerms <- list(
    list(components="contBinom"),
    list(components="facFive"),
    list(components=c("contBinom", "facFive"))
  )
  options$regressionCoefficientsSubmodel <- TRUE
  options$regressionCoefficientsSubmodelCi <- TRUE
  options$regressionCoefficientsSubmodelEstimates <- TRUE
  options$regressionCoefficientsSubmodelNo <- 2
  results <- jaspTools::runAnalysis("RegressionLogLinearBayesian", "test.csv", options)
  snapshotTableNode <- results[["results"]][["Container"]][["collection"]][["Container_SubSummaryTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "submodel-summary-statistics")
})

test_that("Analysis handles errors - Infinity", {
  set.seed(0)
  options <- initOpts()
  options$factors <- c("contBinom", "facFive")
  options$factors.types <- c("nominal", "nominal")
  options$count <- "debInf"
  options$count.types <- "scale"
  results <- jaspTools::runAnalysis("RegressionLogLinearBayesian", "test.csv", options)
  status <- results[["status"]]
  expect_identical(status, "validationError")
})

test_that("Analysis handles errors - Missing values (factor)", {
  set.seed(0)
  options <- initOpts()
  options$factors <- c("debBinMiss20", "contBinom")
  options$factors.types <- c("nominal", "nominal")
  options$modelTerms <- list(
    list(components="debBinMiss20")
  )
  results <- jaspTools::runAnalysis("RegressionLogLinearBayesian", "test.csv", options)
  status <- results[["status"]]
  expect_identical(status, "validationError")
})

test_that("Submodel visited only during the burn-in gives an error message", {
  options <- initOpts()
  options$count <- "facFifty"
  options$factors <- c("facGender", "facExperim")
  options$count.types <- "scale"
  options$factors.types <- c("nominal", "nominal")
  options$modelTerms <- list(
    list(components="facGender"),
    list(components="facExperim"),
    list(components=c("facGender", "facExperim"))
  )
  options$samplingMethodManualSamples <- 1
  options$setSeed <- TRUE
  options$seed <- 3
  options$regressionCoefficientsSubmodel <- TRUE
  options$regressionCoefficientsSubmodelCi <- TRUE
  options$regressionCoefficientsSubmodelNo <- 2
  results <- jaspTools::runAnalysis("RegressionLogLinearBayesian", "test.csv", options)
  # conting::bcct() and bcctu() with set.seed(3) give 2001 draws; the main effects model
  # is visited once, at draw 334, so all 1601 draws after the burn-in of 400 are the interaction model
  snapshotTableNode <- results[["results"]][["Container"]][["collection"]][["Container_MainTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "submodel-visited-only-during-the-burn-in-gives-an-error-message")
  subTable <- results[["results"]][["Container"]][["collection"]][["Container_SubSummaryTable"]]
  expect_identical(subTable[["error"]][["errorMessage"]], "Submodel specified is not within possible submodels")
})

test_that("Submodel visited only once after the burn-in gives an error message", {
  options <- initOpts()
  options$samplingMethod <- "auto"
  options$count <- "facFifty"
  options$factors <- c("facGender", "facExperim")
  options$count.types <- "scale"
  options$factors.types <- c("nominal", "nominal")
  options$modelTerms <- list(
    list(components="facGender"),
    list(components="facExperim"),
    list(components=c("facGender", "facExperim"))
  )
  options$setSeed <- TRUE
  options$seed <- 5
  options$regressionCoefficientsSubmodel <- TRUE
  options$regressionCoefficientsSubmodelNo <- 2
  results <- jaspTools::runAnalysis("RegressionLogLinearBayesian", "test.csv", options)
  # conting::bcct() with set.seed(5) gives 2000 draws; of the 1600 after the burn-in of 400,
  # the main effects model has 1 draw, too few for conting::sub_model() to summarise
  table <- results[["results"]][["Container"]][["collection"]][["Container_MainTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(1, "facGender + facExperim + facGender<unicode><unicode><unicode>facExperim", 1599 / 1600, 1,
         2, "facGender + facExperim", 1 / 1600, 1 / 1599)
  )
  subTable <- results[["results"]][["Container"]][["collection"]][["Container_SubSummaryTable"]]
  expect_match(subTable[["error"]][["errorMessage"]], "visited too rarely after the burn-in", fixed = TRUE)
})
