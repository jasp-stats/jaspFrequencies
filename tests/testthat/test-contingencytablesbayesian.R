context("Bayesian Contingency Tables")

# does not test
# - row/column order (ascending/descending)
# - different hypothesis options
# - bftype (01, 10, log)
# - log odds for different sampling models
# - error handling in plots

test_that("Main table results match", {
  options <- jaspTools::analysisOptions("ContingencyTablesBayesian")
  options$rows <- "facExperim"
  options$columns <- "contBinom"
  options$counts <- "facFifty"
  options$layers <- list(list(
    name = "Layer 1",
    variables = "facGender")
  )
  options$rows.types <- "nominal"
  options$columns.types <- "nominal"
  options$counts.types <- "scale"
  results <- jaspTools::runAnalysis("ContingencyTablesBayesian", "test.csv", options)
  table <- results[["results"]][["container_facExperim_contBinom"]][["collection"]][["container_facExperim_contBinom_crossTabMain"]]
  jaspTools::expect_snapshot_table(table, "bayesian-contingency-tables")
})

test_that("Multiple row and column variables give multiple main tables", {
  options <- jaspTools::analysisOptions("ContingencyTablesBayesian")
  options$rows <- c("facExperim", "facGender")
  options$columns <- c("contBinom", "facFive")
  options$rows.types <- c("nominal", "nominal")
  options$columns.types <- c("nominal", "nominal")
  results <- jaspTools::runAnalysis("ContingencyTablesBayesian", "test.csv", options)

  table1 <- results[["results"]][["container_facExperim_contBinom"]][["collection"]][["container_facExperim_contBinom_crossTabMain"]][["data"]]
  table2 <- results[["results"]][["container_facExperim_facFive"]][["collection"]][["container_facExperim_facFive_crossTabMain"]][["data"]]
  table3 <- results[["results"]][["container_facGender_contBinom"]][["collection"]][["container_facGender_contBinom_crossTabMain"]][["data"]]
  table4 <- results[["results"]][["container_facGender_facFive"]][["collection"]][["container_facGender_facFive_crossTabMain"]][["data"]]

  expect_is(table1, "list", label = "facExperim-contBinom table")
  expect_is(table2, "list", label = "facExperim-Facfive table")
  expect_is(table3, "list", label = "facGender-contBinom table")
  expect_is(table4, "list", label = "facGender-facFive table")
})

test_that("Bayesian Contingency Tables Tests table results match", {
  options <- jaspTools::analysisOptions("ContingencyTablesBayesian")
  options$rows <- "facExperim"
  options$columns <- "contBinom"
  options$rows.types <- "nominal"
  options$columns.types <- "nominal"
  options$priorConcentration <- 1.5

  samplingModels <- c("poisson", "jointMultinomial", "independentMultinomialRowsFixed",
                      "independentMultinomialColumnsFixed", "hypergeometric")
  refTables <- list(
    poisson = list("BF<unicode><unicode> Poisson", "N", 100, 0.523118843924781),
    jointMultinomial = list("BF<unicode><unicode> joint multinomial", "N", 100, 0.440084106793853),
    independentMultinomialRowsFixed = list("BF<unicode><unicode> independent multinomial", "N", 100, 0.35545254779504),
    independentMultinomialColumnsFixed = list("BF<unicode><unicode> independent multinomial", "N", 100, 0.364069579256729),
    hypergeometric = list("BF<unicode><unicode> hypergeometric", "N", 100, 0.269648117146104)
  )

  for (samplingModel in samplingModels) {
    options$samplingModel <- samplingModel
    results <- jaspTools::runAnalysis("ContingencyTablesBayesian", "test.csv", options)
    table <- results[["results"]][["container_facExperim_contBinom"]][["collection"]][["container_facExperim_contBinom_contTabBasBF"]][["data"]]
    jaspTools::expect_equal_tables(table, refTables[[samplingModel]], label=paste("Sampling model", samplingModel))
  }
})

test_that("Bayesian Contingency Tables Tests table results match - different hypotheses", {
  set.seed(0)
  options <- jaspTools::analysisOptions("ContingencyTablesBayesian")
  options$rows <- "facExperim"
  options$columns <- "contBinom"
  options$rows.types <- "nominal"
  options$columns.types <- "nominal"
  options$priorConcentration <- 1.5

  samplingModels <- c("poisson", "jointMultinomial", "independentMultinomialRowsFixed",
                      "independentMultinomialColumnsFixed")
  alternatives <- c("twoSided", "greater", "less")

  refTables <- list(
    poisson = list(
      twoSided  = list("BF<unicode><unicode> Poisson", "N", 100, 0.523118843924781),
      greater   = list("BF<unicode><unicode> Poisson", "N", 100, 0.224941102887656),
      less      = list("BF<unicode><unicode> Poisson", "N", 100, 0.818576366973497)),
    jointMultinomial = list(
      twoSided  = list("BF<unicode><unicode> joint multinomial", "N", 100, 0.440084106793853),
      greater   = list("BF<unicode><unicode> joint multinomial", "N", 100, 0.181490685641785),
      less      = list("BF<unicode><unicode> joint multinomial", "N", 100, 0.683978718779006)),
    independentMultinomialRowsFixed = list(
      twoSided  = list("BF<unicode><unicode> independent multinomial", "N", 100, 0.35545254779504),
      greater   = list("BF<unicode><unicode> independent multinomial", "N", 100, 0.149361160583476),
      less      = list("BF<unicode><unicode> independent multinomial", "N", 100, 0.560761939401455)),
    independentMultinomialColumnsFixed = list(
      twoSided  = list("BF<unicode><unicode> independent multinomial", "N", 100, 0.364069579256729),
      greater   = list("BF<unicode><unicode> independent multinomial", "N", 100, 0.153564548530488),
      less      = list("BF<unicode><unicode> independent multinomial", "N", 100, 0.571734867264767))
  )

  for (samplingModel in samplingModels) {
    options$samplingModel <- samplingModel
    for(alternative in alternatives) {
      options$alternative <- alternative
      results <- jaspTools::runAnalysis("ContingencyTablesBayesian", "test.csv", options, view = FALSE)
      table <- results[["results"]][["container_facExperim_contBinom"]][["collection"]][["container_facExperim_contBinom_contTabBasBF"]][["data"]]
      #makeTestTable(table)
      jaspTools::expect_equal_tables(table, refTables[[samplingModel]][[alternative]], label=paste("Sampling model", samplingModel, "; hypothesis", alternative))
    }
  }
})

test_that("Log Odds Ratio table results match", {
  set.seed(0)
  options <- jaspTools::analysisOptions("ContingencyTablesBayesian")
  options$rows <- "facExperim"
  options$columns <- "contBinom"
  options$rows.types <- "nominal"
  options$columns.types <- "nominal"
  options$oddsRatio <- TRUE
  options$oddsRatioCiLevel <- 0.90
  results <- jaspTools::runAnalysis("ContingencyTablesBayesian", "test.csv", options)
  table <- results[["results"]][["container_facExperim_contBinom"]][["collection"]][["container_facExperim_contBinom_contTabBasLogOdds"]]
  jaspTools::expect_snapshot_table(table, "log-odds-ratio")
})

test_that("Cramer's V table results match", {
  set.seed(0)
  options <- jaspTools::analysisOptions("ContingencyTablesBayesian")
  options$rows <- "facExperim"
  options$columns <- "contBinom"
  options$rows.types <- "nominal"
  options$columns.types <- "nominal"
  options$cramersV <- TRUE
  options$cramersVCiLevel <- 0.90
  results <- jaspTools::runAnalysis("ContingencyTablesBayesian", "test.csv", options)
  table <- results[["results"]][["container_facExperim_contBinom"]][["collection"]][["container_facExperim_contBinom_contTabBasCramersV"]]
  jaspTools::expect_snapshot_table(table, "cramer-s-v")
})

test_that("Log Odds Ratio Plot matches", {
  set.seed(0)
  options <- jaspTools::analysisOptions("ContingencyTablesBayesian")
  options$rows <- "facExperim"
  options$columns <- "contBinom"
  options$rows.types <- "nominal"
  options$columns.types <- "nominal"
  options$posteriorOddsRatioPlot <- TRUE
  options$posteriorOddsRatioPlotAdditionalInfo <- TRUE
  results <- jaspTools::runAnalysis("ContingencyTablesBayesian", "test.csv", options)
  jaspTools::expect_equal_plots(results[["state"]][["figures"]][[1]][["obj"]], "log-odds-ratio")
})

test_that("Analysis handles errors", {
  options <- jaspTools::analysisOptions("ContingencyTablesBayesian")
  options$rows <- "facExperim"
  options$columns <- "contBinom"
  options$counts <- "contNormal"
  options$rows.types <- "nominal"
  options$columns.types <- "nominal"
  options$counts.types <- "scale"
  results <- jaspTools::runAnalysis("ContingencyTablesBayesian", "test.csv", options)
  errorMsg <- results[["results"]][["errorMessage"]]
  expect_is(errorMsg, "character")
})

test_that("Hypergeometric contingency table does not crash for not 2x2 tables", {
  options <- jaspTools::analysisOptions("ContingencyTablesBayesian")
  options$rows <- "facFive"
  options$columns <- "facGender"
  options$rows.types <- "nominal"
  options$columns.types <- "nominal"
  options$samplingModel <- "hypergeometric"
  results <- jaspTools::runAnalysis("ContingencyTablesBayesian", "test.csv", options)

  expect(is.null(results[["results"]][["errorMessage"]]),
         "Hypergeometric contingency table errored out with not 2x2 table!")

  bfFootnote <- results[["results"]][["container_facFive_facGender"]][["collection"]][["container_facFive_facGender_contTabBasBF"]][["footnotes"]][[1]][["text"]]
  expect_equal(bfFootnote,
               "Hypergeometric contingency tables test restricted to 2 x 2 tables")
})

test_that("Total layer excludes rows without a layer value", {
  # the last two rows have no layer, so the Total layer is the table of the other 8 rows;
  # BayesFactor::contingencyTableBF(..., sampleType = "indepMulti", fixedMargin = "rows") gives BF10 = 1.25 for
  # layer m (matrix(c(2, 0, 1, 1), 2)) and layer n (matrix(c(1, 1, 0, 2), 2)), and 1.575 for Total
  # (matrix(c(3, 1, 1, 3), 2))
  df <- data.frame(a     = factor(c("x", "x", "y", "x", "y", "y", "x", "y", "x", "y")),
                   b     = factor(c("p", "p", "q", "q", "p", "q", "p", "q", "q", "p")),
                   layer = factor(c("m", "m", "m", "m", "n", "n", "n", "n", NA, NA)))

  options         <- jaspTools::analysisOptions("ContingencyTablesBayesian")
  options$rows    <- "a"
  options$columns <- "b"
  options$layers  <- list(list(name = "Layer 1", variables = "layer"))

  results <- jaspTools::runAnalysis("ContingencyTablesBayesian", df, options)
  snapshotTableNode <- results[["results"]][["container_a_b"]][["collection"]][["container_a_b_contTabBasBF"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "total-layer-excludes-rows-without-a-layer-value")
})

test_that("Hypergeometric sampling model handles Cramer's V and Log Odds Ratio without crashing or overwriting NaN", {
  options <- jaspTools::analysisOptions("ContingencyTablesBayesian")
  options$rows <- "facExperim"
  options$columns <- "contBinom"
  options$rows.types <- "nominal"
  options$columns.types <- "nominal"
  options$samplingModel <- "hypergeometric"
  options$cramersV <- TRUE
  options$oddsRatio <- TRUE

  results <- jaspTools::runAnalysis("ContingencyTablesBayesian", "test.csv", options)
  coll <- results[["results"]][["container_facExperim_contBinom"]][["collection"]]

  cvTable <- coll[["container_facExperim_contBinom_contTabBasCramersV"]]
  expect_equal(cvTable[["status"]], "complete")
  expect_equal(cvTable[["data"]][[1]][["value[CramerV]"]], "NaN")
  expect_equal(cvTable[["data"]][[1]][["low[CramerV]"]], "")
  expect_equal(cvTable[["data"]][[1]][["up[CramerV]"]], "")
  expect_equal(cvTable[["footnotes"]][[1]][["text"]], "Cramer's V for this model not yet implemented")

  orTable <- coll[["container_facExperim_contBinom_contTabBasLogOdds"]]
  expect_equal(orTable[["status"]], "complete")
  expect_equal(orTable[["data"]][[1]][["value[oddsRatio]"]], "NaN")
  expect_equal(orTable[["data"]][[1]][["low[oddsRatio]"]], "")
  expect_equal(orTable[["data"]][[1]][["up[oddsRatio]"]], "")
  expect_equal(orTable[["footnotes"]][[1]][["text"]], "Odd ratio for this model not yet implemented")
})

test_that("Hypergeometric sampling model with layers handles Cramer's V across all rows", {
  options <- jaspTools::analysisOptions("ContingencyTablesBayesian")
  options$rows <- "facExperim"
  options$columns <- "contBinom"
  options$rows.types <- "nominal"
  options$columns.types <- "nominal"
  options$layers <- list(list(name = "Layer 1", variables = "facGender"))
  options$samplingModel <- "hypergeometric"
  options$cramersV <- TRUE

  results <- jaspTools::runAnalysis("ContingencyTablesBayesian", "test.csv", options)
  cvTable <- results[["results"]][["container_facExperim_contBinom"]][["collection"]][["container_facExperim_contBinom_contTabBasCramersV"]]

  expect_equal(cvTable[["status"]], "complete")
  expect_length(cvTable[["data"]], 3)
  for (row in cvTable[["data"]]) {
    expect_equal(row[["value[CramerV]"]], "NaN")
    expect_equal(row[["low[CramerV]"]], "")
    expect_equal(row[["up[CramerV]"]], "")
  }
  expect_equal(cvTable[["footnotes"]][[1]][["text"]], "Cramer's V for this model not yet implemented")
})
