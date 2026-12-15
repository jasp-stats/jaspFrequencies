context("Contingency Tables")

# does not test
# - row/column order (ascending/descending)

test_that("Main table results match", {
  options <- jaspTools::analysisOptions("ContingencyTables")
  options$rows <- "facExperim"
  options$columns <- "contBinom"
  options$counts <- "facFifty"
  options$layers <- list(list(
    name = "Layer 1",
    variables = "facGender"
  ))
  options$rows.types <- "nominal"
  options$columns.types <- "nominal"
  options$counts.types <- "scale"
  options$countsExpected           <- TRUE
  options$percentagesRow           <- TRUE
  options$percentagesColumn        <- TRUE
  options$percentagesTotal         <- TRUE
  options$residualsUnstandardized  <- TRUE
  options$residualsPearson         <- TRUE
  options$residualsStandardized    <- TRUE
  results <- jaspTools::runAnalysis("ContingencyTables", "test.csv", options)
  table   <- results[["results"]][["container_facExperim_contBinom"]][["collection"]][["container_facExperim_contBinom_crossTabMain"]]
  jaspTools::expect_snapshot_table(table, "contingency-tables")
})

test_that("Multiple row and column variables give multiple main tables", {
  options <- jaspTools::analysisOptions("ContingencyTables")
  options$rows <- c("facExperim", "facGender")
  options$columns <- c("contBinom", "facFive")
  options$rows.types <- c("nominal", "nominal")
  options$columns.types <- c("nominal", "nominal")
  results <- jaspTools::runAnalysis("ContingencyTables", "test.csv", options)

  table1 <- results[["results"]][["container_facExperim_contBinom"]][["collection"]][["container_facExperim_contBinom_crossTabMain"]][["data"]]
  table2 <- results[["results"]][["container_facExperim_facFive"]][["collection"]][["container_facExperim_facFive_crossTabMain"]][["data"]]
  table3 <- results[["results"]][["container_facGender_contBinom"]][["collection"]][["container_facGender_contBinom_crossTabMain"]][["data"]]
  table4 <- results[["results"]][["container_facGender_facFive"]][["collection"]][["container_facGender_facFive_crossTabMain"]][["data"]]

  expect_is(table1, "list", label = "facExperim-contBinom table")
  expect_is(table2, "list", label = "facExperim-Facfive table")
  expect_is(table3, "list", label = "facGender-contBinom table")
  expect_is(table4, "list", label = "facGender-facFive table")
})

test_that("Chi-Squared test table results match", {
  options <- jaspTools::analysisOptions("ContingencyTables")
  options$rows <- "facExperim"
  options$columns <- "contBinom"
  options$counts <- "facFifty"
  options$rows.types <- "nominal"
  options$columns.types <- "nominal"
  options$counts.types <- "scale"
  options$chiSquared <- TRUE
  options$chiSquaredContinuityCorrection <- TRUE
  options$likelihoodRatio <- TRUE
  options$vovkSellke <- TRUE
  results <- jaspTools::runAnalysis("ContingencyTables", "test.csv", options)
  table <- results[["results"]][["container_facExperim_contBinom"]][["collection"]][["container_facExperim_contBinom_crossTabChisq"]]
  jaspTools::expect_snapshot_table(table, "chi-squared-test")
})

test_that("Nominal table results match", {
  options <- jaspTools::analysisOptions("ContingencyTables")
  options$rows <- "facExperim"
  options$columns <- "contBinom"
  options$rows.types <- "nominal"
  options$columns.types <- "nominal"
  options$contingencyCoefficient <- TRUE
  options$phiAndCramersV <- TRUE
  results <- jaspTools::runAnalysis("ContingencyTables", "test.csv", options)
  table <- results[["results"]][["container_facExperim_contBinom"]][["collection"]][["container_facExperim_contBinom_crossTabNominal"]]
  jaspTools::expect_snapshot_table(table, "nominal")
})

test_that("Log Odds Ratio table results match", {
  options <- jaspTools::analysisOptions("ContingencyTables")
  options$rows <- "facExperim"
  options$columns <- "contBinom"
  options$rows.types <- "nominal"
  options$columns.types <- "nominal"
  options$oddsRatio <- TRUE
  options$oddsRatioCiLevel <- 0.90
  results <- jaspTools::runAnalysis("ContingencyTables", "test.csv", options)
  table <- results[["results"]][["container_facExperim_contBinom"]][["collection"]][["container_facExperim_contBinom_crossTabLogOdds"]]
  jaspTools::expect_snapshot_table(table, "log-odds-ratio")
})

test_that("Ordinal Gamma table results match", {
  options <- jaspTools::analysisOptions("ContingencyTables")
  options$rows <- "facExperim"
  options$columns <- "contBinom"
  options$rows.types <- "nominal"
  options$columns.types <- "nominal"
  options$gamma <- TRUE
  results <- jaspTools::runAnalysis("ContingencyTables", "test.csv", options)
  table <- results[["results"]][["container_facExperim_contBinom"]][["collection"]][["container_facExperim_contBinom_crossTabGamma"]]
  jaspTools::expect_snapshot_table(table, "ordinal-gamma")
})

test_that("Kendall's Tau table results match", {
  options <- jaspTools::analysisOptions("ContingencyTables")
  options$rows <- "facExperim"
  options$columns <- "contBinom"
  options$rows.types <- "nominal"
  options$columns.types <- "nominal"
  options$kendallsTauB <- TRUE
  options$vovkSellke <- TRUE
  results <- jaspTools::runAnalysis("ContingencyTables", "test.csv", options)
  table <- results[["results"]][["container_facExperim_contBinom"]][["collection"]][["container_facExperim_contBinom_crossTabKendallTau"]]
  jaspTools::expect_snapshot_table(table, "kendall-s-tau")
})

test_that("Goodman-Kruskal lambda and Cramer's V results match", {
  # test based on example data from p. 1130
  # Kvålseth, T. O. (2018) Measuring association between nominal categorical variables: an alternative to the Goodman–Kruskal lambda, Journal of Applied Statistics, 45:6,1118-1132, DOI: 10.1080/02664763.2017.1346066

  comb <- expand.grid(var1=letters[1:3], var2=letters[1:2], KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)
  counts <- c(40, 15, 5, 5, 25, 10)
  df <- data.frame(var1 = rep(comb$var1, counts), var2 = rep(comb$var2, counts))

  options                <- jaspTools::analysisOptions("ContingencyTables")
  options$rows           <- "var1"
  options$columns        <- "var2"
  options$lambda         <- TRUE
  options$phiAndCramersV <- TRUE

  results <- jaspTools::runAnalysis("ContingencyTables", df, options)
  table <- results[["results"]][["container_var1_var2"]][["collection"]][["container_var1_var2_crossTabNominal"]][["data"]][[1]]

  # reported 0.3636
  testthat::expect_equal(table[["value[LambdaC]"]], 0.363636363636364)
  # reported 0.37
  testthat::expect_equal(table[["value[LambdaS]"]], 0.369318181818182)
  # reported 0.53
  testthat::expect_equal(table[["value[CramerV]"]], 0.534135681195261)
})

test_that("Total layer excludes rows without a layer value", {
  # the last two rows have no layer, so the Total layer is the table of the other 8 rows;
  # chisq.test(..., correct = FALSE) gives X2 = 4/3, p = 0.248 for layer m (matrix(c(2, 0, 1, 1), 2)) and
  # layer n (matrix(c(1, 1, 0, 2), 2)), and X2 = 2, p = 0.157 for Total (matrix(c(3, 1, 1, 3), 2))
  df <- data.frame(a     = factor(c("x", "x", "y", "x", "y", "y", "x", "y", "x", "y")),
                   b     = factor(c("p", "p", "q", "q", "p", "q", "p", "q", "q", "p")),
                   layer = factor(c("m", "m", "m", "m", "n", "n", "n", "n", NA, NA)))

  options         <- jaspTools::analysisOptions("ContingencyTables")
  options$rows    <- "a"
  options$columns <- "b"
  options$layers  <- list(list(name = "Layer 1", variables = "layer"))

  results <- jaspTools::runAnalysis("ContingencyTables", df, options)
  snapshotTableNode <- results[["results"]][["container_a_b"]][["collection"]][["container_a_b_crossTabChisq"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "total-layer-excludes-rows-without-a-layer-value")
})

test_that("Partial totals of two layers exclude rows without a value on the other layer", {
  # the last two rows have no l2, so the l2 = Total tables of l1 = m and l1 = n hold 4 rows each;
  # chisq.test(..., correct = FALSE) gives X2 = 4/3, p = 0.248 for both
  # (matrix(c(2, 0, 1, 1), 2) and matrix(c(0, 2, 1, 1), 2))
  df <- data.frame(a  = factor(c("x", "y", "x", "x", "y", "y", "x", "y", "y", "x")),
                   b  = factor(c("p", "q", "p", "q", "p", "q", "q", "p", "p", "p")),
                   l1 = factor(c("m", "m", "m", "m", "n", "n", "n", "n", "m", "n")),
                   l2 = factor(c("u", "u", "v", "v", "u", "u", "v", "v", NA, NA)))

  options         <- jaspTools::analysisOptions("ContingencyTables")
  options$rows    <- "a"
  options$columns <- "b"
  options$layers  <- list(list(name = "Layer 1", variables = "l1"), list(name = "Layer 2", variables = "l2"))

  results <- jaspTools::runAnalysis("ContingencyTables", df, options)
  table <- results[["results"]][["container_a_b"]][["collection"]][["container_a_b_crossTabChisq"]][["data"]]
  table <- Filter(function(row) row[["l2"]] == "Total" && row[["l1"]] != "Total", table)
  jaspTools::expect_equal_tables(table,
                                 list("", 1, "m", "Total", "", 0.248213078989924, "N", "<unicode><unicode>", 4,
                                      1.33333333333333, "", 1, "n", "Total", "", 0.248213078989924, "N",
                                      "<unicode><unicode>", 4, 1.33333333333333))
})

test_that("Analysis handles errors", {
  options <- jaspTools::analysisOptions("ContingencyTables")
  options$rows <- "facExperim"
  options$columns <- "contBinom"
  options$counts <- "contNormal"
  options$rows.types <- "nominal"
  options$columns.types <- "nominal"
  options$counts.types <- "scale"
  results <- jaspTools::runAnalysis("ContingencyTables", "test.csv", options)
  errorMsg <- results[["results"]][["errorMessage"]]
  expect_is(errorMsg, "character")
})


options <- analysisOptions("ContingencyTables")
options$columns <- "V2"
options$contingencyCoefficient <- TRUE
options$phiAndCramersV <- TRUE
options$rows <- "V1"
options$rows.types <- "nominal"
options$columns.types <- "nominal"
set.seed(1)
# data is a random sample from https://github.com/jasp-stats/jasp-issues/issues/811
dataset <- structure(list(V1 = c(1L, 2L, 1L, 2L, 1L, 0L, 2L, 0L, 0L, 1L), V2 = c(0L, 0L, 1L, 0L, 0L, 1L, 0L, 1L, 1L, 0L)), row.names = c(NA, -10L), class = "data.frame")
results <- jaspTools::runAnalysis("ContingencyTables", dataset, options)

test_that("Phi coefficient is only available for 2 by 2 contingency tables", {
  tb <- results[["results"]][["container_V1_V2"]][["collection"]][["container_V1_V2_crossTabNominal"]]
  snapshotTableNode <- tb
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "values-in-the-table")

  footnote <- tb[["footnotes"]]
  jaspTools::expect_equal_tables(
    test  = footnote,
    ref   = list("value[PhiCoef]", 15, 0, "Phi coefficient is only available for 2 by 2 contingency Tables"),
    label = "footnote under the table"
  )
})

options <- analysisOptions("ContingencyTables")
options$.meta <- list(columns = list(shouldEncode = TRUE), counts = list(shouldEncode = TRUE), 
                      layers = list(shouldEncode = TRUE), rows = list(shouldEncode = TRUE), 
                      columns.types = list(shouldEncode = TRUE), counts.types = list(
                        shouldEncode = TRUE), rows.types = list(shouldEncode = TRUE))
options$chiSquared <- FALSE
options$columns <- "jaspColumn1"
options$counts <- "jaspColumn2"
options$rows <- "jaspColumn3"
options$columns.types <- "nominal"
options$counts.types <- "scale"
options$rows.types <- "nominal"
options$mcNemarChiSquared <- TRUE
options$mcNemarChiSquaredContinuityCorrection <- TRUE
set.seed(1)

dataset <- structure(
  list(jaspColumn1 = structure(c(2L, 1L, 2L, 1L),
                               levels = c("Negative", "Positive"),
                               class = "factor"),
       jaspColumn2 = c(2, 7, 219, 183),
       jaspColumn3 = structure(c(2L, 2L, 1L, 1L),
                               levels = c("Negative", "Positive"),
                               class = "factor")),
  row.names = c(NA, 4L), class = "data.frame")

results <- runAnalysis("ContingencyTables", dataset, options)

test_that("McNemar's Chi-Squared Tests table results match", {
  table <- results[["results"]][["container_jaspColumn3_jaspColumn1"]][["collection"]][["container_jaspColumn3_jaspColumn1_crossTabChisq"]]
  jaspTools::expect_snapshot_table(table, "mc-nemar-s-chi-squared-tests")
})

test_that("McNemar's Contingency Tables results match", {
  table <- results[["results"]][["container_jaspColumn3_jaspColumn1"]][["collection"]][["container_jaspColumn3_jaspColumn1_crossTabMain"]]
  jaspTools::expect_snapshot_table(table, "mc-nemar-s-contingency-tables")
})