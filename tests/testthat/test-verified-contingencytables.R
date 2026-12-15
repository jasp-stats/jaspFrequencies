context("Contingency Tables -- Verification project")

# does not test
# - row/column order (ascending/descending)

# Testing Chi-squared
options <- jaspTools::analysisOptions("ContingencyTables")
options$rows <- "Preference"
options$columns <- "Sex"
options$counts <- ""

results <- jaspTools::runAnalysis("ContingencyTables", "chisquare2.csv", options)

# https://jasp-stats.github.io/jasp-verification-project/frequencies.html#chi-squared-test
test_that("Main table results match R, SPSS, SAS, Minitab", {
  # Main table
  resultTable   <- results[["results"]][["container_Preference_Sex"]][["collection"]][["container_Preference_Sex_crossTabMain"]]

  jaspTools::expect_snapshot_table(resultTable, "contingency-tables")
})

# https://jasp-stats.github.io/jasp-verification-project/frequencies.html#chi-squared-test
test_that("Chi-squared table results match R, SPSS, SAS, Minitab", {
  # Chi-squared table
  resultTable   <- results[["results"]][["container_Preference_Sex"]][["collection"]][["container_Preference_Sex_crossTabChisq"]]

  jaspTools::expect_snapshot_table(resultTable, "chi-squared-table-results-match-r-spss-sas-minitab")
})
