#
# Copyright (C) 2013-2025 University of Amsterdam
#
# This program is free software: you can redistribute it and/or modify
# it under the terms of the GNU General Public License as published by
# the Free Software Foundation, either version 2 of the License, or
# (at your option) any later version.
#
# This program is distributed in the hope that it will be useful,
# but WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
# GNU General Public License for more details.
#
# You should have received a copy of the GNU General Public License
# along with this program.  If not, see <http://www.gnu.org/licenses/>.
#

# This is a generated file. Don't change it!

#' Informed Bayesian Multinomial Test
#'
#' @param bridgeSamples, Max number of samples used to estimate marginal likelihoods for computing Bayes factors.
#' @param descriptivesPlot, Shows a plot of observed counts or proportions.
#'    Defaults to \code{FALSE}.
#' @param descriptivesTable, Displays a summary table of observed counts or proportions.
#'    Defaults to \code{FALSE}.
#' @param mcmcBurnin, Number of initial MCMC samples to discard before analysis begins, allowing the chain to stabilize.
#' @param mcmcSamples, Total number of MCMC samples used for estimating the posterior after burn-in.
#' @param posteriorPlot, Displays the posterior distribution with credible intervals.
#'    Defaults to \code{FALSE}.
#' @param sequentialAnalysisNumberOfSteps, Number of data points at which the Bayes factor is updated during sequential analysis.
#' @param sequentialAnalysisPlot, Displays the development of the Bayes factor or posterior probability as the data come in.
#'    Defaults to \code{FALSE}.
#' @param ... options that are not an argument of this function: the options of an older version of the
#'   analysis, to be used together with `version`. They are upgraded to the options of this version.
#' @export
InformedMultinomialTestBayesian <- function(
          data = NULL,
          version = "1",
          bayesFactorType = "BF10",
          bfComparison = "Null",
          bfVsHypothesis = "Model 1",
          bridgeSamples = 10000,
          count = list(types = list(), value = ""),
          descriptivesDisplay = "counts",
          descriptivesPlot = FALSE,
          descriptivesTable = FALSE,
          factor = list(types = list(), value = ""),
          includeEncompassingModel = TRUE,
          includeNullModel = TRUE,
          mcmcBurnin = 500,
          mcmcSamples = 10000,
          models = list(list(modelName = "Model 1", syntax = "")),
          plotHeight = 320,
          plotWidth = 480,
          posteriorPlot = FALSE,
          posteriorPlotCiCoverage = 0.95,
          priorCounts = list(list(levels = list(), name = "data 1", values = list())),
          priorModelProbability = list(list(levels = list("Null", "Encompassing", "Model 1"), name = "data 1", values = list("1", "1", "1"))),
          seed = 1,
          sequentialAnalysisNumberOfSteps = 10,
          sequentialAnalysisPlot = FALSE,
          sequentialAnalysisPlotType = "bayesFactor",
          setSeed = FALSE,
          ...) {

   options <- mget(setdiff(names(formals(sys.function())), "..."), envir = environment(), inherits = FALSE)
   options <- c(options, list(...))
   if (!all(nzchar(names(options))) || anyDuplicated(names(options)))
      stop("The extra options given to InformedMultinomialTestBayesian must be named, each name once.")
   if (...length() > 0L && missing(version))
      stop("InformedMultinomialTestBayesian has no option ", paste(names(list(...)), collapse = ", "), ". Options of an older version need the `version` they were written for.")
   options[["data"]] <- NULL
   options[["version"]] <- NULL


   if (!jaspBase::jaspResultsCalledFromJasp() && !is.null(data)) {
      jaspBase::storeDataSet(data)
   }

   optionsWithFormula <- c("bfVsHypothesis", "count", "factor", "models", "priorCounts", "priorModelProbability")
   for (name in optionsWithFormula) {
      if ((name %in% optionsWithFormula) && inherits(options[[name]], "formula")) options[[name]] = jaspBase::jaspFormula(options[[name]], data)   }

   # Options not given in the call get their default from the form, which can depend on the other options.
   options <- options[names(options) %in% names(match.call())[-1L]]
   return(jaspBase::runWrappedAnalysis("jaspFrequencies", "InformedMultinomialTestBayesian", "InformedMultinomialTestBayesian.qml", options, version, TRUE))
}