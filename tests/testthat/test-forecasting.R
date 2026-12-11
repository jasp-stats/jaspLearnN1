# Tests for analysis "How Will Symptoms Develop?"

test_that("Simulated data input works", {
  options <- analysisOptions("Forecasting")
  options$enableIntroText <- FALSE
  options$inputType <- "simulateData"
  options$forecastSave <- ""
  options$simArEffects <- list(list(value = "1", simArLag = 1, simArEffect = 0.1),
                               list(value = "2", simArLag = 2, simArEffect = 0.2))
  options$simMaEffects <- list(list(simMaLag = 1, simMaEffect = 0.5))
  set.seed(1)
  results <- runAnalysis("Forecasting", "debug.csv", options)

	snapshotTableNode <- results[["results"]][["coefTable"]]
	jaspTools::expect_snapshot_table(snapshotTableNode, "simulated-data-input-works")

	plotName <- results[["results"]][["dataPlot"]][["data"]]
	testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
	jaspTools::expect_equal_plots(testPlot, "data-plot")
})
