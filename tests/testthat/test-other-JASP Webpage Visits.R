context("Other: JASP Webpage Visits")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in tests/testthat/jaspfiles/other/.

test_that("StationarityTimeSeries results match", {

  # Load from JASP example file
  jaspFile <- jaspTools::examplePath("JASP Webpage Visits.jasp", source = "other")
  opts <- jaspTools::analysisOptions(jaspFile)
  dataset <- jaspTools::extractDatasetFromJASPFile(jaspFile)

  # The public runner validates and encodes plain options and data through QML.
  set.seed(1)
  results <- jaspTools::runAnalysis("StationarityTimeSeries", dataset, opts)

  plotName <- results[["results"]][["acfPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_autocorrelation-function")

  plotName <- results[["results"]][["timeSeriesPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-2_time-series-plot")

})

