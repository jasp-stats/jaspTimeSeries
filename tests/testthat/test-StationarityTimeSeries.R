context("Stationarity Time Series")

# An explicit CSV path preserves date labels; basename lookup uses fread(),
# whose IDate column the current native bridge imports as integer day counts.
webpageVisitsFile <- system.file("jaspData", "JASP Webpage Visits.csv",
                                package = "jaspTools", mustWork = TRUE)

options <- jaspTools::analysisOptions("StationarityTimeSeries")
# This plot fixture does not write transformed values back to the data.
options$transformationSavedToData <- FALSE
options$dependent <- "visits"
options$time <- "date"
options$adfTest <- TRUE
options$ppTestRegressionCoefficient <- TRUE
options$ppTestStudentized <- TRUE
options$kpssLevel <- TRUE
options$kpssTrend <- TRUE
options$detrend <- TRUE
set.seed(1)
results <- jaspTools::runAnalysis("StationarityTimeSeries", webpageVisitsFile, options)


test_that("Detrend using linear regression table results match", {
  table <- results[["results"]][["polyTable"]]
  jaspTools::expect_snapshot_table(table, "detrend-using-linear-regression")
})

test_that("Stationarity Tests table results match", {
  # Automatic detrending selects degree 5, so the p-values carry the note that
  # they are not valid after polynomial detrending (footnote 0).
  table <- results[["results"]][["stationaryTable"]]
  jaspTools::expect_snapshot_table(table, "stationarity-tests")
})

test_that("Time Series Plot matches", {
  plotName <- results[["results"]][["timeSeriesPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "time-series-plot-stat")
})