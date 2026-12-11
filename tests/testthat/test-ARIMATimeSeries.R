context("ARIMA Time Series")

# An explicit CSV path preserves date labels; basename lookup uses fread(),
# whose IDate column the current native bridge imports as integer day counts.
webpageVisitsFile <- system.file("jaspData", "JASP Webpage Visits.csv",
                                package = "jaspTools", mustWork = TRUE)

# test with covariate
options <- jaspTools::analysisOptions("ARIMATimeSeries")
options$dependent <- "visits"
options$time <- "date"
options$covariates <- "actions"
options$seasonal <- TRUE
options$residualTimeSeries <- TRUE
options$residualQQ <- TRUE
options$residualLjungBox <- TRUE
options$periodSpecification <- "dominant"
options$forecastSave <- ""
set.seed(1)
results <- jaspTools::runAnalysis("ARIMATimeSeries", webpageVisitsFile, options)


test_that("Coefficients table results match", {
  table <- results[["results"]][["coefTable"]]
  jaspTools::expect_snapshot_table(table, "coefficients")
})

test_that("Model Summary table results match", {
  table <- results[["results"]][["modelTable"]]
  jaspTools::expect_snapshot_table(table, "model-summary")
})

test_that("Ljung-Box Plot matches", {
  plotName <- results[["results"]][["residContainer"]][["collection"]][["residContainer_ljungPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "ljung-box-plot")
})

test_that("Q-Q Plot matches", {
  plotName <- results[["results"]][["residContainer"]][["collection"]][["residContainer_residualQQPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "q-q-plot")
})

test_that("Time Series Plot matches", {
  plotName <- results[["results"]][["residContainer"]][["collection"]][["residContainer_residualTimeSeriesPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "time-series-plot1")
})

test_that("Time Series Plot matches", {
  plotName <- results[["results"]][["timeSeriesPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "time-series-plot2")
})
# test with forecasting
options <- jaspTools::analysisOptions("ARIMATimeSeries")
options$dependent <- "visits"
options$seasonal <- TRUE
options$m <- 7
options$p <- 2
options$d <- 1
options$q <- 1
options$P <- 1
options$forecastLength <- 20
options$forecastTimeSeries <- TRUE
options$forecastTable <- TRUE
options$modelSpecification <- "custom"
options$forecastSave <- ""
set.seed(1)
results <- jaspTools::runAnalysis("ARIMATimeSeries", webpageVisitsFile, options)


test_that("Coefficients table results match", {
  table <- results[["results"]][["coefTable"]]
  jaspTools::expect_snapshot_table(table, "coefficients-2")
})

test_that("Forecast Time Series Plot matches", {
  plotName <- results[["results"]][["forecastPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "forecast-time-series-plot")
})

test_that("Forecasts table results match", {
  table <- results[["results"]][["forecastTable"]]
  jaspTools::expect_snapshot_table(table, "forecasts")
})

test_that("Model Summary table results match", {
  table <- results[["results"]][["modelTable"]]
  jaspTools::expect_snapshot_table(table, "model-summary-2")
})

test_that("Time Series Plot matches", {
  plotName <- results[["results"]][["timeSeriesPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "time-series-plot3")
})
