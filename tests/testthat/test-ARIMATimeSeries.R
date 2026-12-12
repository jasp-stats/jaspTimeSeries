context("ARIMA Time Series")

# An explicit CSV path preserves date labels; basename lookup uses fread(),
# whose IDate column the current native bridge imports as integer day counts.
webpageVisitsFile <- testthat::test_path("fixtures", "JASP Webpage Visits.csv")

reportArimaCoefficientDeltas <- function() {
  path <- testthat::test_path("_snaps", "arimatimeseries")
  reference <- file.path(path, "coefficients.table.json")
  candidate <- file.path(path, "coefficients.table.new.json")
  if (!file.exists(reference) || !file.exists(candidate)) return(invisible(NULL))

  old <- jsonlite::fromJSON(reference)$data
  new <- jsonlite::fromJSON(candidate)$data
  if (!identical(old$coefficients, new$coefficients)) return(invisible(NULL))
  for (field in c("estimate", "SE", "t", "p", "lower", "upper")) {
    a <- old[[field]]
    b <- new[[field]]
    if (!is.numeric(a) || !is.numeric(b)) next
    scale <- pmax(abs(a), abs(b))
    relative <- ifelse(scale > 0, abs(b - a) / scale, 0)
    row <- which.max(relative)
    if (length(row) && relative[row] > 0)
      cat(sprintf("ARIMA coefficients %s: %s has relative delta %.6g (signed difference %+.6g)\n",
                  field, old$coefficients[row], relative[row], b[row] - a[row]))
  }
}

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
  # On macOS the MA(1) SE differs by 5.6e-8 relative. Bound the resulting
  # shifts in t and the interval, and allow one rounding unit for the
  # tail p-value. Keep the default estimate tolerance and exact p-value zeros.
  withCallingHandlers(
    jaspTools::expect_snapshot_table(table, "coefficients", columns = list(
      SE = list(rtol = 1e-7), t = list(rtol = 1.2e-7), p = list(rtol = 1.3e-5, atol = 0),
      lower = list(rtol = 6.5e-7), upper = list(rtol = 5e-7)
    )),
    expectation_failure = function(failure) reportArimaCoefficientDeltas()
  )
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
  # Windows and Ubuntu differ slightly for this seasonal fit. On OpenBLAS
  # 0.3.32 the AR(2) interval bounds differ by up to 1.5e-7 and its p-value
  # differs by 6.42e-6 relative. Keep p-value comparisons relative.
  jaspTools::expect_snapshot_table(table, "coefficients-2", columns = list(
    estimate = list(rtol = 1e-7), SE = list(rtol = 3e-6), t = list(rtol = 3e-6),
    p = list(rtol = 7e-6, atol = 0),
    lower = list(rtol = 1.5e-6, atol = 1.6e-7), upper = list(rtol = 4e-7, atol = 1.6e-7)
  ))
})

test_that("Forecast Time Series Plot matches", {
  plotName <- results[["results"]][["forecastPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "forecast-time-series-plot")
})

test_that("Forecasts table results match", {
  table <- results[["results"]][["forecastTable"]]
  # The largest relative difference in forecasts and intervals was 2.67e-8.
  jaspTools::expect_snapshot_table(table, "forecasts", rtol = 3e-8)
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
