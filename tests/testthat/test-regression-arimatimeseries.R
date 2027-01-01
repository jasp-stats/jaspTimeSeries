# arima-empty-coefficients ----
# Exercise real forecast fits with plain R collectors for JASP output objects.
.arimaEmptyTestOptions <- function(...) {
  modifyList(list(modelSpecification = "custom", modelSpecificationAutoIc = "aicc",
                  p = 0, d = 0, q = 0, seasonal = FALSE, P = 0, D = 0, Q = 0,
                  periodSpecification = "custom", m = 4, intercept = FALSE,
                  covariates = character()), list(...))
}

.arimaEmptyTestFit <- function(y, options = .arimaEmptyTestOptions()) {
  fit <- getFromNamespace(".tsArimaResults", "jaspTimeSeries")
  scope <- new.env(parent = environment(fit))
  scope$createJaspState <- function(object) {
    state <- new.env(parent = emptyenv())
    state$object <- object
    state$dependOn <- function(...) invisible(NULL)
    state
  }
  environment(fit) <- scope
  results <- new.env(parent = emptyenv())
  fit(results, data.frame(y = y, t = seq_along(y)), options, TRUE, character())
  results[["arimaResult"]]$object
}

.arimaEmptyTestTable <- function(fit, options, name = ".tsCreateTableCoefficients") {
  table <- new.env(parent = emptyenv())
  table$rows <- list()
  table$footnotes <- character()
  table$dependOn <- function(...) invisible(NULL)
  table$addColumnInfo <- function(...) invisible(NULL)
  table$addRows <- function(rows) table$rows[[length(table$rows) + 1L]] <- rows
  table$addFootnote <- function(message) table$footnotes <- c(table$footnotes, message)
  builder <- getFromNamespace(name, "jaspTimeSeries")
  scope <- new.env(parent = environment(builder))
  scope$createJaspTable <- function(...) table
  environment(builder) <- scope
  builder(new.env(parent = emptyenv()), fit, NULL, options, TRUE, 1, character())
  table
}

.arimaEmptyTestNote <- paste0(
  "The selected model has no coefficients to report. Only the residual variance ",
  "is estimated; it is shown in the model summary."
)

test_that("ARIMA without coefficients retains the estimated white-noise variance", {
  y <- c(-2, 1, 0, 3, -1, 2, -3, 1, 2, -1)
  options <- .arimaEmptyTestOptions()
  fit <- .arimaEmptyTestFit(y, options)
  variance <- mean(y^2)
  logLikelihood <- -length(y) / 2 * (log(2 * pi) + 1 + log(variance))

  expect_length(fit$coef, 0)
  expect_equal(fit$sigma2, variance)
  expect_equal(fit$loglik, logLikelihood)
  expect_equal(attr(logLik(fit), "df"), 1)
  expect_equal(fit$aic, -2 * logLikelihood + 2)

  summary <- .arimaEmptyTestTable(fit, options, ".tsCreateTableModel")
  expect_equal(summary$rows[[1]]$sigma, variance)
  expect_equal(summary$rows[[1]]$ll, logLikelihood)
  expect_equal(summary$rows[[1]]$aic, -2 * logLikelihood + 2)

  coefficients <- .arimaEmptyTestTable(fit, options)
  expect_length(coefficients$rows, 0)
  expect_identical(coefficients$footnotes, c(
    "An ARIMA(0, 0, 0) model was fitted.", .arimaEmptyTestNote
  ))

  prediction <- forecast::forecast(fit, h = 6, level = 95)
  expect_equal(as.numeric(prediction$mean), rep(0, 6))
  expect_equal(as.numeric(prediction$upper), rep(qnorm(0.975) * sqrt(variance), 6))
  expect_equal(as.numeric(prediction$lower), -as.numeric(prediction$upper))
})

test_that("ARIMA random walks without drift remain forecastable", {
  y <- c(3, 4, 2, 5, 6, 4, 7, 5, 8, 9)
  options <- .arimaEmptyTestOptions(d = 1)
  fit <- .arimaEmptyTestFit(y, options)
  expect_length(fit$coef, 0)
  coefficients <- .arimaEmptyTestTable(fit, options)
  expect_length(coefficients$rows, 0)
  expect_identical(coefficients$footnotes, c(
    "An ARIMA(0, 1, 0) model was fitted.", .arimaEmptyTestNote
  ))

  prediction <- forecast::forecast(fit, h = 6, level = 95)
  expectedMean <- rep(tail(y, 1), 6)
  expectedMargin <- qnorm(0.975) * sqrt(seq_len(6) * fit$sigma2)
  expect_equal(as.numeric(prediction$mean), expectedMean)
  expect_equal(as.numeric(prediction$upper), expectedMean + expectedMargin)
  expect_equal(as.numeric(prediction$lower), expectedMean - expectedMargin)
})

test_that("Seasonal random walks without coefficients retain their model order", {
  y <- c(1, 4, 2, 6, 3, 5, 1, 7, 2, 6, 3, 5, 4, 7, 2, 8)
  options <- .arimaEmptyTestOptions(seasonal = TRUE, D = 1, m = 4)
  fit <- .arimaEmptyTestFit(y, options)
  expect_length(fit$coef, 0)
  coefficients <- .arimaEmptyTestTable(fit, options)
  expect_length(coefficients$rows, 0)
  expect_identical(coefficients$footnotes, c(
    "An ARIMA(0, 0, 0)(0, 1, 0)[4] model was fitted.", .arimaEmptyTestNote
  ))

  prediction <- forecast::forecast(fit, h = 6, level = 95)
  expectedMean <- rep(tail(y, 4), length.out = 6)
  expectedMargin <- qnorm(0.975) * sqrt(ceiling(seq_len(6) / 4) * fit$sigma2)
  expect_equal(as.numeric(prediction$mean), expectedMean)
  expect_equal(as.numeric(prediction$upper), expectedMean + expectedMargin)
  expect_equal(as.numeric(prediction$lower), expectedMean - expectedMargin)
})

test_that("Nonempty ARIMA coefficient tables still report the fitted coefficients", {
  y <- c(3, 4, 2, 5, 6, 4, 7, 5, 8, 9, 6, 7, 4, 5, 3, 6, 8, 5, 7, 4)
  for (p in c(0, 1)) {
    options <- .arimaEmptyTestOptions(p = p, intercept = TRUE)
    fit <- .arimaEmptyTestFit(y, options)
    coefficients <- .arimaEmptyTestTable(fit, options)
    expect_length(coefficients$rows, 1)
    rows <- coefficients$rows[[1]]
    order <- c("intercept", if (p == 1) "ar1")
    expect_identical(rows$coefficients, c("Intercept", if (p == 1) "AR(1)"))
    expect_equal(rows$estimate, unname(fit$coef[order]))
    expect_equal(rows$SE, unname(sqrt(diag(fit$var.coef))[order]))
    expect_identical(coefficients$footnotes,
                     sprintf("An ARIMA(%s, 0, 0) model was fitted.", p))
  }
})

test_that("ARIMA backend fitting failures remain validation errors", {
  # A negative AR order is a real backend rejection, not an empty valid model.
  error <- NULL
  invisible(capture.output(
    error <- tryCatch(.arimaEmptyTestFit(1:10, .arimaEmptyTestOptions(p = -1)),
                      error = identity), type = "message"
  ))
  expect_s3_class(error, "validationError")
  expect_identical(conditionMessage(error), "The ARIMA model could not be fit.")
})

# arima-ljungbox-seasonal-period ----
.arimaLbFunction <- function(name) getFromNamespace(name, "jaspTimeSeries")

.arimaLbPlot <- function() {
  plot <- new.env(parent = emptyenv())
  plot$setError <- function(message) plot$error <- message
  plot
}

.arimaLbOptions <- function(...) utils::modifyList(list(
  residualLjungBoxNaAction = "listwise", residualMaxLag = 6L, ljungBoxSignificanceLevel = .05,
  seasonal = FALSE, periodSpecification = "custom", m = 12L,
  modelSpecification = "custom", P = 0L, D = 0L, Q = 0L
), list(...))

.arimaLbRun <- function(y, ...) {
  options <- jaspTools::analysisOptions("ARIMATimeSeries")
  options$dependent <- "y"
  options$dependent.types <- "scale"
  options$time <- ""
  options$timeSeriesPlot <- options$residualTimeSeries <- FALSE
  options$residualAcf <- options$residualQQ <- FALSE
  options$residualLjungBox <- TRUE
  options$residualMaxLag <- 8L
  options$residualSavedToData <- FALSE
  options$residualColumn <- ""
  options$forecastSave <- ""
  options$forecastLength <- 0L
  options$forecastTable <- options$forecastTimeSeries <- FALSE
  options <- utils::modifyList(options, list(...))
  result <- jaspTools::runAnalysis("ARIMATimeSeries", dataset = data.frame(y = y),
                                  options = options, view = FALSE, quiet = TRUE)
  fits <- Filter(function(value) inherits(value, "Arima"), result$state$other)
  list(result = result, fit = if (length(fits)) fits[[1L]] else NULL)
}

.arimaLbPoints <- function(run) {
  plots <- run$result$results$residContainer$collection
  expect_identical(plots$residContainer_ljungPlot$status, "complete")
  plot <- run$result$state$figures[[plots$residContainer_ljungPlot$data]]$obj
  ggplot2::ggplot_build(plot)$data[[2L]][, c("x", "y")]
}

.arimaLbSeries <- function(n = 120L, seed = 20261111L) {
  set.seed(seed)
  as.numeric(stats::arima.sim(list(ar = .5, ma = .3), n = n)) + 10
}

test_that("Ljung-Box p-values subtract fitted coefficients and omit untestable lags", {
  fill <- .arimaLbFunction(".tsFillLjungBoxPlot")
  y <- .arimaLbSeries()
  data <- data.frame(y = y, t = seq_along(y))
  for (fitdf in 0:3) {
    plot <- .arimaLbPlot()
    note <- fill(plot, data, .arimaLbOptions(), fitdf = fitdf)
    expect_null(plot$error)
    built <- ggplot2::ggplot_build(plot$plotObject)$data[[2L]]
    lags <- seq.int(fitdf + 1L, 6L)
    expect_equal(built$x, lags)
    expect_equal(built$y, vapply(lags, function(lag) stats::Box.test(y, lag, type = "Ljung-Box", fitdf = fitdf)$p.value, numeric(1L)))
    if (fitdf == 0L) expect_null(note) else expect_match(note, paste0("account for the ", fitdf, " estimated"), fixed = TRUE)
  }
  plot <- .arimaLbPlot()
  expect_null(fill(plot, data, .arimaLbOptions(residualMaxLag = 2L), fitdf = 2L))
  expect_match(plot$error, "larger than the number of estimated AR and MA coefficients (2)", fixed = TRUE)
  expect_null(plot$plotObject)
})

test_that("ARIMA Ljung-Box uses the fitted nonseasonal orders in manual and automatic models", {
  y <- .arimaLbSeries()
  for (spec in list(list(modelSpecification = "custom", p = 1L, d = 0L, q = 1L),
                    list(modelSpecification = "custom", p = 2L, d = 1L, q = 0L),
                    list(modelSpecification = "auto"))) {
    run <- do.call(.arimaLbRun, c(list(y = y), spec))
    fitdf <- sum(forecast::arimaorder(run$fit)[c("p", "q")])
    if (spec$modelSpecification == "custom") expect_identical(as.integer(fitdf), spec$p + spec$q)
    residuals <- getFromNamespace(".tsResiduals", "jaspTimeSeries")(run$fit)
    residuals <- residuals[!is.na(residuals)]
    lags <- seq.int(fitdf + 1L, 8L)
    points <- .arimaLbPoints(run)
    expect_equal(points$x, lags)
    expect_equal(points$y, vapply(lags, function(lag)
      stats::Box.test(residuals, lag, type = "Ljung-Box", fitdf = fitdf)$p.value, numeric(1L)), tolerance = 1e-10)
  }
})

test_that("ARIMA Ljung-Box does not subtract seasonal coefficients", {
  set.seed(7)
  y <- 10 + rep(c(2, -1, 0, -1), 30) + as.numeric(stats::arima.sim(list(ar = .4), n = 120))
  run <- .arimaLbRun(y, modelSpecification = "custom", p = 1L, d = 0L, q = 0L,
                     seasonal = TRUE, periodSpecification = "custom", m = 4L, P = 1L, D = 0L, Q = 1L)
  order <- forecast::arimaorder(run$fit)
  expect_equal(order[c("p", "q", "P", "Q", "Frequency")], c(p = 1, q = 0, P = 1, Q = 1, Frequency = 4))
  expect_equal(.arimaLbPoints(run)$x, 2:8)
})

test_that("a seasonal period of 1 stops only Manual models with seasonal orders", {
  period <- .arimaLbFunction(".tsArimaSeasonalPeriod")
  y <- .arimaLbSeries()
  periodOneNote <- "A seasonal period of 1 has no seasonal pattern"
  expect_identical(period(y, .arimaLbOptions(seasonal = FALSE, m = 1L)), list(seasonal = FALSE, m = 1, note = NULL))
  expect_identical(period(y, .arimaLbOptions(seasonal = TRUE, m = 4L)), list(seasonal = TRUE, m = 4L, note = NULL))
  expect_identical(period(y, .arimaLbOptions(seasonal = TRUE, m = 4L, P = 1L)), list(seasonal = TRUE, m = 4L, note = NULL))
  # Seasonal orders of 0, or Best fitting (whatever the stored P, D and Q), fit the nonseasonal model.
  for (opts in list(.arimaLbOptions(seasonal = TRUE, m = 1L),
                    .arimaLbOptions(seasonal = TRUE, m = 1L, modelSpecification = "auto", P = 1L, D = 1L, Q = 1L))) {
    result <- period(y, opts)
    expect_identical(result[c("seasonal", "m")], list(seasonal = FALSE, m = 1))
    expect_match(result$note, periodOneNote, fixed = TRUE)
  }
  # Any Manual seasonal order, including differencing alone, needs a period of at least 2.
  for (order in list(list(P = 1L), list(D = 1L), list(Q = 1L)))
    expect_error(period(y, do.call(.arimaLbOptions, c(list(seasonal = TRUE, m = 1L), order))),
                 "seasonal period must be at least 2")

  for (order in list(list(P = 1L, D = 0L, Q = 0L), list(P = 0L, D = 1L, Q = 0L), list(P = 0L, D = 0L, Q = 1L))) {
    run <- do.call(.arimaLbRun, c(list(y = y, modelSpecification = "custom", p = 1L, d = 0L, q = 0L,
                                       seasonal = TRUE, periodSpecification = "custom", m = 1L), order))
    expect_false(identical(run$result$status, "complete"))
    expect_match(paste(unlist(run$result$results), collapse = " "), "seasonal period must be at least 2", fixed = TRUE)
  }
})

test_that("a seasonal period of 1 without seasonal orders reproduces the nonseasonal fit with a note", {
  y <- .arimaLbSeries()
  for (spec in list(list(modelSpecification = "custom", p = 1L, d = 0L, q = 1L, P = 0L, D = 0L, Q = 0L),
                    list(modelSpecification = "auto", P = 1L, D = 0L, Q = 0L))) {
    run <- do.call(.arimaLbRun, c(list(y = y, seasonal = TRUE, periodSpecification = "custom", m = 1L), spec))
    reference <- do.call(.arimaLbRun, c(list(y = y, seasonal = FALSE), spec))
    expect_identical(run$result$status, "complete")
    expect_identical(names(forecast::arimaorder(run$fit)), c("p", "d", "q"))
    expect_equal(coef(run$fit), coef(reference$fit))
    expect_equal(run$fit$loglik, reference$fit$loglik)
    notes <- vapply(run$result$results$modelTable$footnotes, function(note) note$text, character(1L))
    expect_true(any(grepl("A seasonal period of 1 has no seasonal pattern", notes, fixed = TRUE)))
  }
})

test_that("a dominant period of 1 fits a nonseasonal model with a note instead of duplicate lag-1 terms", {
  set.seed(11)
  y <- rnorm(120) + 5
  expect_equal(forecast::findfrequency(y), 1)
  for (spec in c("custom", "auto")) {
    run <- .arimaLbRun(y, modelSpecification = spec, p = 1L, d = 0L, q = 0L, P = 1L, D = 0L, Q = 0L,
                       seasonal = TRUE, periodSpecification = "dominant")
    expect_identical(run$result$status, "complete")
    # A nonseasonal fit reports only p, d and q.
    expect_identical(names(forecast::arimaorder(run$fit)), c("p", "d", "q"))
    labels <- vapply(run$result$results$coefTable$data, function(row) row$coefficients, character(1L))
    expect_false(any(grepl("seasonal", labels, fixed = TRUE)))
    notes <- vapply(run$result$results$modelTable$footnotes, function(note) note$text, character(1L))
    expect_true(any(grepl("No dominant seasonal period was found", notes, fixed = TRUE)))
  }
})

test_that("a detected dominant period is used and reported", {
  set.seed(5)
  y <- 20 + 3 * sin(2 * pi * (1:120) / 6) + rnorm(120, sd = .3)
  m <- forecast::findfrequency(y)
  expect_gte(m, 2)
  run <- .arimaLbRun(y, modelSpecification = "custom", p = 1L, d = 0L, q = 0L, P = 1L, D = 0L, Q = 0L,
                     seasonal = TRUE, periodSpecification = "dominant")
  expect_identical(run$result$status, "complete")
  order <- forecast::arimaorder(run$fit)
  expect_equal(order[c("P", "Q", "Frequency")], c(P = 1, Q = 0, Frequency = m))
  notes <- vapply(run$result$results$modelTable$footnotes, function(note) note$text, character(1L))
  expect_true(any(grepl(paste0("Seasonal period: ", m, " (dominant period)"), notes, fixed = TRUE)))
})

# arima-preparation-integration ----
# Supported analysis integration: expected orders are specified independently,
# and reference analyses leave Time unassigned. No loaded namespace is changed.
arimaPreparationRun <- function(input, time = TRUE, covariates = character(), ...) {
  options <- jaspTools::analysisOptions("ARIMATimeSeries")
  options$dependent <- "y"
  options$dependent.types <- "scale"
  options$time <- if (time) "Time" else ""
  options$time.types <- if (!time) character() else if (is.numeric(input$Time)) "scale" else "nominal"
  options$covariates <- covariates
  options$covariates.types <- rep("scale", length(covariates))
  options$modelSpecification <- "custom"
  options$p <- 1L
  options$d <- options$q <- 0L
  options$intercept <- TRUE
  options$seasonal <- FALSE
  # These two plots depend on the separately versioned shared graph recipe API.
  # Forecasts use the existing independent plot path, which is exercised below.
  options$timeSeriesPlot <- options$residualTimeSeries <- FALSE
  options$residualAcf <- options$residualQQ <- options$residualLjungBox <- FALSE
  options$residualSavedToData <- FALSE
  options$residualColumn <- ""
  options$forecastSave <- ""
  options$forecastLength <- 3L
  options$forecastTable <- options$forecastTimeSeries <- options$forecastTimeSeriesObserved <- TRUE
  options <- utils::modifyList(options, list(...))
  # The bridge imports a fresh spreadsheet: its rows are 1..n, regardless of R
  # row names. Global-filter identities are checked separately with the real
  # preparation and saving helpers below, not simulated through this import.
  rownames(input) <- NULL
  result <- jaspTools::runAnalysis("ARIMATimeSeries", dataset = input,
                                  options = options, view = FALSE)
  expect_identical(result$status, "complete")
  expect_false(isTRUE(result$results$error))
  list(result = result, options = options, dataset = input)
}

arimaPreparationFit <- function(run) {
  fits <- Filter(function(value) inherits(value, "Arima"), run$result$state$other)
  expect_length(fits, 1L)
  fits[[1L]]
}

expectArimaAutoFit <- function(fit, observations, options) {
  expected <- forecast::auto.arima(observations, allowdrift = options$intercept,
                                   allowmean = options$intercept, ic = options$modelSpecificationAutoIc,
                                   seasonal = options$seasonal)
  fields <- c("x", "xreg", "coef", "arma", "loglik", "sigma2", "residuals", "fitted")
  expect_equal(fit[fields], expected[fields], tolerance = 1e-10)
  expected
}

arimaPreparationCoefficients <- function(run) {
  # The public runner decodes result labels back to the supplied column names.
  run$result$results$coefTable$data
}

arimaPreparationForecast <- function(run) {
  rows <- run$result$results$forecastTable$data
  columns <- c("y", "lower80", "upper80", "lower95", "upper95")
  setNames(lapply(columns, function(name) vapply(rows, `[[`, numeric(1L), name)), columns)
}

arimaPreparationForecastPlot <- function(run) {
  id <- run$result$results$forecastPlot$data
  expect_length(id, 1L)
  plot <- run$result$state$figures[[id]]$obj
  expect_s3_class(plot, "ggplot")
  plot
}

expectArimaPreparedLike <- function(actual, reference, expectedY) {
  fit <- arimaPreparationFit(actual)
  expectedFit <- arimaPreparationFit(reference)
  fields <- c("coef", "sigma2", "loglik", "aic", "aicc", "bic", "arma", "residuals", "x", "fitted")
  expect_equal(fit[fields], expectedFit[fields], tolerance = 1e-10)
  expect_equal(as.numeric(fit$x), expectedY, tolerance = 1e-12)
  expect_equal(actual$result$results$modelTable$data,
               reference$result$results$modelTable$data, tolerance = 1e-10)
  expect_equal(arimaPreparationCoefficients(actual), arimaPreparationCoefficients(reference), tolerance = 1e-10)
  expect_equal(actual$result$results$coefTable$schema, reference$result$results$coefTable$schema)
  expect_equal(actual$result$results$coefTable$footnotes, reference$result$results$coefTable$footnotes)
  expect_equal(arimaPreparationForecast(actual), arimaPreparationForecast(reference), tolerance = 1e-10)

  plot <- arimaPreparationForecastPlot(actual)
  referencePlot <- arimaPreparationForecastPlot(reference)
  expect_equal(plot$data$y, referencePlot$data$y, tolerance = 1e-10)
  expect_equal(plot$data$y[seq_along(expectedY)], expectedY, tolerance = 1e-12)
  expect_equal(plot$data$t, seq_len(length(expectedY) + actual$options$forecastLength))
  expect_identical(plot$scales$get_scales("x")$name, "Observation step")
  for (layer in 1:2) {
    expect_equal(plot$layers[[layer]]$data[, c("y", "lower80", "upper80", "lower95", "upper95")],
                 referencePlot$layers[[layer]]$data[, c("y", "lower80", "upper80", "lower95", "upper95")],
                 tolerance = 1e-10)
    expect_equal(plot$layers[[layer]]$data$t, length(expectedY) + seq_len(actual$options$forecastLength))
  }
  expect_identical(vapply(actual$result$results$forecastTable$data, `[[`, "", "t"),
                   as.character(seq_len(actual$options$forecastLength)))
  expect_identical(actual$result$results$forecastTable$schema$fields[[1L]]$title, "Steps ahead")
}

arimaPreparationFixture <- function(n = 48L) {
  k <- seq_len(n)
  data.frame(y = 10 + .6 * sin(k / 5) - .3 * cos(k / 9) + sin(k / 3) + ((k * 7) %% 11) / 20,
             Time = -3 + cumsum(rep(c(.1, .3, .2), length.out = n)),
             x1 = sin(k / 5), x2 = cos(k / 9))
}

test_that("ARIMA orders numeric and irregular date Time before fitting and forecasting", {
  data <- arimaPreparationFixture()
  reference <- arimaPreparationRun(data, time = FALSE)
  permutation <- c(seq(2, 48, 2), seq(1, 47, 2))
  dates <- format(as.Date("2020-01-01") + cumsum(rep(c(1, 3, 7), 16)))
  for (time in list(data$Time, dates)) {
    data$Time <- time
    input <- data[permutation, ]
    rownames(input) <- seq_len(nrow(input))
    actual <- arimaPreparationRun(input)
    expectArimaPreparedLike(actual, reference, data$y)
    note <- paste(unlist(actual$result$results$timeSortingNote, use.names = FALSE), collapse = " ")
    expect_match(note, "sorted by Time", fixed = TRUE)
  }
})

test_that("ARIMA retains internal and trailing missing responses as modeled steps", {
  data <- arimaPreparationFixture()
  data$y[c(7, 19, 47, 48)] <- NA_real_
  input <- data[c(25:48, 1:24), ]
  rownames(input) <- seq_len(nrow(input))
  actual <- arimaPreparationRun(input, p = 0L, d = 1L, intercept = FALSE)
  reference <- arimaPreparationRun(data, time = FALSE, p = 0L, d = 1L, intercept = FALSE)
  expectArimaPreparedLike(actual, reference, data$y)
  fit <- arimaPreparationFit(actual)
  expect_identical(which(is.na(fit$x)), c(7L, 19L, 47L, 48L))
  expected <- forecast::forecast(fit, h = 3L)
  forecast <- arimaPreparationForecast(actual)
  expect_equal(forecast$y, as.numeric(expected$mean), tolerance = 1e-10)
  # In a random walk, the two trailing unobserved steps also increase variance.
  expect_equal(forecast$upper95 - forecast$y,
               stats::qnorm(.975) * sqrt((2 + 1:3) * fit$sigma2), tolerance = 1e-10)
})

test_that("ARIMA uses numeric and date filters after ordering, without adding rows", {
  data <- arimaPreparationFixture()
  permutation <- c(seq(2, 48, 2), seq(1, 47, 2))
  expected <- data[9:38, ]
  reference <- arimaPreparationRun(expected, time = FALSE)
  input <- data[permutation, ]
  rownames(input) <- seq_len(nrow(input))
  actual <- arimaPreparationRun(input, filter = TRUE, filterBy = "time",
                                timeStart = data$Time[9], timeEnd = data$Time[38])
  expectArimaPreparedLike(actual, reference, expected$y)

  dates <- format(as.Date("2020-01-01") + cumsum(rep(c(1, 3, 7), 16)))
  data$Time <- dates
  input <- data[permutation, ]
  rownames(input) <- seq_len(nrow(input))
  actual <- arimaPreparationRun(input, filter = TRUE, filterBy = "date",
                                dateStart = dates[9], dateEnd = dates[38])
  expectArimaPreparedLike(actual, reference, expected$y)
})

test_that("one or two future regressors follow the final filtered row even across a Time tie", {
  data <- arimaPreparationFixture()
  data$Time <- rep(seq(-1.2, -.1, by = .1), each = 4)
  data$y[c(11, 37:48)] <- NA_real_
  # Shuffle whole groups so tied values keep their known relative order. The
  # selected 38 rows stop halfway through a tie; rows 39 and 40 are future rows.
  groups <- c(6, 2, 9, 1, 4, 3, 8, 5, 7)
  permutation <- c(unlist(lapply(groups, function(group) (4 * group - 3):(4 * group))), 37:48)
  input <- data[permutation, ]
  rownames(input) <- as.character(seq(2, 96, 2))
  for (covariates in list("x1", c("x1", "x2"))) {
    actual <- arimaPreparationRun(input, covariates = covariates, filter = TRUE,
                                  filterBy = "row", rowStart = 1L, rowEnd = 38L)
    reference <- arimaPreparationRun(data, time = FALSE, covariates = covariates,
                                     filter = TRUE, filterBy = "row", rowStart = 1L, rowEnd = 38L)
    expectArimaPreparedLike(actual, reference, data$y[1:38])
    fit <- arimaPreparationFit(actual)
    expect_equal(unname(fit$xreg), unname(as.matrix(data[1:38, covariates, drop = FALSE])), tolerance = 1e-12)
    expectedXreg <- as.matrix(data[39:41, covariates, drop = FALSE])
    colnames(expectedXreg) <- colnames(fit$xreg)
    expected <- forecast::forecast(fit, h = 3L, xreg = expectedXreg)
    forecast <- arimaPreparationForecast(actual)
    expect_equal(forecast$y, as.numeric(expected$mean), tolerance = 1e-10)
    expect_equal(forecast$lower95, as.numeric(expected$lower[, "95%"]), tolerance = 1e-10)
    expect_equal(forecast$upper95, as.numeric(expected$upper[, "95%"]), tolerance = 1e-10)
    expect_identical(vapply(arimaPreparationCoefficients(actual), `[[`, "", "coefficients"),
                     c("Intercept", "AR(1)", covariates))
    expect_match(paste(unlist(actual$result$results$timeTiesNote), collapse = " "),
                 "successive steps", fixed = TRUE)

    # The same observations after a global filter have nonconsecutive original
    # spreadsheet identities. The bridge's fresh-data import cannot represent
    # that filter; check its preparation/writeback contract directly, using the
    # genuine runtime fit and collecting only the native column sink.
    options <- utils::modifyList(actual$options, list(rowStart = 2L, rowEnd = 76L))
    prepared <- jaspDescriptives::.tsPrepareData(NULL, input, options, TRUE, covariates = TRUE)
    expect_equal(prepared$data$y, as.numeric(fit$x), tolerance = 1e-12)
    expect_identical(rownames(prepared$data), rownames(input)[match(1:38, permutation)])
    expect_identical(rownames(prepared$raw), rownames(input)[match(1:48, permutation)])
    written <- NULL
    scope <- new.env(parent = asNamespace("jaspTimeSeries"))
    scope$createJaspColumn <- function(columnName, ...) {
      expect_identical(columnName, "savedResiduals")
      column <- new.env(parent = emptyenv())
      column$dependOn <- function(...) invisible(NULL)
      column$setScale <- function(value) { written <<- value; invisible(NULL) }
      column
    }
    saveResiduals <- getFromNamespace(".tsSaveResiduals", "jaspTimeSeries")
    environment(saveResiduals) <- scope
    options$residualSavedToData <- TRUE
    options$residualColumn <- "savedResiduals"
    saveResiduals(prepared$data, prepared$raw, fit, options, new.env(parent = emptyenv()), TRUE, character())
    expectedResiduals <- rep(NA_real_, 96)
    expectedResiduals[2 * match(1:38, permutation)] <- as.numeric(stats::residuals(arimaPreparationFit(reference)))
    expect_equal(written, expectedResiduals, tolerance = 1e-10)
    expect_true(all(is.na(written[c(seq(1, 95, 2), 78:96)])))
  }
})

test_that("ARIMA residual distributions preserve gaps and explain missing residuals", {
  data <- arimaPreparationFixture()
  data$y[c(7, 19, 47, 48)] <- NA_real_
  reference <- arimaPreparationRun(data, time = FALSE)
  referenceFit <- arimaPreparationFit(reference)
  expect_s3_class(referenceFit$residuals, "ts")
  expectedResiduals <- as.numeric(residuals(referenceFit))
  note <- "Missing residuals appear as gaps in the time-series plot and are excluded from the distribution."
  permutation <- c(25:48, 1:24)
  dates <- format(as.Date("2020-01-01") + cumsum(rep(c(1, 3, 7), 16)))

  for (time in list(data$Time, dates)) for (distribution in c("density", "histogram")) {
    data$Time <- time
    input <- data[permutation, ]
    rownames(input) <- seq_len(nrow(input))
    actual <- arimaPreparationRun(input, residualTimeSeries = TRUE,
                                  residualTimeSeriesType = "both",
                                  residualTimeSeriesDistribution = distribution)
    expectArimaPreparedLike(actual, reference, data$y)
    plots <- actual$result$results$residContainer$collection
    expect_match(paste(unlist(plots$residContainer_residualTimeSeriesMissingNote), collapse = " "),
                 note, fixed = TRUE)

    plot <- actual$result$state$figures[[plots$residContainer_residualTimeSeriesPlot$data]]$obj
    if (jaspGraphs::isJaspPlotRecipe(plot))
      plot <- jaspGraphs::materializeJaspPlotRecipe(plot)
    expect_s3_class(plot, "jaspMatrixPlot")
    expect_true("rightPlot" %in% names(plot$subplots))
    main <- plot$subplots$mainPlot
    expect_equal(as.numeric(main$data$y), expectedResiduals, tolerance = 1e-10)
    expect_identical(which(is.na(main$data$y)), c(7L, 19L, 47L, 48L))
    expectedTime <- if (is.numeric(time)) time else as.POSIXct(time, tz = "UTC")
    expect_equal(as.numeric(main$data$x), as.numeric(expectedTime))
    # Missing entries must reach the line layer so it breaks at internal gaps.
    line <- which(vapply(main$layers, function(layer) inherits(layer$geom, "GeomLine"), logical(1L)))
    expect_length(line, 1L)
    lineData <- ggplot2::ggplot_build(main)$data[[line]]
    expect_identical(which(is.na(lineData$y)), c(7L, 19L, 47L, 48L))
  }
})

test_that("ARIMA omits the missing-residual note when it does not apply", {
  data <- arimaPreparationFixture()
  complete <- arimaPreparationRun(data, residualTimeSeries = TRUE,
                                  residualTimeSeriesDistribution = "density")
  expect_null(complete$result$results$residContainer$collection$residContainer_residualTimeSeriesMissingNote)

  data$y[c(7, 19)] <- NA_real_
  noDistribution <- arimaPreparationRun(data, residualTimeSeries = TRUE,
                                        residualTimeSeriesDistribution = "none")
  expect_null(noDistribution$result$results$residContainer$collection$residContainer_residualTimeSeriesMissingNote)
  noPlot <- arimaPreparationRun(data, residualTimeSeries = FALSE,
                                residualTimeSeriesDistribution = "density")
  expect_null(noPlot$result$results$residContainer$collection$residContainer_residualTimeSeriesMissingNote)
})

test_that("automatic ARIMA completes with leading missing responses and no residual plots", {
  data <- arimaPreparationFixture(80L)
  data$y[1:2] <- NA_real_
  actual <- arimaPreparationRun(data, time = FALSE, modelSpecification = "auto")
  fit <- arimaPreparationFit(actual)
  observations <- stats::ts(data$y)
  expect_equal(jaspTimeSeries:::.tsArimaObservationSeries(fit), observations)
  independent <- expectArimaAutoFit(fit, observations, actual$options)
  expect_length(stats::residuals(fit), 78L)
  expect_null(actual$result$results$residContainer$collection$residContainer_residualTimeSeriesPlot)
  expected <- forecast::forecast(independent, h = 3L)
  forecasts <- arimaPreparationForecast(actual)
  expect_equal(forecasts$y, as.numeric(expected$mean), tolerance = 1e-10)
  expect_equal(forecasts$lower95, as.numeric(expected$lower[, "95%"]), tolerance = 1e-10)
  expect_equal(forecasts$upper95, as.numeric(expected$upper[, "95%"]), tolerance = 1e-10)
  plot <- arimaPreparationForecastPlot(actual)
  expect_equal(plot$data$y[1:80], data$y)
  expect_equal(plot$data$t, 1:83)
})

test_that("automatic ARIMA aligns residual plots and saved rows after ordering and filtering", {
  data <- arimaPreparationFixture(88L)
  # The selected 80 rows have 40 leading NAs: recycling a shortened vector
  # would silently succeed, so checking only analysis completion is insufficient.
  selected <- 5:84
  data$y[c(5:44, 64, 83:84)] <- NA_real_
  permutation <- c(seq(2, 88, 2), seq(1, 87, 2))
  input <- data[permutation, ]
  rownames(input) <- as.character(seq(2, 176, 2))
  actual <- arimaPreparationRun(input, modelSpecification = "auto", filter = TRUE,
    filterBy = "time", timeStart = data$Time[5], timeEnd = data$Time[84],
    residualTimeSeries = TRUE, residualTimeSeriesType = "both",
    residualTimeSeriesDistribution = "histogram")
  fit <- arimaPreparationFit(actual)
  before <- serialize(fit, NULL)
  observations <- stats::ts(data$y[selected])
  expect_equal(jaspTimeSeries:::.tsArimaObservationSeries(fit), observations)
  independent <- expectArimaAutoFit(fit, observations, actual$options)
  expect_length(stats::residuals(fit), 40L)
  aligned <- stats::ts.union(observed = observations, fitted = stats::fitted(independent))
  expectedResiduals <- as.numeric(aligned[, "observed"] - aligned[, "fitted"])
  expect_length(expectedResiduals, length(selected))
  expect_identical(which(is.na(expectedResiduals)), which(is.na(data$y[selected])))

  plots <- actual$result$results$residContainer$collection
  plot <- actual$result$state$figures[[plots$residContainer_residualTimeSeriesPlot$data]]$obj
  if (jaspGraphs::isJaspPlotRecipe(plot))
    plot <- jaspGraphs::materializeJaspPlotRecipe(plot)
  expect_s3_class(plot, "jaspMatrixPlot")
  main <- plot$subplots$mainPlot
  expect_equal(as.numeric(main$data$y), expectedResiduals, tolerance = 1e-10)
  expect_equal(as.numeric(main$data$x), data$Time[selected])
  line <- which(vapply(main$layers, function(layer) inherits(layer$geom, "GeomLine"), logical(1L)))
  expect_length(line, 1L)
  lineData <- ggplot2::ggplot_build(main)$data[[line]]
  expect_identical(which(is.na(lineData$y)), which(is.na(expectedResiduals)))
  expect_match(paste(unlist(plots$residContainer_residualTimeSeriesMissingNote), collapse = " "),
               "Missing residuals appear as gaps", fixed = TRUE)

  # Keep the separate global-filter writeback check: imported bridge data have
  # consecutive row IDs, whereas this direct fixture retains skipped rows.
  prepared <- jaspDescriptives::.tsPrepareData(NULL, input, actual$options, TRUE, covariates = TRUE)
  expectedRows <- 2L * match(selected, permutation)
  expect_identical(rownames(prepared$data), as.character(expectedRows))
  written <- NULL
  scope <- new.env(parent = asNamespace("jaspTimeSeries"))
  scope$createJaspColumn <- function(columnName, ...) {
    expect_identical(columnName, "savedResiduals")
    column <- new.env(parent = emptyenv())
    column$dependOn <- function(...) invisible(NULL)
    column$setScale <- function(value) { written <<- value; invisible(NULL) }
    column
  }
  saveResiduals <- getFromNamespace(".tsSaveResiduals", "jaspTimeSeries")
  environment(saveResiduals) <- scope
  options <- actual$options
  options$residualSavedToData <- TRUE
  options$residualColumn <- "savedResiduals"
  saveResiduals(prepared$data, prepared$raw, fit, options, new.env(parent = emptyenv()), TRUE, character())
  expectedColumn <- rep(NA_real_, 176L)
  expectedColumn[expectedRows] <- expectedResiduals
  expect_equal(written, expectedColumn, tolerance = 1e-10)
  expect_true(all(is.na(written[setdiff(seq_along(written), expectedRows)])))

  expectedForecast <- forecast::forecast(independent, h = 3L)
  forecasts <- arimaPreparationForecast(actual)
  expect_equal(forecasts$y, as.numeric(expectedForecast$mean), tolerance = 1e-10)
  expect_equal(forecasts$upper95, as.numeric(expectedForecast$upper[, "95%"]), tolerance = 1e-10)
  forecastPlot <- arimaPreparationForecastPlot(actual)
  expect_equal(forecastPlot$data$t, 1:83)
  expect_equal(forecastPlot$data$y[1:80], data$y[selected])
  expect_identical(serialize(fit, NULL), before)
})

test_that("ARIMA residual policies are independent and preserve model forecasts", {
  data <- arimaPreparationFixture()
  data$y[c(1L, 2L, 25L, 48L)] <- NA_real_
  reference <- arimaPreparationRun(data, time = FALSE)
  residuals <- getFromNamespace(".tsResiduals", "jaspTimeSeries")(arimaPreparationFit(reference))
  selected <- list(listwise = residuals[!is.na(residuals)], longest = residuals[3:24])
  for (acfPolicy in c("listwise", "longest")) {
    ljungPolicy <- if (acfPolicy == "listwise") "longest" else "listwise"
    actual <- arimaPreparationRun(data, residualAcf = TRUE, residualLjungBox = TRUE,
      residualMaxLag = 3L, residualAcfNaAction = acfPolicy, residualLjungBoxNaAction = ljungPolicy)
    expectArimaPreparedLike(actual, reference, data$y)
    plots <- actual$result$results$residContainer$collection
    expect_identical(plots$residContainer_residualACFPlot$status, "complete")
    expect_identical(plots$residContainer_ljungPlot$status, "complete")
    acf <- actual$result$state$figures[[plots$residContainer_residualACFPlot$data]]$obj
    layer <- Filter(function(layer) inherits(layer$geom, "GeomLinerange"), acf$layers)[[1L]]
    expect_equal(layer$data$acf,
      as.numeric(stats::acf(selected[[acfPolicy]], plot = FALSE, lag.max = 3L)$acf)[-1L], tolerance = 1e-10)
    ljung <- actual$result$state$figures[[plots$residContainer_ljungPlot$data]]$obj
    expected <- vapply(2:3, function(lag) stats::Box.test(selected[[ljungPolicy]], lag, type = "Ljung-Box", fitdf = 1L)$p.value, numeric(1L))
    expect_equal(ggplot2::ggplot_build(ljung)$data[[2L]]$y, expected, tolerance = 1e-10)
    expect_match(paste(unlist(plots$residContainer_residualAcfMissingNote), collapse = " "),
      if (acfPolicy == "listwise") "44 of 48" else "steps 3 to 24", fixed = TRUE)
    expect_match(paste(unlist(plots$residContainer_residualLjungBoxMissingNote), collapse = " "),
      if (ljungPolicy == "listwise") "44 of 48" else "steps 3 to 24", fixed = TRUE)
  }
})

test_that("ARIMA unusable Ljung-Box lags fail locally without changing model forecasts", {
  data <- arimaPreparationFixture()
  data$y[c(1L, 2L, 25L, 48L)] <- NA_real_
  reference <- arimaPreparationRun(data, time = FALSE)
  actual <- arimaPreparationRun(data, residualAcf = TRUE, residualLjungBox = TRUE,
    residualMaxLag = 22L, residualAcfNaAction = "listwise", residualLjungBoxNaAction = "longest")
  expectArimaPreparedLike(actual, reference, data$y)
  plots <- actual$result$results$residContainer$collection
  expect_identical(plots$residContainer_residualACFPlot$status, "complete")
  expect_match(paste(unlist(plots$residContainer_residualAcfMissingNote), collapse = " "), "44 of 48", fixed = TRUE)
  expect_match(paste(unlist(plots$residContainer_ljungPlot), collapse = " "),
    "maximum lag must be positive and smaller than the number of selected observations (22)", fixed = TRUE)
  expect_null(plots$residContainer_residualLjungBoxMissingNote)
})

test_that("ARIMA defaults omit missing residuals only for diagnostics and report the gaps", {
  data <- arimaPreparationFixture()
  data$y[c(1L, 2L, 25L, 48L)] <- NA_real_
  permutation <- c(seq(2L, 48L, 2L), seq(1L, 47L, 2L))
  input <- data[permutation, ]
  before <- serialize(input, NULL)
  reference <- arimaPreparationRun(data, time = FALSE)
  actual <- arimaPreparationRun(input, residualAcf = TRUE, residualLjungBox = TRUE, residualMaxLag = 3L)
  expect_identical(actual$options$residualAcfNaAction, "listwise")
  expect_identical(actual$options$residualLjungBoxNaAction, "listwise")
  expectArimaPreparedLike(actual, reference, data$y)
  fit <- arimaPreparationFit(actual)
  residuals <- getFromNamespace(".tsResiduals", "jaspTimeSeries")(fit)
  retained <- residuals[!is.na(residuals)]
  plots <- actual$result$results$residContainer$collection
  acfOutput <- plots$residContainer_residualACFPlot
  ljungOutput <- plots$residContainer_ljungPlot
  expect_identical(acfOutput$status, "complete")
  expect_identical(ljungOutput$status, "complete")
  acf <- actual$result$state$figures[[acfOutput$data]]$obj
  layer <- Filter(function(layer) inherits(layer$geom, "GeomLinerange"), acf$layers)[[1L]]
  expect_equal(layer$data$acf,
    as.numeric(stats::acf(retained, plot = FALSE, lag.max = 3L)$acf)[-1L], tolerance = 1e-10)
  ljung <- actual$result$state$figures[[ljungOutput$data]]$obj
  expected <- vapply(2:3, function(lag) stats::Box.test(retained, lag, type = "Ljung-Box", fitdf = 1L)$p.value, numeric(1L))
  expect_equal(ggplot2::ggplot_build(ljung)$data[[2L]]$y, expected, tolerance = 1e-10)
  for (note in list(plots$residContainer_residualAcfMissingNote,
                   plots$residContainer_residualLjungBoxMissingNote)) {
    text <- paste(unlist(note), collapse = " ")
    expect_match(text, "44 of 48", fixed = TRUE)
    expect_match(text, "consecutive time steps", fixed = TRUE)
    expect_match(text, "internal gaps are ignored", fixed = TRUE)
  }
  containerMeta <- Filter(function(item) identical(item$name, "residContainer"), actual$result$results$.meta)
  expect_length(containerMeta, 1L)
  order <- vapply(containerMeta[[1L]]$meta, `[[`, "", "name")
  expect_true(all(c("residContainer_residualACFPlot", "residContainer_residualAcfMissingNote",
                    "residContainer_ljungPlot", "residContainer_residualLjungBoxMissingNote") %in% order))
  expect_equal(match("residContainer_residualAcfMissingNote", order), match("residContainer_residualACFPlot", order) + 1L)
  expect_equal(match("residContainer_residualLjungBoxMissingNote", order), match("residContainer_ljungPlot", order) + 1L)
  expect_identical(serialize(input, NULL), before)
})

# Localization contract: real production functions with plain R output collectors.
test_that("ARIMA drift coefficient labels reach the translator", {
  fit <- forecast::Arima(c(3, 4, 2, 5, 6, 4, 7, 5, 8, 9),
                        order = c(0, 1, 0), include.drift = TRUE)
  table <- new.env(parent = emptyenv())
  table$rows <- NULL
  table$dependOn <- function(...) invisible(NULL)
  table$addColumnInfo <- function(...) invisible(NULL)
  table$addFootnote <- function(...) invisible(NULL)
  table$addRows <- function(rows, ...) table$rows <- rbind(table$rows, rows)
  builder <- getFromNamespace(".tsCreateTableCoefficients", "jaspTimeSeries")
  scope <- new.env(parent = environment(builder))
  scope$createJaspTable <- function(...) table
  scope$gettext <- function(message, ...) if (message == "Drift") "i18n drift" else message
  environment(builder) <- scope
  builder(new.env(parent = emptyenv()), fit, NULL,
          list(intercept = TRUE, covariates = character()), TRUE, 1L, character())
  expect_identical(table$rows$coefficients, "i18n drift")
  expect_equal(table$rows$estimate, unname(fit$coef))
  expect_equal(table$rows$SE, unname(sqrt(diag(fit$var.coef))))
})

test_that("ARIMA forecast limits use a whole covariate-data translation", {
  forecast <- getFromNamespace(".tsForecasts", "jaspTimeSeries")
  scope <- new.env(parent = environment(forecast))
  scope$.quitAnalysis <- function(message) stop(message, call. = FALSE)
  scope$gettextf <- function(format, ...) {
    if (format == "Not enough observations in the covariate data. The maximum number of forecasts is %s.")
      format <- "i18n forecast maximum %s"
    sprintf(format, ...)
  }
  environment(forecast) <- scope
  for (columns in 1:2) for (available in 1:2) {
    raw <- data.frame(y = seq_len(10L + available), t = seq_len(10L + available))
    for (column in seq_len(columns)) raw[[paste0("xreg", column)]] <- raw$t + column
    options <- list(time = "", covariates = paste0("x", seq_len(columns)),
                    forecastLength = available + 1L)
    actual <- tryCatch({
      forecast(NULL, raw[seq_len(10L), , drop = FALSE], raw, options,
               new.env(parent = emptyenv()), TRUE)
      NULL
    }, error = function(error) conditionMessage(error))
    expect_identical(actual, paste("i18n forecast maximum", available))
  }
})
