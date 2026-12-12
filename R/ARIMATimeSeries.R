#
# Copyright (C) 2013-2018 University of Amsterdam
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

#' @export
ARIMATimeSeriesInternal <- function(jaspResults, dataset, options) {
  ready <- options[["dependent"]] != ""

  prepared <- .tsPrepareData(jaspResults, dataset, options, ready, covariates = TRUE)
  datasetRaw <- prepared$raw
  dataset <- prepared$data
  ready <- ready && nrow(dataset) > 0L

  .tsArimaResults(jaspResults, dataset, options, ready, dependencies = c(.tsArimaDependencies(), .tsDataDependencies()))
  fit <- jaspResults[["arimaResult"]]$object

  .tsTimeSeriesPlot(jaspResults, dataset, options, ready, position = 1, dependencies = c(.tsDataDependencies(), "timeSeriesPlot", "timeSeriesPlotType", "timeSeriesPlotDistribution"))

  .tsCreateTableModel(jaspResults, fit, dataset, options, ready, position = 3, dependencies = c(.tsArimaDependencies(), .tsDataDependencies()))

  .tsCreateTableCoefficients(jaspResults, fit, dataset, options, ready, position = 4, dependencies = c(.tsArimaDependencies(), .tsDataDependencies()))

  .tsResidualDiagnostics(jaspResults, fit, dataset, options, ready, position = 5, dependencies = c(.tsArimaDependencies(), .tsDataDependencies()))

  .tsSaveResiduals(dataset, datasetRaw, fit, options, jaspResults, ready, dependencies = c(.tsArimaDependencies(), .tsDataDependencies(), "residualColumn", "residualSavedToData"))

  .tsCreateTableForecasts(jaspResults, fit, dataset, datasetRaw, options, ready, position = 7, dependencies = c(.tsArimaDependencies(), .tsDataDependencies(), "forecast", "forecastLength"))

  .tsForecastPlot(jaspResults, fit, dataset, datasetRaw, options, ready, position = 6, dependencies = c(.tsArimaDependencies(), .tsDataDependencies(), "forecast", "forecastTimeSeries", "forecastTimeSeriesObserved", "forecastTimeSeriesType", "forecastLength"))

  .tsSaveForecasts(jaspResults, fit, dataset, datasetRaw, options, ready)
}

# dependencies
.tsDataDependencies <- function() {
  return(c(
    "dependent", "time", "covariates",
    "filter", "filterBy", "rowStart", "rowEnd", "timeStart", "timeEnd", "dateStart", "dateEnd"
  ))
}

.tsArimaDependencies <- function() {
  return(c(
    "modelSpecification", "modelSpecificationAutoIc", "intercept",
    "p", "d", "q",
    "seasonal", "periodSpecification", "m", "P", "D", "Q"
  ))
}

.tsTimeSeriesPlot <- function(jaspResults, dataset, options, ready, position, dependencies) {
  if (!options[["timeSeriesPlot"]]) {
    return()
  }

  if (is.null(jaspResults[["timeSeriesPlot"]])) {
    plot <- createJaspPlot(title = gettext("Observed Time Series Plot"), width = 660)
    plot$dependOn(dependencies)
    plot$position <- position

    jaspResults[["timeSeriesPlot"]] <- plot

    if (!ready) {
      return()
    }

    .tsFillTimeSeriesPlot(plot, dataset, options, type = options[["timeSeriesPlotType"]], distribution = options[["timeSeriesPlotDistribution"]])
  }
}

.tsArimaResults <- function(jaspResults, dataset, options, ready, dependencies) {
  if (!is.null(jaspResults[["arimaResult"]])) {
    return()
  }

  if (ready) {
    period <- .tsArimaSeasonalPeriod(dataset$y, options)
    seasonal <- period$seasonal
    m <- period$m
    if (seasonal) {
      P <- options[["P"]]
      D <- options[["D"]]
      Q <- options[["Q"]]
    } else {
      P <- D <- Q <- 0
    }
    y <- ts(dataset$y, frequency = m)
    seasonOrder <- list(order = c(P, D, Q), period = m)

    xreg <- NULL
    if (length(options[["covariates"]]) > 0) {
      covariates <- dataset[, grepl("xreg", names(dataset)), drop = FALSE]
      xreg <- as.matrix(covariates)
    }

    if (options[["modelSpecification"]] == "custom") {
      fit <- try(forecast::Arima(
        y,
        include.constant = options[["intercept"]],
        order = c(options[["p"]], options[["d"]], options[["q"]]),
        xreg = xreg,
        seasonal = seasonOrder
      ))
    }

    if (options[["modelSpecification"]] == "auto") {
      fit <- try(forecast::auto.arima(
        y,
        allowdrift = options[["intercept"]],
        allowmean = options[["intercept"]],
        ic = options[["modelSpecificationAutoIc"]],
        xreg = xreg,
        seasonal = seasonal
      ))
    }

    if (jaspBase::isTryError(fit)) .quitAnalysis(gettext("The ARIMA model could not be fit."))

    if (options[["modelSpecification"]] == "auto") {
      observed <- .tsArimaObservationSeries(fit, y)
      if (length(observed) > length(fit$x))
        attr(fit, "tsArimaObservationSeries") <- observed
    }

    attr(fit, "tsSeasonalNote") <- period$note
    jaspResults[["arimaResult"]] <- createJaspState(fit)
    jaspResults[["arimaResult"]]$dependOn(dependencies)
  }
}

.tsArimaObservationSeries <- function(fit, original = NULL) {
  x <- fit$x
  if (is.null(original)) {
    observed <- attr(fit, "tsArimaObservationSeries", exact = TRUE)
    return(if (is.null(observed)) x else observed)
  }

  # forecast 9.1.0 stores the trimmed input. Keep it intact for forecasting drift.
  dropped <- length(original) - length(x)
  if (dropped <= 0L || !stats::is.ts(original) || !stats::is.ts(x) ||
      is.na(x[1L]) || !all(is.na(original[seq_len(dropped)])))
    return(x)

  originalSpan <- stats::tsp(original)
  fittedSpan <- stats::tsp(x)
  expectedLimits <- originalSpan[1:2] + c(dropped / originalSpan[3L], 0)
  suffix <- seq.int(dropped + 1L, length(original))
  if (fittedSpan[3L] == originalSpan[3L] &&
      isTRUE(all.equal(fittedSpan[1:2], expectedLimits, tolerance = 8 * .Machine$double.eps)) &&
      identical(as.numeric(x), as.numeric(original[suffix])))
    return(original)
  x
}

# A seasonal period of 1 makes every seasonal lag equal the nonseasonal lag, so
# the series has no seasonal pattern. Seasonal AR, MA or differencing terms
# would duplicate the nonseasonal lag-1 terms: AR and MA terms are not
# identified alongside p and q, and forecast reports such fits under p, d and q
# only. A Manual model with seasonal orders above 0 therefore needs a period of
# at least 2. Otherwise (Best fitting, whose auto.arima ignores seasonality at
# frequency 1, or seasonal orders of 0) the identical nonseasonal model is
# fitted with a note, as when no dominant period is found.
.tsArimaSeasonalPeriod <- function(y, options) {
  if (!options[["seasonal"]])
    return(list(seasonal = FALSE, m = 1, note = NULL))

  if (options[["periodSpecification"]] == "dominant") {
    m <- forecast::findfrequency(y)
    if (m < 2)
      return(list(seasonal = FALSE, m = 1,
                  note = gettext("No dominant seasonal period was found in the data, so a nonseasonal model was fitted.")))
    return(list(seasonal = TRUE, m = m, note = gettextf("Seasonal period: %i (dominant period).", as.integer(m))))
  }

  m <- options[["m"]]
  if (m >= 2)
    return(list(seasonal = TRUE, m = m, note = NULL))

  seasonalOrders <- options[["P"]] + options[["D"]] + options[["Q"]]
  if (options[["modelSpecification"]] == "custom" && seasonalOrders > 0)
    .quitAnalysis(gettext("The seasonal period must be at least 2 when a seasonal order (P, D or Q) is larger than 0. With a period of 1, the seasonal terms repeat the nonseasonal lag-1 terms and cannot be estimated or reported separately. Set the period to the number of observations per cycle (e.g., 12 for monthly data with a yearly cycle), set the seasonal orders to 0, or disable seasonal components."))
  list(seasonal = FALSE, m = 1,
       note = gettext("A seasonal period of 1 has no seasonal pattern, so a nonseasonal model was fitted."))
}

.tsCreateTableModel <- function(jaspResults, fit, dataset, options, ready, position, dependencies) {
  if (!is.null(jaspResults[["modelTable"]])) {
    return()
  }

  table <- createJaspTable(gettext(gettext("Model Summary")))
  table$dependOn(dependencies)
  table$position <- position
  table$showSpecifiedColumnsOnly <- TRUE

  table$addColumnInfo(name = "sigma", title = "\u03C3\u00B2", type = "number")
  table$addColumnInfo(name = "ll", title = gettext("Log-Likelihood"), type = "number")
  table$addColumnInfo(name = "aicc", title = gettext("AICc"), type = "number")
  table$addColumnInfo(name = "aic", title = gettext("AIC"), type = "number")
  table$addColumnInfo(name = "bic", title = gettext("BIC"), type = "number")

  jaspResults[["modelTable"]] <- table

  # Check if ready
  if (ready) {
    rows <- data.frame(
      sigma = fit$sigma2,
      ll = fit$loglik,
      aicc = fit$aicc,
      aic = fit$aic,
      bic = fit$bic
    )
    row.names(rows) <- paste0("row", 1)
    table$addRows(rows)

    seasonalNote <- attr(fit, "tsSeasonalNote")
    if (!is.null(seasonalNote))
      table$addFootnote(seasonalNote)
  }
}

.tsCreateTableCoefficients <- function(jaspResults, fit, dataset, options, ready, position, dependencies) {
  if (!is.null(jaspResults[["coefTable"]])) {
    return()
  }

  coefTable <- createJaspTable(gettext("Coefficients"))
  coefTable$dependOn(dependencies)
  coefTable$position <- position
  coefTable$showSpecifiedColumnsOnly <- TRUE

  coefTable$addColumnInfo(name = "coefficients", title = "", type = "string")
  coefTable$addColumnInfo(name = "estimate", title = gettext("Estimate"), type = "number")
  coefTable$addColumnInfo(name = "SE", title = gettext("Standard Error"), type = "number")
  coefTable$addColumnInfo(name = "t", title = gettext("t"), type = "number")
  coefTable$addColumnInfo(name = "p", title = gettext("p"), type = "pvalue")
  overtitle <- gettextf("%s%% CI", 100 * .95)
  coefTable$addColumnInfo(name = "lower", title = gettext("Lower"), type = "number", overtitle = overtitle)
  coefTable$addColumnInfo(name = "upper", title = gettext("Upper"), type = "number", overtitle = overtitle)

  jaspResults[["coefTable"]] <- coefTable

  # Check if ready
  if (ready) {
    # fit$arma order
    # p q P Q f d D
    # f is frequency (or period) of time series
    p <- fit$arma[1]
    d <- fit$arma[6]
    q <- fit$arma[2]
    P <- fit$arma[3]
    D <- fit$arma[7]
    Q <- fit$arma[4]
    m <- fit$arma[5]

    if (P >= 1 | D >= 1 | Q >= 1) {
      coefTable$addFootnote(gettextf("An ARIMA(%1$s, %2$s, %3$s)(%4$s, %5$s, %6$s)[%7$s] model was fitted.", p, d, q, P, D, Q, m))
    } else {
      coefTable$addFootnote(gettextf("An ARIMA(%1$s, %2$s, %3$s) model was fitted.", p, d, q))
    }

    if (length(fit$coef) == 0L) {
      coefTable$addFootnote(gettext("The selected model has no coefficients to report. Only the residual variance is estimated; it is shown in the model summary."))
      return()
    }

    estimate <- fit$coef
    SE <- sqrt(diag(fit$var.coef))
    t <- fit$coef / SE
    df <- fit$nobs - length(estimate)
    p.val <- 2 * (1 - stats::pt(abs(t), df))
    me <- stats::qt(.95 / 2 + 0.5, df = df) * SE
    lower <- estimate - me
    upper <- estimate + me
    coefficients <- character()
    group <- logical()

    # if intercept and/or drift is in included
    hasIntercept <- any(names(fit$coef) == "intercept")
    hasDrift <- any(names(fit$coef) == "drift")
    if (hasIntercept | hasDrift) {
      if (options[["intercept"]] && hasIntercept) {
        group <- TRUE
        coefficients <- gettext("Intercept")

        # I want the intercept to be the first row...
        idxInt <- which(names(estimate) == "intercept")
        idxNotInt <- which(names(estimate) != "intercept")
        idx <- c(idxInt, idxNotInt)
      }

      if (hasDrift) {
        coefficients <- c(coefficients, "Drift")
        group <- c(group, TRUE)

        # Drift should be on the second row if intercept, otherwise first row
        idxDrift <- which(names(estimate) == "drift")
        idxNotDrift <- which(names(estimate) != "drift")
        idx <- c(idxDrift, idxNotDrift)

        if (hasIntercept) {
          idxNotDrift <- which(names(estimate) != "drift" & names(estimate) != "intercept")
          idx <- c(idxInt, idxDrift, idxNotDrift)
        }
      }
      estimate <- estimate[idx]
      SE <- SE[idx]
      t <- t[idx]
      p.val <- p.val[idx]
      lower <- lower[idx]
      upper <- upper[idx]
    }

    # add coefficients to table
    if (p >= 1) {
      ar <- gettextf("AR(%1$i)", 1:p)
      coefficients <- c(coefficients, ar)
      group <- c(group, TRUE, rep(FALSE, p - 1))
    }

    if (q >= 1) {
      ma <- gettextf("MA(%1$i)", 1:q)
      coefficients <- c(coefficients, ma)
      group <- c(group, TRUE, rep(FALSE, q - 1))
    }

    if (P >= 1) {
      sar <- gettextf("seasonal AR(%1$i)", 1:P)
      coefficients <- c(coefficients, sar)
      group <- c(group, TRUE, rep(FALSE, P - 1))
    }

    if (Q >= 1) {
      sma <- gettextf("seasonal MA(%1$i)", 1:Q)
      coefficients <- c(coefficients, sma)
      group <- c(group, TRUE, rep(FALSE, Q - 1))
    }

    if (length(options[["covariates"]]) > 0) {
      xreg <- options[["covariates"]]
      coefficients <- c(coefficients, xreg)
      group <- c(group, TRUE, rep(FALSE, length(xreg) - 1))
    }

    rows <- data.frame(
      coefficients = coefficients,
      estimate = estimate,
      SE = SE,
      t = t,
      p = p.val,
      lower = lower,
      upper = upper,
      .isNewGroup = group
    )
    row.names(rows) <- paste0("row", 1:length(coefficients))
    coefTable$addRows(rows)
  }
}

.tsResiduals <- function(fit, original = NULL) {
  observed <- .tsArimaObservationSeries(fit, original)
  res <- stats::residuals(fit)
  out <- rep(NA_real_, length(observed))
  first <- round((stats::tsp(res)[1L] - stats::tsp(observed)[1L]) * stats::frequency(observed)) + 1L
  out[first - 1L + seq_along(res)] <- as.numeric(res)
  out
}

.tsResidualDiagnostics <- function(jaspResults, fit, dataset, options, ready, position, dependencies) {
  residContainer <- createJaspContainer(title = gettext("Residual Diagnostics Plots"))
  residContainer$dependOn(dependencies)
  jaspResults[["residContainer"]] <- residContainer
  jaspResults[["residContainer"]]$position <- position

  if (!ready) {
    return()
  }

  dataset$y <- .tsResiduals(fit)

  if (is.null(residContainer[["residualTimeSeriesPlot"]]) && options[["residualTimeSeries"]]) {
    residualTimeSeriesPlot <- createJaspPlot(title = gettext("Time Series Plot"), width = 660)
    residualTimeSeriesPlot$dependOn(c("residualTimeSeries", "residualTimeSeriesType", "residualTimeSeriesDistribution"))
    residualTimeSeriesPlot$position <- 1
    residContainer[["residualTimeSeriesPlot"]] <- residualTimeSeriesPlot

    if (!ready) {
      return()
    }

    .tsFillTimeSeriesPlot(residualTimeSeriesPlot, dataset, options, type = options[["residualTimeSeriesType"]], distribution = options[["residualTimeSeriesDistribution"]], yName = gettext("Residuals"))

    if (anyNA(dataset$y) && options[["residualTimeSeriesDistribution"]] %in% c("density", "histogram")) {
      residContainer[["residualTimeSeriesMissingNote"]] <- createJaspHtml(
        text = gettext("Missing residuals appear as gaps in the time-series plot and are excluded from the distribution."),
        dependencies = c("residualTimeSeries", "residualTimeSeriesType", "residualTimeSeriesDistribution"), position = 1)
    }
  }

  if (is.null(residContainer[["residualACFPlot"]]) && options[["residualAcf"]]) {
    residualACFPlot <- createJaspPlot(title = gettext("Autocorrelation Function Plot"))
    acfDependencies <- c("residualAcf", "residualAcfCi", "residualAcfCiLevel", "residualAcfZeroLag", "residualMaxLag", "residualAcfNaAction")
    residualACFPlot$dependOn(acfDependencies)
    residualACFPlot$position <- 2
    residContainer[["residualACFPlot"]] <- residualACFPlot

    if (!ready) {
      return()
    }

    note <- .tsFillACF(residualACFPlot,
      type = "ACF", dataset, options,
      zeroLag = options[["residualAcfZeroLag"]], maxLag = options[["residualMaxLag"]],
      ci = options[["residualAcfCi"]], ciValue = options[["residualAcfCiLevel"]],
      ciType = "whiteNoise", missingValues = options[["residualAcfNaAction"]]
    )
    if (!is.null(note))
      residContainer[["residualAcfMissingNote"]] <- createJaspHtml(text = note, dependencies = acfDependencies, position = 2.1)
  }

  if (is.null(residContainer[["residualQQPlot"]]) && options[["residualQQ"]]) {
    residualQQPlot <- createJaspPlot(title = gettext("Q-Q Plot"))
    residualQQPlot$dependOn("residualQQ")
    residualQQPlot$position <- 4
    residContainer[["residualQQPlot"]] <- residualQQPlot

    if (!ready) {
      return()
    }

    residualQQPlot$plotObject <- jaspGraphs::plotQQnorm(stats::na.omit(as.numeric(dataset$y)), ablineColor = "darkred")
  }

  if (is.null(residContainer[["ljungPlot"]]) && options[["residualLjungBox"]]) {
    ljungPlot <- createJaspPlot(title = gettext("Ljung-Box Plot"))
    ljungDependencies <- c("residualLjungBox", "residualMaxLag", "ljungBoxSignificanceLevel", "residualLjungBoxNaAction")
    ljungPlot$dependOn(ljungDependencies)
    ljungPlot$position <- 3
    residContainer[["ljungPlot"]] <- ljungPlot

    if (!ready) {
      return()
    }

    # Residuals of a fitted ARMA(p, q) lose p + q degrees of freedom (Box.test's
    # documented fitdf convention). Seasonal ARMA and regression coefficients are
    # not subtracted. arimaorder() reports the fitted model's orders by name, so
    # automatic selection uses the orders that were actually chosen.
    fittedOrder <- forecast::arimaorder(fit)
    note <- .tsFillLjungBoxPlot(ljungPlot, dataset, options, fitdf = sum(fittedOrder[c("p", "q")]))
    if (!is.null(note))
      residContainer[["residualLjungBoxMissingNote"]] <- createJaspHtml(text = note, dependencies = ljungDependencies, position = 3.1)
  }
}

.tsSaveResiduals <- function(dataset, datasetRaw, fit, options, jaspResults, ready, dependencies) {
  # append residuals to spreadsheet
  if (options[["residualSavedToData"]] && is.null(jaspResults[["residualColumn"]]) && options[["residualColumn"]] != "" && ready) {
    residualColumn <- rep(NA, max(as.numeric(rownames(datasetRaw))))
    matchRows <- match(rownames(datasetRaw), rownames(dataset))
    residualColumn[as.numeric(rownames(datasetRaw))] <- .tsResiduals(fit)[matchRows]
    jaspResults[["residualColumn"]] <- createJaspColumn(columnName = options[["residualColumn"]])
    jaspResults[["residualColumn"]]$dependOn(options = dependencies)
    jaspResults[["residualColumn"]]$setScale(residualColumn)
  }
}

.tsFillLjungBoxPlot <- function(ljungPlot, dataset, options, fitdf = 0L) {
  prepared <- .tsCompleteSeries(dataset$y, options[["residualLjungBoxNaAction"]])
  if (!is.null(prepared$error)) {
    ljungPlot$setError(prepared$error)
    return(invisible(NULL))
  }
  maxLag <- options[["residualMaxLag"]]
  if (length(maxLag) != 1L || !is.finite(maxLag) || maxLag < 1L || maxLag >= length(prepared$y)) {
    ljungPlot$setError(gettextf("The maximum lag must be positive and smaller than the number of selected observations (%s).", length(prepared$y)))
    return(invisible(NULL))
  }
  # With fitdf estimated coefficients, the test at lag h has h - fitdf degrees of
  # freedom, so it exists only for lags above fitdf.
  if (maxLag <= fitdf) {
    ljungPlot$setError(gettextf("The Ljung-Box test needs a maximum lag larger than the number of estimated AR and MA coefficients (%1$i).", as.integer(fitdf)))
    return(invisible(NULL))
  }
  nLags <- seq_len(maxLag)
  testedLags <- nLags[nLags > fitdf]
  pValues <- try(vapply(testedLags, function(i) stats::Box.test(prepared$y, i, type = "Ljung-Box", fitdf = fitdf)$p.value, numeric(1L)), silent = TRUE)
  if (inherits(pValues, "try-error") || any(!is.finite(pValues))) {
    ljungPlot$setError(gettext("The Ljung-Box test failed for the selected observations."))
    return(invisible(NULL))
  }

  if (fitdf > 0) {
    fitdfNote <- sprintf(ngettext(fitdf,
      "The p-values account for the %1$i estimated AR or MA coefficient (degrees of freedom: lag minus %1$i), so lag %1$i has no test and is not shown.",
      "The p-values account for the %1$i estimated AR and MA coefficients (degrees of freedom: lag minus %1$i), so lags up to %1$i have no test and are not shown."),
      as.integer(fitdf))
    prepared$note <- paste(c(prepared$note, fitdfNote), collapse = " ")
  }

  df <- data.frame(x = testedLags, y = pValues)

  yBreaks <- jaspGraphs::getPrettyAxisBreaks(c(0, 1))
  xBreaks <- jaspGraphs::getPrettyAxisBreaks(nLags)

  sig <- options[["ljungBoxSignificanceLevel"]]

  p <- ggplot2::ggplot() +
    ggplot2::scale_x_continuous(name = gettext("Lag"), breaks = xBreaks, limits = range(xBreaks)) +
    ggplot2::scale_y_continuous(name = gettext("p-value"), breaks = yBreaks, limits = range(yBreaks)) +
    ggplot2::geom_segment(ggplot2::aes(x = 0, xend = length(nLags), y = sig, yend = sig), alpha = 0.5) +
    jaspGraphs::geom_point(ggplot2::aes(x = x, y = y), data = df) +
    jaspGraphs::geom_rangeframe() +
    jaspGraphs::themeJaspRaw()

  ljungPlot$plotObject <- p
  invisible(prepared$note)
}

.tsForecasts <- function(fit, dataset, datasetRaw, options, jaspResults, ready) {
  if (!is.null(jaspResults[["forecastResult"]])) {
    return()
  }

  if (ready && options[["forecastLength"]] > 0) {
    # Every supplied row is a modeled step, including a missing dependent value.
    # Time orders observations; it does not specify future numeric/date spacing.
    modelEnd <- nrow(dataset)
    stepsAhead <- seq_len(options[["forecastLength"]])
    tPred <- if (options[["time"]] == "") dataset$t[modelEnd] + stepsAhead else stepsAhead

    xreg <- NULL
    if (length(options[["covariates"]]) > 0) {
      covariates <- datasetRaw[, grepl("xreg", names(datasetRaw)), drop = FALSE]
      # Future covariates follow the final modeled row in the ordered raw data.
      # Original row identities also distinguish observations with tied Time.
      lastRaw <- match(rownames(dataset)[modelEnd], rownames(datasetRaw))
      availableForecasts <- nrow(datasetRaw) - lastRaw
      if (availableForecasts == 0L) .quitAnalysis(gettext("When 'Covariates' are used in the model, predictions cannot be carried out unless the covariates are also observed for the predicted period."))
      if (options[["forecastLength"]] > availableForecasts) {
        .quitAnalysis(
          gettextf(
            "Not enough observations in the covariate%1$s. The maximum number of forecasts is %2$s.",
            ifelse(ncol(covariates) == 1L, "", "s"), availableForecasts
          )
        )
      }
      rangeForecast <- lastRaw + stepsAhead
      covariatesForecast <- covariates[rangeForecast, , drop = FALSE]
      xreg <- as.matrix(covariatesForecast)
    }

    tPred <- data.frame(t = tPred)
    pred <- try(as.data.frame(forecast::forecast(fit, h = options[["forecastLength"]], xreg = xreg)))
    if (jaspBase::isTryError(pred)) .quitAnalysis(gettext("Forecasting failed."))
    pred <- cbind(tPred, pred)

    names(pred) <- c("t", "y", "lower80", "upper80", "lower95", "upper95")

    jaspResults[["forecastResult"]] <- createJaspState(pred)
    jaspResults[["forecastResult"]]$dependOn(c(.tsDataDependencies(), .tsArimaDependencies(), "forecastLength"))
  }
}

.tsForecastPlot <- function(jaspResults, fit, dataset, datasetRaw, options, ready, position, dependencies) {
  if (!options[["forecastTimeSeries"]]) {
    return()
  }

  if (is.null(jaspResults[["forecastPlot"]])) {
    plot <- createJaspPlot(title = gettext("Forecast Time Series Plot"), width = 660)
    plot$dependOn(c(dependencies, "forecastLength"))
    plot$position <- position

    jaspResults[["forecastPlot"]] <- plot

    if (!ready || options[["forecastLength"]] == 0) {
      return()
    }

    .tsFillforecastPlot(plot, fit, dataset, datasetRaw, options, jaspResults, ready)
  }
}

.tsFillforecastPlot <- function(plot, fit, dataset, datasetRaw, options, jaspResults, ready) {
  yName <- options[["dependent"]][1]

  .tsForecasts(fit, dataset, datasetRaw, options, jaspResults, ready)
  pred <- jaspResults[["forecastResult"]]$object

  if (options[["time"]] == "") {
    # Keep the same row indices as the forecast table and CSV after filtering.
    obs <- data.frame(t = dataset$t, y = dataset$y)
    xTitle <- "t"
  } else {
    # Assigned Time gives order, without extrapolating numeric values or dates.
    obs <- data.frame(t = seq_len(nrow(dataset)), y = dataset$y)
    pred$t <- nrow(dataset) + seq_len(nrow(pred))
    xTitle <- gettext("Observation step")
  }
  fcs <- data.frame(t = pred$t, y = pred$y)
  df <- rbind(obs, fcs)
  cols <- rep(c("black", "blue"), c(nrow(obs), nrow(fcs)))
  # plot only forecasts or also observations
  idx <- (nrow(obs) + 1):nrow(df)
  if (options[["forecastTimeSeriesObserved"]]) {
    idx <- 1:nrow(df)
  }

  cols <- cols[idx]
  df <- df[idx, ]
  yBreaks <- jaspGraphs::getPrettyAxisBreaks(c(df$y, pred$lower95, pred$upper95))
  xBreaks <- jaspGraphs::getPrettyAxisBreaks(df$t)
  xScale <- ggplot2::scale_x_continuous(xTitle, breaks = xBreaks, limits = range(xBreaks))

  geomPoint <- if (options[["forecastTimeSeriesType"]] == "points" || options[["forecastTimeSeriesType"]] == "both") {
    jaspGraphs::geom_point(color = cols)
  } else {
    NULL
  }
  geomLine <- if (options[["forecastTimeSeriesType"]] == "line" || options[["forecastTimeSeriesType"]] == "both") {
    jaspGraphs::geom_line(color = cols)
  } else {
    NULL
  }

  p <- ggplot2::ggplot(df, ggplot2::aes(x = t, y = y)) +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = lower95, ymax = upper95, x = t), pred, alpha = 0.1) +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = lower80, ymax = upper80, x = t), pred, alpha = 0.2) +
    geomLine +
    geomPoint +
    xScale +
    ggplot2::scale_y_continuous(name = yName, breaks = yBreaks, limits = range(yBreaks)) +
    jaspGraphs::geom_rangeframe() +
    jaspGraphs::themeJaspRaw()

  plot$plotObject <- p
}

.tsSaveForecasts <- function(jaspResults, fit, dataset, datasetRaw, options, ready) {
  # save forecasts in a seperate .csv file
  # it is not possible to append forecasts to the spreadsheet
  # because that would require adding rows instead of columns
  if (options[["forecastSave"]] != "" && ready && options[["forecastLength"]] > 0) {
    yName <- decodeColNames(options[["dependent"]][1])

    .tsForecasts(fit, dataset, datasetRaw, options, jaspResults, ready)
    pred <- jaspResults[["forecastResult"]]$object

    if (!is.null(pred)) {
      timeName <- if (options[["time"]] == "") "t" else "stepAhead"
      names(pred) <- c(timeName, yName, "lower80", "upper80", "lower95", "upper95")
      utils::write.csv(pred, file = options[["forecastSave"]], row.names = FALSE)
    }
  }
}


.tsCreateTableForecasts <- function(jaspResults, fit, dataset, datasetRaw, options, ready, position, dependencies) {
  if (!is.null(jaspResults[["forecastTable"]]) || !options[["forecastTable"]]) {
    return()
  }

  table <- createJaspTable(gettext("Forecasts"))
  table$dependOn(c(dependencies, "forecastLength", "forecastTable"))
  table$position <- position

  yName <- options[["dependent"]][1]
  timeTitle <- if (options[["time"]] == "") "t" else gettext("Steps ahead")
  table$addColumnInfo(name = "t", title = timeTitle, type = "string")
  table$addColumnInfo(name = "y", title = yName, type = "number")
  overtitle80 <- gettextf("%s%% Prediction Interval", 100 * .80)
  table$addColumnInfo(name = "lower80", title = gettext("Lower"), type = "number", overtitle = overtitle80)
  table$addColumnInfo(name = "upper80", title = gettext("Upper"), type = "number", overtitle = overtitle80)
  overtitle95 <- gettextf("%s%% Prediction Interval", 100 * .95)
  table$addColumnInfo(name = "lower95", title = gettext("Lower"), type = "number", overtitle = overtitle95)
  table$addColumnInfo(name = "upper95", title = gettext("Upper"), type = "number", overtitle = overtitle95)

  jaspResults[["forecastTable"]] <- table

  # Check if ready
  if (ready && options[["forecastLength"]] > 0) {
    .tsForecasts(fit, dataset, datasetRaw, options, jaspResults, ready)
    pred <- jaspResults[["forecastResult"]]$object

    rows <- data.frame(
      t = as.character(pred$t),
      y = pred$y,
      lower80 = pred$lower80,
      upper80 = pred$upper80,
      lower95 = pred$lower95,
      upper95 = pred$upper95
    )
    row.names(rows) <- paste0("row", 1:nrow(pred))
    table$addRows(rows)
  }
}
