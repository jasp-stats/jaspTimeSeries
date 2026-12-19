# bsts-burn ----
# Deterministic posterior draws: these tests exercise draw selection and output
# calculations, not the sampler. No platform-specific MCMC baseline is needed.
.bstsBurnTestFit <- function() {
  loadNamespace("bsts") # Register summary.bsts even when this file runs alone.
  niter <- 20L
  ntime <- 4L
  coefficients <- cbind(
    first = c(-20, -18, -16, -14, rep(c(0, 1, 2, 3), 4)),
    second = c(20, 18, 16, 14, rep(c(-1, 0, 0, 0), 4))
  )
  structure(list(
    niter = niter,
    family = "gaussian",
    sigma.obs = seq_len(niter) / 10,
    original.series = c(1, 4, 2, 6),
    one.step.prediction.errors = outer(seq_len(niter), seq_len(ntime), "+") / 10,
    state.contributions = array(seq_len(niter * 2L * ntime),
      dim = c(niter, 2L, ntime),
      dimnames = list(NULL, c("level", "trend"), NULL)),
    log.likelihood = c(rep(-100, 4), rep(-3, 8), rep(0, 8)),
    has.regression = TRUE,
    coefficients = coefficients,
    prior = list(prior.inclusion.probabilities = c(0.5, 0.5)),
    timestamp.info = list(timestamps.are.trivial = TRUE, timestamps = seq_len(ntime))
  ), class = "bsts")
}

.bstsBurnTestFunction <- function(name) {
  getFromNamespace(name, "jaspTimeSeries")
}

# A plain R collector, not an internal JASP C++ result object.
.bstsBurnTestTable <- function() {
  table <- new.env(parent = emptyenv())
  table$rows <- list()
  table$addRows <- function(row, ...) table$rows[[length(table$rows) + 1L]] <- row
  table$addFootnote <- function(...) invisible(NULL)
  table
}

# Replace only the plot constructor in a private copy of the helper's scope.
# The actual draw selection, calculations and ggplot construction are exercised.
.bstsBurnTestStatePlot <- function(name, fit, options) {
  builder <- .bstsBurnTestFunction(name)
  scope <- new.env(parent = environment(builder))
  scope$createJaspPlot <- function(...) new.env(parent = emptyenv())
  environment(builder) <- scope
  plots <- new.env(parent = emptyenv())
  args <- list(bstsStatePlots = plots, bstsResults = fit, options = options, ready = TRUE)
  if (name == ".bstsAggregatedStatePlot")
    args["dataset"] <- list(NULL)
  do.call(builder, args)
  plots[[ls(plots)[1L]]]$plotObject
}

test_that("BSTS manual burn-in uses completed iterations and permits zero", {
  fit <- .bstsBurnTestFit()
  resolve <- .bstsBurnTestFunction(".bstsResolveBurn")
  retained <- .bstsBurnTestFunction(".bstsRetainedDraws")
  for (burn in c(0, 1, 4, 19)) {
    options <- list(burninMethod = "manual", burninManualDraws = burn, mcmcDraws = 1000)
    expect_equal(resolve(fit, options), burn)
    expect_identical(retained(fit, burn), seq_len(fit$niter)[seq_len(fit$niter) > burn])
  }
  for (burn in list(-1, 0.5, 1.5, 20, 21, 1000, Inf, NA_real_, NaN,
                   numeric(), c(0, 1), "4")) {
    expect_error(resolve(fit, list(burninMethod = "manual", burninManualDraws = burn)))
  }
  expect_error(resolve(fit, list(burninMethod = "unknown")))
  for (niter in list(0, -1, 1.5, NA_real_, Inf, NULL)) {
    fit$niter <- niter
    expect_error(resolve(fit, list(burninMethod = "manual", burninManualDraws = 0)))
  }
})

test_that("BSTS automatic burn-in preserves the likelihood-based suggestion", {
  fit <- .bstsBurnTestFit()
  resolve <- .bstsBurnTestFunction(".bstsResolveBurn")
  for (proportion in c(0.1, 0.5, 1)) {
    options <- list(burninMethod = "auto", burninAutomaticProportion = proportion)
    expect_equal(resolve(fit, options), bsts::SuggestBurn(proportion, fit))
  }
  # For these likelihoods the suggestion is 12, not 10% of the 20 draws.
  expect_equal(resolve(fit, list(burninMethod = "auto", burninAutomaticProportion = 0.1)), 12)
  for (proportion in list(0, -0.1, 0.001, 1.1, Inf, NA_real_, NaN,
                         numeric(), c(0.1, 0.2), "0.1")) {
    expect_error(resolve(fit, list(burninMethod = "auto", burninAutomaticProportion = proportion)))
  }
  fit$log.likelihood <- NULL
  expect_equal(resolve(fit, list(burninMethod = "auto", burninAutomaticProportion = 0.5)),
               bsts::SuggestBurn(0.5, fit))
  # A timeout can leave fewer iterations than requested. The default automatic
  # fraction cannot define a likelihood tail for this very short completed fit.
  fit$niter <- 4L
  fit$log.likelihood <- c(-10, -5, -3, -1)
  expect_error(resolve(fit, list(burninMethod = "auto", burninAutomaticProportion = 0.1,
                                mcmcDraws = 1000)))
})

test_that("BSTS burn helper preserves the cached fit and handles not-ready output", {
  helper <- .bstsBurnTestFunction(".bstsBurnHelper")
  fit <- .bstsBurnTestFit()
  cached <- list(bstsMainContainer = list(bstsModelResults = list(object = fit)))
  before <- serialize(cached, NULL)
  options <- list(burninMethod = "manual", burninManualDraws = 4)
  expect_equal(helper(cached, options)$burn, 4)
  expect_identical(serialize(cached, NULL), before)
  expect_equal(helper(list(bstsMainContainer = list()), options)$burn, 0)
})

test_that("BSTS model-summary statistics use the selected burn-in", {
  fit <- .bstsBurnTestFit()
  fill <- .bstsBurnTestFunction(".bstsFillModelSummaryTable")
  for (burn in c(0, 4, 19)) {
    table <- .bstsBurnTestTable()
    fill(table, fit, TRUE, burn)
    keep <- seq_len(fit$niter) > burn
    residualSD <- mean(fit$sigma.obs[keep])
    errors <- colMeans(fit$one.step.prediction.errors[keep, , drop = FALSE])
    differences <- diff(fit$original.series)
    expected <- list(resSd = residualSD, predSd = sd(errors),
      R2 = 1 - residualSD^2 / var(fit$original.series),
      relGof = 1 - sum(errors^2) / (var(differences) * (length(differences) - 1)))
    expect_equal(table$rows, list(expected))
  }
})

test_that("BSTS coefficient statistics and intervals use the same retained draws", {
  fit <- .bstsBurnTestFit()
  fill <- .bstsBurnTestFunction(".bstsFillCoefficientTable")
  for (burn in c(0, 4, 19)) {
    table <- .bstsBurnTestTable()
    options <- list(burn = burn, posteriorSummaryCiLevel = 0.95, posteriorSummaryConditionalEstimates = TRUE)
    fill(fit, table, options, TRUE)
    expect_length(table$rows, ncol(fit$coefficients))
    for (row in table$rows) {
      beta <- fit$coefficients[seq_len(fit$niter) > burn, row$coef]
      expect_equal(row$mean, mean(beta))
      expect_equal(row$sd, sd(beta))
      expect_equal(row$postIncP, mean(beta != 0))
      expect_null(row$meanInc)
      expect_null(row$sdInc)
      # Preserve existing marginal intervals: excluded (zero) draws still count.
      expect_equal(unname(row$lowerCri), unname(quantile(beta, 0.025)))
      expect_equal(unname(row$upperCri), unname(quantile(beta, 0.975)))
    }
  }
})

test_that("BSTS component curves and bands exclude burn-in without losing time points", {
  fit <- .bstsBurnTestFit()
  for (components in list(1L, 1:2)) {
    fit$state.contributions <- .bstsBurnTestFit()$state.contributions[, components, , drop = FALSE]
    for (burn in c(0, 4, 19)) {
      options <- list(burn = burn, time = seq_along(fit$original.series))
      plot <- .bstsBurnTestStatePlot(".bstsComponentStatePlot", fit, options)
      built <- ggplot2::ggplot_build(plot)
      state <- fit$state.contributions[seq_len(fit$niter) > burn, , , drop = FALSE]
      summarize <- function(fun, ...) {
        unlist(lapply(seq_len(dim(state)[2]), function(component) {
          vapply(seq_len(dim(state)[3]), function(time) fun(state[, component, time], ...), numeric(1))
        }), use.names = FALSE)
      }
      expectedMean <- summarize(mean)
      expectedLower <- summarize(quantile, probs = 0.025)
      expectedUpper <- summarize(quantile, probs = 0.975)
      expect_equal(built$data[[2]]$y, expectedMean)
      expect_equal(built$data[[1]]$ymin, expectedLower)
      expect_equal(built$data[[1]]$ymax, expectedUpper)
      expect_length(built$data[[2]]$x, length(components) * length(fit$original.series))
    }
  }
})

test_that("BSTS aggregated states keep every draw at zero burn-in", {
  fit <- .bstsBurnTestFit()
  for (burn in c(0, 4, 19)) {
    options <- list(burn = burn, time = seq_along(fit$original.series),
      aggregatedStatesPlot = TRUE, aggregatedStateAndErrorPlotsCiLevel = 0.95,
      aggregatedStatesPlotObservationsShown = FALSE)
    plot <- .bstsBurnTestStatePlot(".bstsAggregatedStatePlot", fit, options)
    built <- ggplot2::ggplot_build(plot)
    state <- fit$state.contributions[seq_len(fit$niter) > burn, , , drop = FALSE]
    total <- apply(state, c(1, 3), sum)
    expect_equal(built$data[[2]]$y, unname(colMeans(total)))
    expect_equal(built$data[[1]]$ymin, unname(apply(total, 2, quantile, probs = 0.025)))
    expect_equal(built$data[[1]]$ymax, unname(apply(total, 2, quantile, probs = 0.975)))
  }
})

test_that("BSTS forecasts receive the resolved burn-in without refitting", {
  fit <- .bstsBurnTestFit()
  calls <- list()
  local_mocked_bindings(predict.bsts = function(object, horizon, seed,
      burn = bsts::SuggestBurn(0.1, object), ...) {
    calls[[length(calls) + 1L]] <<- list(object = object, horizon = horizon, burn = burn, seed = seed)
    list(selectedBurn = burn)
  }, .package = "bsts")

  compute <- .bstsBurnTestFunction(".bstsComputePredictions")
  scope <- new.env(parent = environment(compute))
  scope$createJaspState <- function(...) {
    state <- new.env(parent = emptyenv())
    state$dependOn <- function(dependencies) state$dependencies <- dependencies
    state
  }
  environment(compute) <- scope
  for (burn in c(0, 4, 19)) {
    main <- new.env(parent = emptyenv())
    main$bstsModelResults <- list(object = fit)
    cached <- list(bstsMainContainer = main)
    options <- list(burn = burn, predictionHorizon = 3, seed = 7)
    compute(cached, options, TRUE)
    expect_equal(tail(calls, 1)[[1]], list(object = fit, horizon = 3, burn = burn, seed = 7))
    expect_equal(main$bstsModelPredictions$object$selectedBurn, burn)
    expect_identical(main$bstsModelResults$object, fit)
    count <- length(calls)
    compute(cached, options, TRUE)
    expect_length(calls, count) # Reuse an existing forecast on an unchanged run.
  }
})

test_that("BSTS burn options invalidate derived results, not model fitting", {
  burnOptions <- c("burninMethod", "burninAutomaticProportion", "burninManualDraws")
  for (name in c(".bstsStatePlotDependencies", ".bstsPredictionDependencies", ".bstsControlDependencies"))
    expect_true(all(burnOptions %in% .bstsBurnTestFunction(name)()))
  expect_false(any(burnOptions %in% .bstsBurnTestFunction(".bstsModelDependencies")()))
})

# bsts-coefficient-format ----
test_that("BSTS coefficient estimates use JASP's standard numeric formatting", {
  options <- list(modelTerms = list(list(components = "predictor")),
                  posteriorSummaryTable = TRUE, posteriorSummaryConditionalEstimates = TRUE,
                  posteriorSummaryCiLevel = 0.95)
  for (suffix in c("CoefficientTable", "ConditionalCoefficientTable")) {
    builder <- getFromNamespace(paste0(".bstsCreate", suffix), "jaspTimeSeries")
    scope <- new.env(parent = environment(builder))
    # Inspect declarations without fitting or constructing native result objects.
    table <- new.env(parent = emptyenv())
    table$columns <- list()
    table$dependOn <- function(...) NULL
    table$addFootnote <- function(...) NULL
    table$addColumnInfo <- function(name, ...) table$columns[[name]] <- list(...)
    scope$createJaspTable <- function(...) table
    scope[[paste0(".bstsFill", suffix)]] <- function(...) NULL
    environment(builder) <- scope
    result <- list(bstsMainContainer = new.env(parent = emptyenv()))
    builder(result, options, TRUE)
    for (column in c("mean", "sd", "lowerCri", "upperCri", "postIncP")) {
      expect_identical(table$columns[[column]]$type, "number")
      expect_null(table$columns[[column]]$format)
    }
    expect_false(any(c("meanInc", "sdInc") %in% names(table$columns)))
    if (suffix == "ConditionalCoefficientTable")
      expect_identical(table$columns$includedDraws$type, "integer")
  }
})

# bsts-coefficients ----
# Known draws separate the two estimands without relying on stochastic MCMC
# output. The first two rows deliberately differ from the retained posterior.
.bstsCoefficientTestFit <- function() {
  loadNamespace("bsts") # Register summary.bsts for the model-averaged table.
  coefficients <- cbind(
    never = c(9, -9, 0, 0, 0, 0, 0, 0),
    once = c(30, 40, 0, -3, 0, 0, 0, 0),
    twice = c(300, -300, 0, 2, 0, 4, 0, 0),
    always = c(-99, 99, 1, 2, 3, 4, 5, 6),
    negative = c(99, 100, -1, -2, -3, -4, -5, -6),
    mixed = c(101, -101, -2, 0, 4, 0, -6, 0),
    tied = c(-888, 888, 8, 0, 0, -4, 0, 0)
  )
  niter <- nrow(coefficients)
  structure(list(
    niter = niter, family = "gaussian", has.regression = TRUE,
    coefficients = coefficients,
    prior = list(prior.inclusion.probabilities = c(0.1, 0.2, 0.3, 0.4, 0.6, 0.7, 0.8)),
    sigma.obs = seq_len(niter) / 10,
    original.series = c(1, 4, 2, 6),
    one.step.prediction.errors = outer(seq_len(niter), 1:4, "+") / 10,
    state.contributions = array(seq_len(niter * 2L * 4L),
      dim = c(niter, 2L, 4L), dimnames = list(NULL, c("level", "trend"), NULL)),
    log.likelihood = c(-100, -100, rep(-3, 6)),
    timestamp.info = list(timestamps.are.trivial = TRUE, timestamps = 1:4)
  ), class = "bsts")
}

.bstsCoefficientTestOptions <- function() {
  list(burn = 2, posteriorSummaryCiLevel = 0.95,
       modelTerms = list(list(components = "predictor")),
       posteriorSummaryTable = TRUE, posteriorSummaryConditionalEstimates = TRUE)
}

# Plain R collectors keep native result construction out of these unit tests.
# The native supported runner must separately verify rendering/invalidation.
.bstsCoefficientTestTable <- function(title = "") {
  table <- new.env(parent = emptyenv())
  table$title <- title
  table$rows <- table$columns <- table$footnotes <- list()
  table$rowNames <- character()
  table$dependOn <- function(dependencies) table$dependencies <- dependencies
  table$addColumnInfo <- function(name, ...) table$columns[[name]] <- list(...)
  table$addRows <- function(row, rowNames = NULL) {
    table$rows[[length(table$rows) + 1L]] <- row
    table$rowNames <- c(table$rowNames, rowNames)
  }
  table$addFootnote <- function(message, ...) {
    table$footnotes[[length(table$footnotes) + 1L]] <- c(list(message = message), list(...))
  }
  table
}

.bstsCoefficientTestFunction <- function(name) getFromNamespace(name, "jaspTimeSeries")

.bstsCoefficientTestBuilder <- function(name) {
  builder <- .bstsCoefficientTestFunction(name)
  scope <- new.env(parent = environment(builder))
  scope$createJaspTable <- .bstsCoefficientTestTable
  environment(builder) <- scope
  builder
}

.bstsCoefficientTestResult <- function(fit) {
  main <- new.env(parent = emptyenv())
  main$bstsModelResults <- list(object = fit)
  list(bstsMainContainer = main)
}

.bstsCoefficientTestRows <- function(table) {
  setNames(table$rows, vapply(table$rows, function(row) row$coef, character(1)))
}

test_that("BSTS coefficient tables preserve predictor identities and distinguish estimands", {
  fit <- .bstsCoefficientTestFit()
  before <- serialize(fit, NULL)
  options <- .bstsCoefficientTestOptions()
  marginal <- .bstsCoefficientTestTable()
  conditional <- .bstsCoefficientTestTable()
  .bstsCoefficientTestFunction(".bstsFillCoefficientTable")(fit, marginal, options, TRUE)
  .bstsCoefficientTestFunction(".bstsFillConditionalCoefficientTable")(fit, conditional, options, TRUE)
  marginal <- .bstsCoefficientTestRows(marginal)
  conditional <- .bstsCoefficientTestRows(conditional)
  expectedOrder <- c("always", "negative", "mixed", "twice", "tied", "once", "never")
  expect_identical(names(marginal), expectedOrder)
  expect_identical(names(conditional), expectedOrder)
  expect_equal(vapply(conditional, function(row) unname(row$postIncP), numeric(1)),
               setNames(c(1, 1, 1 / 2, 1 / 3, 1 / 3, 1 / 6, 0), expectedOrder))
  expect_identical(vapply(conditional, function(row) row$includedDraws, integer(1)),
                   setNames(c(6L, 6L, 3L, 2L, 2L, 1L, 0L), expectedOrder))
  for (name in expectedOrder) {
    originalColumn <- match(name, colnames(fit$coefficients))
    expect_equal(marginal[[name]]$priorIncP, fit$prior$prior.inclusion.probabilities[originalColumn])
    expect_equal(marginal[[name]]$postIncP, unname(conditional[[name]]$postIncP))
    expect_false(any(c("meanInc", "sdInc") %in% names(marginal[[name]])))
    if (conditional[[name]]$includedDraws > 0L)
      expect_equal(marginal[[name]]$mean,
                   unname(conditional[[name]]$postIncP) * conditional[[name]]$mean)
  }
  # Zeros change marginal summaries; negative draws count as inclusion.
  expect_equal(marginal$twice$mean, 1)
  expect_equal(conditional$twice$mean, 3)
  expect_equal(conditional$twice$sd, sqrt(2))
  expect_equal(c(conditional$twice$lowerCri, conditional$twice$upperCri), c(2.05, 3.95))
  expect_equal(marginal$mixed$mean, -2 / 3)
  expect_equal(conditional$mixed$mean, -4 / 3)
  expect_equal(conditional$negative$mean, -3.5)
  expect_equal(c(conditional$negative$lowerCri, conditional$negative$upperCri), c(-5.875, -1.125))
  expect_equal(conditional$once$mean, -3)
  expect_true(all(is.na(unlist(conditional$once[c("sd", "lowerCri", "upperCri")]))))
  expect_true(all(is.na(unlist(conditional$never[c("mean", "sd", "lowerCri", "upperCri")]))))
  expect_identical(serialize(fit, NULL), before)
})

test_that("BSTS conditional summaries use the same burn and requested credible level", {
  fit <- .bstsCoefficientTestFit()
  before <- serialize(fit, NULL)
  fill <- .bstsCoefficientTestFunction(".bstsFillConditionalCoefficientTable")
  for (burn in c(0, 2, 7)) {
    for (ci in c(0.5, 0.8, 0.95)) {
      options <- .bstsCoefficientTestOptions()
      options$burn <- burn
      options$posteriorSummaryCiLevel <- ci
      table <- .bstsCoefficientTestTable()
      fill(fit, table, options, TRUE)
      expect_length(table$rows, ncol(fit$coefficients))
      marginal <- .bstsCoefficientTestTable()
      .bstsCoefficientTestFunction(".bstsFillCoefficientTable")(fit, marginal, options, TRUE)
      expect_identical(names(.bstsCoefficientTestRows(table)), names(.bstsCoefficientTestRows(marginal)))
      for (row in table$rows) {
        beta <- fit$coefficients[seq_len(fit$niter) > burn, row$coef]
        included <- beta[beta != 0]
        expect_identical(row$includedDraws, length(included))
        expect_equal(unname(row$postIncP), length(included) / length(beta))
        expect_equal(row$mean, if (length(included)) mean(included) else NA_real_)
        expect_equal(row$sd, if (length(included) > 1L) sd(included) else NA_real_)
        expectedInterval <- if (length(included) > 1L)
          quantile(included, c((1 - ci) / 2, (1 + ci) / 2), names = FALSE, type = 7) else c(NA_real_, NA_real_)
        expect_equal(c(row$lowerCri, row$upperCri), expectedInterval)
      }
    }
  }
  expect_identical(serialize(fit, NULL), before)
})

test_that("BSTS coefficient summaries retain one-predictor matrix dimensions", {
  fit <- .bstsCoefficientTestFit()
  fit$coefficients <- fit$coefficients[, "negative", drop = FALSE]
  fit$prior$prior.inclusion.probabilities <- 0.6
  for (burn in c(0, 2, 7)) {
    options <- .bstsCoefficientTestOptions()
    options$burn <- burn
    for (name in c(".bstsFillCoefficientTable", ".bstsFillConditionalCoefficientTable")) {
      table <- .bstsCoefficientTestTable()
      .bstsCoefficientTestFunction(name)(fit, table, options, TRUE)
      expect_length(table$rows, 1L)
      expect_identical(table$rows[[1L]]$coef, "negative")
      expect_equal(table$rows[[1L]]$mean, mean(fit$coefficients[seq_len(fit$niter) > burn, 1]))
    }
  }
})

test_that("BSTS missing conditional uncertainty is explained only at affected cells", {
  table <- .bstsCoefficientTestTable()
  .bstsCoefficientTestFunction(".bstsFillConditionalCoefficientTable")(
    .bstsCoefficientTestFit(), table, .bstsCoefficientTestOptions(), TRUE)
  expect_identical(table$rowNames, vapply(table$rows, function(row) row$coef, character(1)))
  expect_length(table$footnotes, 2L)
  notes <- setNames(table$footnotes, vapply(table$footnotes, function(note) note$rowNames, character(1)))
  expect_setequal(names(notes), c("never", "once"))
  expect_setequal(notes$never$colNames, c("mean", "sd", "lowerCri", "upperCri"))
  expect_setequal(notes$once$colNames, c("sd", "lowerCri", "upperCri"))
  expect_match(notes$never$message, "No retained draws", fixed = TRUE)
  expect_match(notes$once$message, "Only one retained draw", fixed = TRUE)
})

test_that("BSTS coefficient output schemas identify marginal and conditional summaries", {
  options <- .bstsCoefficientTestOptions()
  result <- .bstsCoefficientTestResult(.bstsCoefficientTestFit())
  .bstsCoefficientTestBuilder(".bstsCreateCoefficientTable")(result, options, TRUE)
  .bstsCoefficientTestBuilder(".bstsCreateConditionalCoefficientTable")(result, options, TRUE)
  marginal <- result$bstsMainContainer$bstsCoefficientSummaryTable
  conditional <- result$bstsMainContainer$bstsConditionalCoefficientSummaryTable
  expect_identical(marginal$title, "Model-Averaged Coefficient Estimates")
  expect_identical(conditional$title, "Coefficient Estimates Conditional on Inclusion")
  expect_identical(names(marginal$columns), c("coef", "priorIncP", "postIncP", "BFinc", "mean", "sd", "lowerCri", "upperCri"))
  expect_identical(names(conditional$columns), c("coef", "postIncP", "includedDraws", "mean", "sd", "lowerCri", "upperCri"))
  expect_lt(marginal$position, conditional$position)
  expect_identical(marginal$columns$lowerCri$overtitle, "95% Credible Interval")
  expect_identical(conditional$columns$upperCri$overtitle, "95% Credible Interval")
  expect_match(marginal$footnotes[[1L]]$message, "including zeros", fixed = TRUE)
  generalNotes <- Filter(function(note) is.null(note$rowNames), conditional$footnotes)
  expect_length(generalNotes, 2L)
  expect_true(any(vapply(generalNotes, function(note) grepl("nonzero", note$message, fixed = TRUE), logical(1))))
  expect_true(any(vapply(generalNotes, function(note) grepl("few included draws", note$message, fixed = TRUE), logical(1))))
})

test_that("BSTS coefficient output respects visibility, readiness and existing tables", {
  fit <- .bstsCoefficientTestFit()
  mainBuilder <- .bstsCoefficientTestBuilder(".bstsCreateCoefficientTable")
  conditionalBuilder <- .bstsCoefficientTestBuilder(".bstsCreateConditionalCoefficientTable")
  expect_null(mainBuilder(NULL, list(), FALSE))
  expect_null(conditionalBuilder(NULL, list(), FALSE))
  for (case in c("not ready", "no predictors", "summary disabled", "conditional disabled", "shown")) {
    options <- .bstsCoefficientTestOptions()
    ready <- case != "not ready"
    if (case == "no predictors") options$modelTerms <- list()
    if (case == "summary disabled") options$posteriorSummaryTable <- FALSE
    if (case == "conditional disabled") options$posteriorSummaryConditionalEstimates <- FALSE
    result <- .bstsCoefficientTestResult(fit)
    mainBuilder(result, options, ready)
    conditionalBuilder(result, options, ready)
    expect_identical(!is.null(result$bstsMainContainer$bstsCoefficientSummaryTable),
                     case %in% c("conditional disabled", "shown"))
    expect_identical(!is.null(result$bstsMainContainer$bstsConditionalCoefficientSummaryTable), case == "shown")
  }
  result <- .bstsCoefficientTestResult(fit)
  sentinel <- new.env(parent = emptyenv())
  result$bstsMainContainer$bstsCoefficientSummaryTable <- sentinel
  result$bstsMainContainer$bstsConditionalCoefficientSummaryTable <- sentinel
  mainBuilder(result, .bstsCoefficientTestOptions(), TRUE)
  conditionalBuilder(result, .bstsCoefficientTestOptions(), TRUE)
  expect_identical(result$bstsMainContainer$bstsCoefficientSummaryTable, sentinel)
  expect_identical(result$bstsMainContainer$bstsConditionalCoefficientSummaryTable, sentinel)
  for (name in c(".bstsFillCoefficientTable", ".bstsFillConditionalCoefficientTable")) {
    table <- .bstsCoefficientTestTable()
    .bstsCoefficientTestFunction(name)(NULL, table, list(), FALSE)
    expect_length(table$rows, 0L)
    expect_length(table$footnotes, 0L)
  }
})

test_that("BSTS coefficient output dependencies refresh summaries without refitting", {
  fit <- .bstsCoefficientTestFit()
  before <- serialize(fit, NULL)
  result <- .bstsCoefficientTestResult(fit)
  compute <- .bstsCoefficientTestFunction(".bstsComputeResults")
  scope <- new.env(parent = environment(compute))
  scope$.bstsResultsHelper <- function(...) stop("Coefficient display changes must not refit")
  environment(compute) <- scope
  mainBuilder <- .bstsCoefficientTestBuilder(".bstsCreateCoefficientTable")
  conditionalBuilder <- .bstsCoefficientTestBuilder(".bstsCreateConditionalCoefficientTable")
  burnOptions <- c("burninMethod", "burninAutomaticProportion", "burninManualDraws")
  displayOptions <- c("posteriorSummaryTable", "posteriorSummaryConditionalEstimates", "posteriorSummaryCiLevel")
  expect_false(any(c(burnOptions, displayOptions) %in% .bstsCoefficientTestFunction(".bstsModelDependencies")()))
  for (ci in c(0.95, 0.8)) {
    for (burn in c(0, 2)) {
      options <- .bstsCoefficientTestOptions()
      options$burn <- burn
      options$posteriorSummaryCiLevel <- ci
      # Model the engine invalidating derived output while preserving the fit.
      # Actual persistent native invalidation is a separate integration check.
      result$bstsMainContainer$bstsCoefficientSummaryTable <- NULL
      result$bstsMainContainer$bstsConditionalCoefficientSummaryTable <- NULL
      compute(result, NULL, options, TRUE)
      mainBuilder(result, options, TRUE)
      conditionalBuilder(result, options, TRUE)
      marginal <- result$bstsMainContainer$bstsCoefficientSummaryTable
      conditional <- result$bstsMainContainer$bstsConditionalCoefficientSummaryTable
      expect_setequal(marginal$dependencies, c("posteriorSummaryTable", "posteriorSummaryCiLevel", burnOptions))
      expect_setequal(conditional$dependencies, c(displayOptions, burnOptions))
      expectedTitle <- paste0(100 * ci, "% Credible Interval")
      expect_identical(marginal$columns$lowerCri$overtitle, expectedTitle)
      expect_identical(conditional$columns$lowerCri$overtitle, expectedTitle)
      mixed <- .bstsCoefficientTestRows(conditional)$mixed
      expect_identical(mixed$includedDraws, if (burn == 0) 5L else 3L)
      expect_identical(serialize(result$bstsMainContainer$bstsModelResults$object, NULL), before)
    }
  }
})

test_that("BSTS inclusion Bayes factor divides posterior by prior inclusion odds", {
  bf <- .bstsCoefficientTestFunction(".bstsInclusionBayesFactor")
  expect_equal(bf(0.25, 0.5), 3)
  expect_equal(bf(0.5, 0.8), 4)
  expect_equal(bf(0.75, 0.5), 1 / 3)
  expect_equal(bf(c(0.2, 0.6), c(0.2, 0.6)), c(1, 1))
  # Undefined when the prior fixes inclusion or the draws never vary.
  expect_true(all(is.na(bf(c(0, 1, 1, 0.5, 0.5, NA), c(0.5, 0.5, 1, 0, 1, 0.5)))))
})

test_that("BSTS model-averaged table reports inclusion Bayes factors with explained gaps", {
  fit <- .bstsCoefficientTestFit()
  table <- .bstsCoefficientTestTable()
  .bstsCoefficientTestFunction(".bstsFillCoefficientTable")(fit, table, .bstsCoefficientTestOptions(), TRUE)
  rows <- .bstsCoefficientTestRows(table)
  expect_identical(table$rowNames, names(rows))
  # After burn = 2: posterior inclusion 1, 1, 1/2, 1/3, 1/3, 1/6, 0.
  expected <- c(always = NA, negative = NA, mixed = 1 / (0.7 / 0.3), twice = 0.5 / (0.3 / 0.7),
                tied = 0.5 / (0.8 / 0.2), once = 0.2 / (0.2 / 0.8), never = NA)
  expect_equal(vapply(rows, function(row) row$BFinc, numeric(1)), expected)
  notes <- setNames(table$footnotes, vapply(table$footnotes, function(note) note$rowNames, character(1)))
  expect_setequal(names(notes), c("always", "negative", "never"))
  for (note in notes) expect_identical(note$colNames, "BFinc")
  expect_match(notes$always$message, "All 6 retained draws", fixed = TRUE)
  expect_match(notes$never$message, "None of the 6 retained draws", fixed = TRUE)
  # Neutral wording: the draws alone do not say whether the Bayes factor is large or small.
  expect_match(notes$always$message, "estimated as 1 and the inclusion Bayes factor cannot be estimated", fixed = TRUE)
  expect_match(notes$never$message, "estimated as 0 and the inclusion Bayes factor cannot be estimated", fixed = TRUE)
  expect_false(any(grepl("is large|is small", c(notes$always$message, notes$never$message))))

  fit$prior$prior.inclusion.probabilities[] <- 1
  table <- .bstsCoefficientTestTable()
  .bstsCoefficientTestFunction(".bstsFillCoefficientTable")(fit, table, .bstsCoefficientTestOptions(), TRUE)
  expect_true(all(vapply(table$rows, function(row) is.na(row$BFinc), logical(1))))
  expect_length(table$footnotes, ncol(fit$coefficients))
  expect_true(all(vapply(table$footnotes, function(note) grepl("prior inclusion probability is 1", note$message, fixed = TRUE), logical(1))))
})

test_that("BSTS inclusion summaries are withheld only for an intercept bsts absorbs into the trend", {
  fit <- .bstsCoefficientTestFit()
  fit$coefficients <- cbind("(Intercept)" = 0, fit$coefficients[, c("twice", "never")])
  fit$prior$prior.inclusion.probabilities <- c(0.4, 0.3, 0.1)
  fit$predictors <- cbind("(Intercept)" = 1, twice = 1:8, never = c(1, 1, 1, 1, 1, 1, 1, 2))
  absorbedColumn <- .bstsCoefficientTestFunction(".bstsAbsorbedInterceptColumn")
  for (states in list(c("trend", "seasonal.4.1"), "seasonal.4.1")) {
    fit$state.specification <- lapply(states, function(name) list(name = name))
    hasTrend <- "trend" %in% states
    expect_identical(absorbedColumn(fit), c(hasTrend, FALSE, FALSE))
    marginal <- .bstsCoefficientTestTable()
    conditional <- .bstsCoefficientTestTable()
    .bstsCoefficientTestFunction(".bstsFillCoefficientTable")(fit, marginal, .bstsCoefficientTestOptions(), TRUE)
    .bstsCoefficientTestFunction(".bstsFillConditionalCoefficientTable")(fit, conditional, .bstsCoefficientTestOptions(), TRUE)
    intercept <- .bstsCoefficientTestRows(marginal)[["(Intercept)"]]
    expect_identical(is.na(c(intercept$priorIncP, intercept$postIncP)), c(hasTrend, hasTrend))
    expect_true(is.na(intercept$BFinc)) # absorbed, or never included
    # Absorbed: the zeroed placeholder draws are not shown as estimates.
    estimates <- unlist(intercept[c("mean", "sd", "lowerCri", "upperCri")])
    expect_identical(unname(is.na(estimates)), rep(hasTrend, 4L))
    if (hasTrend) {
      marginalNote <- Filter(function(note) identical(note$rowNames, "(Intercept)"), marginal$footnotes)[[1L]]
      expect_setequal(marginalNote$colNames, c("priorIncP", "postIncP", "BFinc", "mean", "sd", "lowerCri", "upperCri"))
    }
    expect_identical(unname(is.na(.bstsCoefficientTestRows(conditional)[["(Intercept)"]]$postIncP)), hasTrend)
    expect_equal(.bstsCoefficientTestRows(marginal)$twice$BFinc, 0.5 / (0.3 / 0.7))
    for (table in list(marginal, conditional)) {
      interceptNotes <- Filter(function(note) identical(note$rowNames, "(Intercept)"), table$footnotes)
      expect_length(interceptNotes, 1L)
      expect_identical(grepl("absorbed into the level component", interceptNotes[[1L]]$message, fixed = TRUE), hasTrend)
    }
  }
})

test_that("BSTS inclusion Bayes factors match bsts fits with and without a trend", {
  skip_if_not_installed("bsts")
  set.seed(20261111)
  n <- 80
  data <- data.frame(x1 = rnorm(n), x2 = rnorm(n))
  data$y <- cumsum(rnorm(n, 0, 0.3)) + 0.8 * data$x1 + rnorm(n)
  options <- .bstsCoefficientTestOptions()
  options$burn <- 100
  for (trend in c(TRUE, FALSE)) {
    states <- if (trend) bsts::AddLocalLevel(list(), data$y) else bsts::AddSeasonal(list(), data$y, nseasons = 4)
    fit <- bsts::bsts(y ~ x1 + x2, data = data, state.specification = states, niter = 600,
                      ping = 0, seed = 1, expected.model.size = 1)
    absorbed <- .bstsCoefficientTestFunction(".bstsAbsorbedInterceptColumn")(fit)
    expect_identical(absorbed, c(trend, FALSE, FALSE))
    # bsts zeroes every saved intercept draw exactly when it absorbs the intercept.
    if (trend) expect_true(all(fit$coefficients[, "(Intercept)"] == 0))
    table <- .bstsCoefficientTestTable()
    .bstsCoefficientTestFunction(".bstsFillCoefficientTable")(fit, table, options, TRUE)
    rows <- .bstsCoefficientTestRows(table)
    retained <- fit$coefficients[-seq_len(options$burn), , drop = FALSE]
    for (name in colnames(retained)) {
      prior <- fit$prior$prior.inclusion.probabilities[match(name, colnames(retained))]
      post <- mean(retained[, name] != 0)
      expected <- if (name == "(Intercept)" && trend || post %in% c(0, 1)) NA_real_ else
        (post / (1 - post)) / (prior / (1 - prior))
      expect_equal(rows[[name]]$BFinc, expected)
    }
  }
})

test_that("BSTS coefficient tables say that inclusion concerns the static coefficient under dynamic regression", {
  for (dynamic in c(FALSE, TRUE)) {
    options <- .bstsCoefficientTestOptions()
    options$dynamicRegressionComponent <- dynamic
    result <- .bstsCoefficientTestResult(.bstsCoefficientTestFit())
    .bstsCoefficientTestBuilder(".bstsCreateCoefficientTable")(result, options, TRUE)
    .bstsCoefficientTestBuilder(".bstsCreateConditionalCoefficientTable")(result, options, TRUE)
    for (table in list(result$bstsMainContainer$bstsCoefficientSummaryTable,
                       result$bstsMainContainer$bstsConditionalCoefficientSummaryTable)) {
      general <- vapply(Filter(function(note) is.null(note$rowNames), table$footnotes),
                        function(note) note$message, character(1L))
      expect_identical(any(grepl("concern only the constant (static) coefficient", general, fixed = TRUE)), dynamic)
    }
  }
})

# bsts-control-period ----
test_that("BSTS validates only requested control plots and keeps model output", {
  builder <- getFromNamespace(".bstsCreateControlPlots", "jaspTimeSeries")
  run <- function(period, threshold = TRUE, probability = TRUE) {
    scope <- new.env(parent = environment(builder))
    container <- new.env(parent = emptyenv())
    container$dependOn <- function(...) NULL
    scope$createJaspContainer <- function(...) container
    # Plain R collectors, not internal JASP C++ result objects.
    scope$createJaspPlot <- function(...) {
      plot <- new.env(parent = emptyenv())
      plot$setError <- function(message) plot$error <- message
      plot
    }
    called <- character()
    scope$.bstsFillControlPlotThreshold <- function(...) called <<- c(called, "threshold")
    scope$.bstsFillControlPlotProbability <- function(...) called <<- c(called, "probability")
    environment(builder) <- scope
    main <- new.env(parent = emptyenv())
    fit <- list(state.contributions = array(seq_len(24), c(4, 1, 6)))
    main$bstsModelResults <- list(object = fit)
    main$bstsModelSummaryTable <- "existing model summary"
    builder(list(bstsMainContainer = main),
            list(controlChartPeriodEnd = period, controlChartPlot = threshold,
                 controlChartProbabilisticPlot = probability), TRUE)
    expect_identical(main$bstsModelResults$object, fit)
    expect_identical(main$bstsModelSummaryTable, "existing model summary")
    list(plots = main$bstsControlPlots, called = called)
  }

  for (period in list(1, 0, -1, 2.5, 7, NA_real_, Inf, NULL, c(2, 3), "2")) {
    result <- run(period)
    expect_length(result$called, 0)
    for (key in c("bstsControlPlotThreshold", "bstsControlPlotProbability"))
      expect_identical(result$plots[[key]]$error,
        "Control period end must be a whole number of at least 2 and cannot exceed the number of time points (6).")
  }
  for (period in c(2, 6))
    expect_identical(run(period)$called, c("threshold", "probability"))

  threshold <- run(1, probability = FALSE)
  expect_false(is.null(threshold$plots$bstsControlPlotThreshold$error))
  expect_null(threshold$plots$bstsControlPlotProbability)
  probability <- run(1, threshold = FALSE)
  expect_false(is.null(probability$plots$bstsControlPlotProbability$error))
  expect_null(probability$plots$bstsControlPlotThreshold)
  hidden <- run(1, threshold = FALSE, probability = FALSE)
  expect_length(hidden$called, 0)
  expect_null(hidden$plots$bstsControlPlotThreshold)
  expect_null(hidden$plots$bstsControlPlotProbability)
})

# bsts-covariate-validation ----
# Use the real jaspBase data-frame reader for requested type conversions, while
# replacing only the native data source in private copies of the BSTS functions.
.bstsCovariateTestHarness <- function(raw) {
  validate <- getFromNamespace(".bstsErrorHandling", "jaspTimeSeries")
  read <- getFromNamespace(".bstsReadData", "jaspTimeSeries")
  scope <- new.env(parent = environment(validate))
  reads <- new.env(parent = emptyenv())
  reads$calls <- list()
  scope$.readDataSetToEnd <- function(...) {
    reads$calls[[length(reads$calls) + 1L]] <- list(...)
    jaspBase::.vdf(raw, ...)
  }
  environment(validate) <- scope
  environment(read) <- scope
  list(validate = validate, read = read, reads = reads)
}

.bstsCovariateTestError <- function(harness, data, covariates) {
  tryCatch(harness$validate(data, list(covariates = covariates)),
           validationError = identity)
}

test_that("BSTS missing covariates get missing-value advice without categorical advice", {
  raw <- data.frame(predictor = c(1, NA_real_, 3), valid = c(1, 2, 3))
  harness <- .bstsCovariateTestHarness(raw)
  before <- serialize(raw, NULL)
  error <- .bstsCovariateTestError(harness, raw, c("predictor", "valid"))
  expect_s3_class(error, "validationError")
  expect_match(conditionMessage(error), "covariates contain missing values: predictor.", fixed = TRUE)
  expect_match(conditionMessage(error), "Resolve the missing values before fitting the model.", fixed = TRUE)
  expect_false(grepl("cannot be interpreted", conditionMessage(error), fixed = TRUE))
  expect_false(grepl("Fixed Factors", conditionMessage(error), fixed = TRUE))
  expect_identical(harness$reads$calls, list(list(columns.as.factor = "predictor")))
  expect_identical(serialize(raw, NULL), before)
})

test_that("BSTS nonnumeric covariates get numeric and categorical advice", {
  raw <- data.frame(predictor = factor(c("control", "experimental", "control")),
                    valid = c(1, 2, 3))
  converted <- data.frame(predictor = rep(NA_real_, 3), valid = raw$valid)
  harness <- .bstsCovariateTestHarness(raw)
  before <- serialize(converted, NULL)
  error <- .bstsCovariateTestError(harness, converted, c("predictor", "valid"))
  expect_s3_class(error, "validationError")
  expect_match(conditionMessage(error), "values that cannot be interpreted as numbers: predictor.", fixed = TRUE)
  expect_match(conditionMessage(error), "For categorical predictors, use Fixed Factors.", fixed = TRUE)
  expect_false(grepl("contain missing values", conditionMessage(error), fixed = TRUE))
  expect_false(grepl("Resolve the missing values", conditionMessage(error), fixed = TRUE))
  expect_identical(harness$reads$calls, list(list(columns.as.factor = "predictor")))
  expect_identical(serialize(converted, NULL), before)
})

test_that("BSTS distinguishes both causes across covariates or within one covariate", {
  raw <- data.frame(missing = c("1", NA, "3"),
                    text = c("low", "high", "low"), valid = c(1, 2, 3))
  converted <- data.frame(missing = c(1, NA_real_, 3), text = rep(NA_real_, 3), valid = raw$valid)
  harness <- .bstsCovariateTestHarness(raw)
  error <- .bstsCovariateTestError(harness, converted, names(raw))
  expect_s3_class(error, "validationError")
  parts <- strsplit(conditionMessage(error), "\n\n", fixed = TRUE)[[1L]]
  expect_length(parts, 2L)
  expect_match(parts[1L], "covariates contain missing values: missing.", fixed = TRUE)
  expect_match(parts[2L], "values that cannot be interpreted as numbers: text.", fixed = TRUE)
  expect_false(grepl("Fixed Factors", parts[1L], fixed = TRUE))
  expect_identical(harness$reads$calls, list(list(columns.as.factor = c("missing", "text"))))

  raw <- data.frame(predictor = c(NA, "group", "-2.5"))
  converted <- data.frame(predictor = c(NA_real_, NA_real_, -2.5))
  harness <- .bstsCovariateTestHarness(raw)
  error <- .bstsCovariateTestError(harness, converted, "predictor")
  expect_s3_class(error, "validationError")
  parts <- strsplit(conditionMessage(error), "\n\n", fixed = TRUE)[[1L]]
  expect_length(parts, 2L)
  expect_match(parts[1L], "covariates contain missing values: predictor.", fixed = TRUE)
  expect_match(parts[2L], "values that cannot be interpreted as numbers: predictor.", fixed = TRUE)
  expect_identical(harness$reads$calls, list(list(columns.as.factor = "predictor")))
})

test_that("BSTS classifies only numeric-missing positions using reader missingness", {
  # Native JASP decides which values count as missing. This fixture represents
  # its returned factors; do not infer a second set of missing-value tokens here.
  # Row labels are deliberately unrelated to order: classification is positional.
  raw <- data.frame(missing = c(NA, "2", "3"),
                    text = c(NA, "group", "3"),
                    row.names = c("sheet-9", "sheet-2", "sheet-7"))
  converted <- data.frame(missing = c(NA_real_, 2, 3), text = c(1, NA_real_, 3),
                          row.names = row.names(raw))
  harness <- .bstsCovariateTestHarness(raw)
  error <- .bstsCovariateTestError(harness, converted, names(raw))
  parts <- strsplit(conditionMessage(error), "\n\n", fixed = TRUE)[[1L]]
  expect_length(parts, 2L)
  expect_match(parts[1L], "covariates contain missing values: missing.", fixed = TRUE)
  expect_match(parts[2L], "values that cannot be interpreted as numbers: text.", fixed = TRUE)
  expect_false(grepl("missing, text", parts[1L], fixed = TRUE))
  expect_identical(harness$reads$calls, list(list(columns.as.factor = names(raw))))
})

test_that("BSTS does not invent missing-value tokens from nonmissing factor labels", {
  # This case applies when the reader returns a literal label, not an NA.
  # Desktop's configured missing-value strings are handled by the native reader.
  raw <- data.frame(predictor = factor(c("NA", "1", "2")))
  converted <- data.frame(predictor = c(NA_real_, 1, 2))
  harness <- .bstsCovariateTestHarness(raw)
  error <- .bstsCovariateTestError(harness, converted, "predictor")
  expect_s3_class(error, "validationError")
  expect_match(conditionMessage(error), "values that cannot be interpreted as numbers: predictor.", fixed = TRUE)
  expect_false(grepl("contain missing values", conditionMessage(error), fixed = TRUE))
  expect_identical(harness$reads$calls, list(list(columns.as.factor = "predictor")))
})

test_that("BSTS covariate validation avoids diagnostic reads for valid or not-ready input", {
  data <- data.frame(response = c(1, NA_real_), predictor = c(0, -2.5),
                     ignored = c(NA_real_, NA_real_),
                     group = factor(c("control", "experimental")))
  harness <- .bstsCovariateTestHarness(data)
  before <- serialize(data, NULL)
  expect_identical(harness$validate(data, list(covariates = "predictor", fixedFactors = "group")), FALSE)
  expect_identical(harness$validate(data, list(covariates = character())), FALSE)
  expect_identical(harness$validate(NULL, list(covariates = "predictor")), FALSE)
  expect_identical(harness$validate(data.frame(), list(covariates = "predictor")), FALSE)
  expect_null(harness$read(list(), FALSE))
  expect_length(harness$reads$calls, 0L)
  expect_identical(serialize(data, NULL), before)
})

test_that("BSTS numeric text and numeric factor labels retain their actual values", {
  raw <- data.frame(response = c(10, 20, NA_real_, 40),
                    text = c("0", "-2.5", " 1.25 ", "3e-2"),
                    labels = factor(c("0", "-2.5", "1.25", "0.03")),
                    group = factor(c("a", "b", "a", "b")),
                    time = c("2003", "2001", "2000", "2002"))
  before <- serialize(raw, NULL)
  options <- list(dependent = "response", covariates = c("text", "labels"),
                  fixedFactors = "group", time = "time")
  harness <- .bstsCovariateTestHarness(raw)
  converted <- harness$read(options, TRUE)
  expect_equal(converted$text, c(0, -2.5, 1.25, 0.03))
  expect_equal(converted$labels, converted$text)
  expect_false(identical(converted$labels, as.numeric(raw$labels)))
  expect_identical(converted$response, raw$response)
  expect_identical(converted$time, raw$time)
  expect_identical(converted$group, raw$group)
  expect_identical(harness$validate(converted, options), FALSE)
  expect_length(harness$reads$calls, 1L) # Only the initial data read.
  expect_identical(harness$reads$calls[[1L]]$columns.as.numeric, c("response", "text", "labels"))
  expect_identical(serialize(raw, NULL), before)
})

test_that("BSTS read and validation distinguish factor labels from missing values", {
  raw <- data.frame(response = c(30, NA_real_, 10, 40),
                    missing = c("3", NA, "1", "4"),
                    category = factor(c("experimental", "control", "control", "experimental")),
                    valid = c("0", "-2.5", "1.25", "3e-2"),
                    ignored = rep(NA_real_, 4),
                    group = factor(c("b", "a", "a", "b")),
                    time = c("2003", "2001", "2000", "2002"))
  before <- serialize(raw, NULL)
  options <- list(dependent = "response", covariates = c("missing", "category", "valid"),
                  fixedFactors = "group", time = "time")
  harness <- .bstsCovariateTestHarness(raw)
  # Deliberate nonnumeric labels cause the base-R reader's coercion warning.
  converted <- suppressWarnings(harness$read(options, TRUE))
  convertedBefore <- serialize(converted, NULL)
  expect_identical(converted$response, raw$response)
  expect_equal(converted$missing, c(3, NA_real_, 1, 4))
  expect_true(all(is.na(converted$category)))
  expect_equal(converted$valid, c(0, -2.5, 1.25, 0.03))
  expect_identical(converted$time, raw$time)
  expect_false("ignored" %in% names(converted))
  error <- tryCatch(harness$validate(converted, options), validationError = identity)
  expect_s3_class(error, "validationError")
  parts <- strsplit(conditionMessage(error), "\n\n", fixed = TRUE)[[1L]]
  expect_length(parts, 2L)
  expect_match(parts[1L], "covariates contain missing values: missing.", fixed = TRUE)
  expect_match(parts[2L], "values that cannot be interpreted as numbers: category.", fixed = TRUE)
  expect_length(harness$reads$calls, 2L)
  expect_identical(harness$reads$calls[[2L]], list(columns.as.factor = c("missing", "category")))
  expect_identical(serialize(converted, NULL), convertedBefore)
  expect_identical(serialize(raw, NULL), before)
})

# bsts-dynamic-regression ----
.bstsDynamicRegressionTestData <- function() {
  step <- seq_len(60L)
  data.frame(y = 10 + .03 * step + sin(step / 2.7) + .4 * cos(step / 1.3),
             x = sin(step / 5) + step / 20,
             group = factor(rep(c("a", "b"), 30L)))
}

.bstsDynamicRegressionTestOptions <- function() {
  list(dependent = "y", covariates = character(), fixedFactors = character(),
       modelTerms = list(), autoregressiveComponent = FALSE,
       localLevelComponent = TRUE, localLinearTrendComponent = FALSE,
       semiLocalLinearTrendComponent = FALSE, dynamicRegressionComponent = TRUE,
       seasonalities = NULL, mcmcDraws = 60L, seed = 123,
       expectedPredictors = 1, mcmcTimeoutSeconds = 120)
}

test_that("BSTS ignores a retained dynamic regression setting without predictors", {
  fit <- getFromNamespace(".bstsResultsHelper", "jaspTimeSeries")
  data <- .bstsDynamicRegressionTestData()
  dataBefore <- serialize(data, NULL)
  cases <- list(unassigned = .bstsDynamicRegressionTestOptions(),
                covariateWithoutTerms = .bstsDynamicRegressionTestOptions(),
                factorWithoutTerms = .bstsDynamicRegressionTestOptions(),
                removedAssignments = .bstsDynamicRegressionTestOptions())
  cases$covariateWithoutTerms$covariates <- "x"
  cases$factorWithoutTerms$fixedFactors <- "group"
  # A saved or intermediate option state may still contain old model terms.
  cases$removedAssignments$modelTerms <- list(list(components = "x", isNuisance = FALSE))

  for (options in cases) {
    optionsBefore <- serialize(options, NULL)
    set.seed(123)
    actual <- fit(data, options)
    off <- options
    off$dynamicRegressionComponent <- FALSE
    set.seed(123)
    expected <- fit(data, off)

    expect_s3_class(actual, "bsts")
    expect_length(actual$state.specification, 1L)
    expect_s3_class(actual$state.specification[[1L]], "LocalLevel")
    for (name in c("sigma.obs", "state.contributions", "one.step.prediction.errors",
                   "log.likelihood", "final.state"))
      expect_identical(actual[[name]], expected[[name]])
    expect_identical(serialize(options, NULL), optionsBefore)
    expect_identical(serialize(data, NULL), dataBefore)
  }
})

test_that("BSTS still fits dynamic regression for covariates and fixed factors", {
  fit <- getFromNamespace(".bstsResultsHelper", "jaspTimeSeries")
  data <- .bstsDynamicRegressionTestData()
  dataBefore <- serialize(data, NULL)
  for (predictor in c("x", "group")) {
    options <- .bstsDynamicRegressionTestOptions()
    if (predictor == "x")
      options$covariates <- predictor
    else
      options$fixedFactors <- predictor
    options$modelTerms <- list(list(components = predictor, isNuisance = FALSE))
    optionsBefore <- serialize(options, NULL)
    set.seed(123)
    actual <- fit(data, options)

    # Reference reproduces model construction before the no-predictors guard.
    set.seed(123)
    formula <- stats::reformulate(predictor, response = "y")
    states <- bsts::AddLocalLevel(list(), data$y)
    states <- bsts::AddDynamicRegression(states, formula = formula, data = data)
    expected <- bsts::bsts(
      formula = formula, data = data, state.specification = states,
      niter = options$mcmcDraws, ping = 0, timestamps = NULL, seed = options$seed,
      expected.model.size = options$expectedPredictors,
      model.options = bsts::BstsOptions(timeout.seconds = options$mcmcTimeoutSeconds))

    expect_length(actual$state.specification, 2L)
    expect_s3_class(actual$state.specification[[2L]], "DynamicRegression")
    for (name in c("sigma.obs", "state.contributions", "one.step.prediction.errors",
                   "log.likelihood", "final.state", "coefficients"))
      expect_identical(actual[[name]], expected[[name]])
    expect_identical(serialize(options, NULL), optionsBefore)
    expect_identical(serialize(data, NULL), dataBefore)

    off <- options
    off$dynamicRegressionComponent <- FALSE
    static <- fit(data, off)
    expect_length(static$state.specification, 1L)
    expect_s3_class(static$state.specification[[1L]], "LocalLevel")
    expect_true("coefficients" %in% names(static))
  }
})

# bsts-fit-error ----
test_that("BSTS fitting errors gain context without changing successful fits", {
  fit <- getFromNamespace(".bstsResultsHelper", "jaspTimeSeries")
  data <- data.frame(response = c(1, 3, 2, 4))
  options <- list(dependent = "response", covariates = character(), fixedFactors = character(),
                  autoregressiveComponent = FALSE, localLevelComponent = FALSE,
                  localLinearTrendComponent = FALSE, semiLocalLinearTrendComponent = FALSE,
                  dynamicRegressionComponent = FALSE, seasonalities = NULL,
                  mcmcDraws = 10, seed = 1, expectedPredictors = 1, mcmcTimeoutSeconds = 120)

  numericalErrorPrefix <- paste0(
    "Model estimation failed because of a numerical problem during sampling. ",
    "Check the dependent variable for extreme values and consider rescaling it to more moderate units. ",
    "If the autoregressive component is enabled, temporarily disabling it can help identify the source of the problem.",
    "\n\nTechnical details:\n"
  )
  savedFailure <- paste0(
    "Caught an exception with the following error message in MCMC iteration 17946.  Aborting.\n",
    "rtrun_norm_2_mt caught an exception when called with arguments\n",
    "    mu = 0\n sigma = 1\n    lo = 1.4487e+52\n    hi = 5.11559e+55\n",
    "The error message of the captured exception is \nBmath domain error\n\n"
  )
  for (detail in c("Bmath domain error\nMCMC iteration 1271", savedFailure)) {
    local({
      local_mocked_bindings(bsts = function(...) stop(detail, call. = FALSE), .package = "bsts")
      error <- tryCatch(fit(data, options), error = identity)
      expect_s3_class(error, "validationError")
      expect_identical(conditionMessage(error), paste0(numericalErrorPrefix, detail))
    })
  }

  local({
    detail <- "A different error with 95% in its message"
    local_mocked_bindings(bsts = function(...) stop(detail, call. = FALSE), .package = "bsts")
    error <- tryCatch(fit(data, options), error = identity)
    expect_s3_class(error, "validationError")
    expect_identical(conditionMessage(error), paste0("Model estimation failed.\n\n", detail))
  })

  local({
    result <- list(niter = 10L, value = pi)
    local_mocked_bindings(bsts = function(...) result, .package = "bsts")
    expect_identical(fit(data, options), result)
  })

  local({
    local_mocked_bindings(bsts = function(...) { warning("Sampler warning"); list(niter = 10L) },
                         .package = "bsts")
    expect_warning(result <- fit(data, options), "Sampler warning", fixed = TRUE)
    expect_identical(result, list(niter = 10L))
  })

  local({
    local_mocked_bindings(AddLocalLevel = function(...) stop("State construction error", call. = FALSE),
                         .package = "bsts")
    options$localLevelComponent <- TRUE
    error <- tryCatch(fit(data, options), error = identity)
    expect_identical(conditionMessage(error), "State construction error")
    expect_false(inherits(error, "validationError"))
  })
})

# bsts-initialization ----
.bstsInitializationTestData <- function() {
  step <- seq_len(80L)
  predictor <- -sin(step / 3)
  data.frame(y = 20 - 3 * predictor + .1 * cos(step * .73) + .03 * step,
             x_negative = predictor, x_noise = cos(step * 1.7))
}

.bstsInitializationTestOptions <- function(component = "localLevel", regression = FALSE) {
  predictors <- if (regression) c("x_negative", "x_noise") else character()
  list(dependent = "y", covariates = predictors, fixedFactors = character(),
       modelTerms = lapply(predictors, function(x) list(components = x, isNuisance = FALSE)),
       autoregressiveComponent = FALSE, localLevelComponent = component == "localLevel",
       localLinearTrendComponent = component == "localLinearTrend",
       semiLocalLinearTrendComponent = component == "semilocalTrend",
       dynamicRegressionComponent = FALSE, seasonalities = NULL,
       mcmcDraws = 40L, seed = 123, expectedPredictors = 1, mcmcTimeoutSeconds = 120)
}

test_that("BSTS fits level components without removing missing time steps", {
  fit <- getFromNamespace(".bstsResultsHelper", "jaspTimeSeries")
  patterns <- list(leading = c(1L, 2L), internal = 37L,
                   trailing = c(79L, 80L), mixed = c(1L, 2L, 37L, 79L, 80L))
  for (component in c("localLevel", "semilocalTrend")) {
    for (regression in c(FALSE, TRUE)) {
      options <- .bstsInitializationTestOptions(component, regression)
      optionsBefore <- serialize(options, NULL)
      for (pattern in names(patterns)) {
        missing <- patterns[[pattern]]
        data <- .bstsInitializationTestData()
        data$y[missing] <- NA_real_
        dataBefore <- serialize(data, NULL)
        set.seed(123)
        result <- fit(data, options)

        expect_s3_class(result, "bsts")
        expect_equal(result$niter, options$mcmcDraws)
        expect_identical(as.numeric(result$original.series), data$y)
        expect_equal(dim(result$state.contributions)[3L], nrow(data))
        priorName <- if (component == "localLevel") "initial.state.prior" else "initial.level.prior"
        prior <- result$state.specification[[1L]][[priorName]]
        # The first observed position is known for these fixtures; missing
        # positions still belong to the fitted series, including those before it.
        firstObserved <- if (pattern %in% c("leading", "mixed")) 3L else 1L
        expect_equal(prior$mu, data$y[firstObserved])
        expect_equal(prior$sigma, stats::sd(data$y, na.rm = TRUE))

        residuals <- bsts::residuals.bsts(result, burn = 10L)
        expect_equal(dim(residuals), c(options$mcmcDraws - 10L, nrow(data)))
        expect_identical(unname(which(colSums(!is.na(residuals)) == 0L)), missing)
        expect_true(all(is.finite(residuals[, -missing, drop = FALSE])))
        expect_true(all(is.finite(result$sigma.obs)))
        expect_identical(serialize(data, NULL), dataBefore)
        expect_identical(serialize(options, NULL), optionsBefore)
      }
    }
  }
})

test_that("BSTS complete-data level priors and posterior draws remain unchanged", {
  fit <- getFromNamespace(".bstsResultsHelper", "jaspTimeSeries")
  data <- .bstsInitializationTestData()
  for (component in c("localLevel", "semilocalTrend")) {
    for (regression in c(FALSE, TRUE)) {
      options <- .bstsInitializationTestOptions(component, regression)
      set.seed(123)
      actual <- fit(data, options)

      set.seed(123)
      # Reproduce the original constructor calls on complete data, independently
      # of the module's initialization preparation.
      state <- if (component == "localLevel")
        bsts::AddLocalLevel(list(), y = data$y)
      else
        bsts::AddSemilocalLinearTrend(list(), y = data$y)
      formula <- if (regression) stats::reformulate(options$covariates, response = "y") else data$y
      expected <- bsts::bsts(
        formula = formula, data = data, state.specification = state,
        niter = options$mcmcDraws, ping = 0, timestamps = NULL, seed = options$seed,
        expected.model.size = options$expectedPredictors,
        model.options = bsts::BstsOptions(timeout.seconds = options$mcmcTimeoutSeconds))

      for (name in c("state.specification", "prior", "original.series", "sigma.obs",
                     "state.contributions", "one.step.prediction.errors",
                     "log.likelihood", "final.state", if (regression) "coefficients"))
        expect_identical(actual[[name]], expected[[name]])
    }
  }
})

test_that("BSTS residual plotting works after fitting a response with leading gaps", {
  data <- .bstsInitializationTestData()
  missing <- c(1L, 2L, 37L, 79L, 80L)
  data$y[missing] <- NA_real_
  options <- .bstsInitializationTestOptions(regression = TRUE)
  set.seed(123)
  fit <- getFromNamespace(".bstsResultsHelper", "jaspTimeSeries")(data, options)
  residuals <- bsts::residuals.bsts(fit, burn = 10L)

  builder <- getFromNamespace(".bstsResidualPlot", "jaspTimeSeries")
  scope <- new.env(parent = environment(builder))
  # Collect an ordinary R plot object without constructing native result objects.
  scope$createJaspPlot <- function(...) new.env(parent = emptyenv())
  environment(builder) <- scope
  plots <- new.env(parent = emptyenv())
  time <- seq_len(nrow(data))
  builder(plots, fit, list(residualPlot = TRUE, burn = 10L, time = time,
                          aggregatedStateAndErrorPlotsCiLevel = .95), ready = TRUE)
  built <- ggplot2::ggplot_build(plots$bstsResidualPlot$plotObject)
  ribbon <- built$data[[1L]]
  line <- built$data[[2L]]
  expect_equal(line$x, time)
  expect_equal(ribbon$x, time)
  expect_identical(which(is.na(line$y)), missing)
  expect_identical(which(is.na(ribbon$ymin)), missing)
  expect_identical(which(is.na(ribbon$ymax)), missing)
  observed <- setdiff(time, missing)
  expect_equal(line$y[observed], unname(colMeans(residuals[, observed, drop = FALSE])))
  expect_equal(ribbon$ymin[observed], unname(apply(residuals[, observed, drop = FALSE], 2,
                                                stats::quantile, probs = .025)))
  expect_equal(ribbon$ymax[observed], unname(apply(residuals[, observed, drop = FALSE], 2,
                                                stats::quantile, probs = .975)))
})

test_that("BSTS leaves the local-linear-trend prior's original time span intact", {
  data <- .bstsInitializationTestData()
  data$y[c(1L, 2L, 37L, 79L, 80L)] <- NA_real_
  options <- .bstsInitializationTestOptions("localLinearTrend", regression = TRUE)
  set.seed(123)
  actual <- getFromNamespace(".bstsResultsHelper", "jaspTimeSeries")(data, options)
  # This constructor's default initial slope uses the original series length.
  expected <- bsts::AddLocalLinearTrend(list(), y = data$y)
  expect_identical(actual$state.specification, expected)
  expect_identical(as.numeric(actual$original.series), data$y)
})

test_that("BSTS level initialization explains insufficient observed responses", {
  fit <- getFromNamespace(".bstsResultsHelper", "jaspTimeSeries")
  for (component in c("localLevel", "semilocalTrend")) {
    for (observed in c(0L, 1L)) {
      data <- .bstsInitializationTestData()
      data$y[] <- NA_real_
      if (observed == 1L) data$y[3L] <- 20
      options <- .bstsInitializationTestOptions(component)
      error <- tryCatch(fit(data, options), error = identity)
      expect_s3_class(error, "validationError")
      expect_identical(conditionMessage(error),
        "At least two observed values of the dependent variable are required to initialize a local level or semilocal trend component.")
    }
  }
})

# bsts-model-summary ----
# Deterministic draws exercise the real bsts summary without running MCMC.
.bstsSummaryTestFit <- function() {
  loadNamespace("bsts")
  structure(list(
    niter = 4L,
    family = "gaussian",
    sigma.obs = c(0.1, 0.2, 0.3, 0.4),
    original.series = c(1, 4, 2, 6),
    one.step.prediction.errors = matrix(seq_len(16) / 10, nrow = 4),
    has.regression = FALSE,
    timestamp.info = list(timestamps.are.trivial = TRUE, timestamps = 1:4)
  ), class = "bsts")
}

# Plain R output collector, not an internal JASP C++ result object.
.bstsSummaryTestTable <- function() {
  table <- new.env(parent = emptyenv())
  table$rows <- list()
  table$footnotes <- list()
  table$addRows <- function(row) table$rows[[length(table$rows) + 1L]] <- row
  table$addFootnote <- function(message, colNames) {
    table$footnotes[[length(table$footnotes) + 1L]] <- list(message = message, colNames = colNames)
  }
  table
}

test_that("BSTS preserves available summary statistics and the selected burn-in", {
  fill <- getFromNamespace(".bstsFillModelSummaryTable", "jaspTimeSeries")
  fit <- .bstsSummaryTestFit()
  before <- serialize(fit, NULL)
  for (burn in c(0, 1, 3)) {
    table <- .bstsSummaryTestTable()
    expected <- summary(fit, burn = burn)
    fill(table, fit, TRUE, burn)
    expect_identical(table$rows, list(list(resSd = expected$residual.sd,
      predSd = expected$prediction.sd, R2 = expected$rsquare, relGof = expected$relative.gof)))
    expect_length(table$footnotes, 0)
  }
  expect_identical(serialize(fit, NULL), before)
})

test_that("BSTS explains unavailable Harvey statistics for missing responses", {
  fill <- getFromNamespace(".bstsFillModelSummaryTable", "jaspTimeSeries")
  fit <- .bstsSummaryTestFit()
  fit$original.series[2] <- NA_real_
  before <- serialize(fit, NULL)
  expected <- summary(fit, burn = 1)
  table <- .bstsSummaryTestTable()
  fill(table, fit, TRUE, 1)
  expect_true(is.na(expected$relative.gof))
  expect_identical(table$rows, list(list(resSd = expected$residual.sd,
    predSd = expected$prediction.sd, R2 = expected$rsquare, relGof = ".")))
  expect_identical(table$footnotes, list(list(
    message = "Harvey's goodness of fit is unavailable when the dependent variable contains missing observations.",
    colNames = "relGof")))
  expect_identical(serialize(fit, NULL), before)
})

test_that("BSTS does not misattribute other undefined Harvey statistics to missing data", {
  fill <- getFromNamespace(".bstsFillModelSummaryTable", "jaspTimeSeries")
  fit <- .bstsSummaryTestFit()
  fit$original.series <- 1:4
  # Zero variance in the first differences and zero prediction SSE yield NaN.
  fit$one.step.prediction.errors[,] <- 0
  expect_true(is.nan(summary(fit, burn = 1)$relative.gof))
  table <- .bstsSummaryTestTable()
  fill(table, fit, TRUE, 1)
  expect_identical(table$rows[[1]]$relGof, ".")
  expect_identical(table$footnotes, list(list(
    message = "Harvey's goodness of fit could not be computed.", colNames = "relGof")))

  # Do not change the existing handling of an infinite (rather than NA) value.
  fit$one.step.prediction.errors[,] <- 1
  table <- .bstsSummaryTestTable()
  fill(table, fit, TRUE, 1)
  expect_identical(table$rows[[1]]$relGof, -Inf)
  expect_length(table$footnotes, 0)
})

test_that("BSTS does not populate a not-ready summary", {
  table <- .bstsSummaryTestTable()
  getFromNamespace(".bstsFillModelSummaryTable", "jaspTimeSeries")(table, NULL, FALSE, 0)
  expect_length(table$rows, 0)
  expect_length(table$footnotes, 0)
})

# bsts-namespace ----
test_that("cached BSTS summaries work in a fresh R process", {
  # A separate process is essential: earlier tests may already have loaded bsts.
  # Deterministic saved draws avoid running MCMC to test package loading.
  fit <- structure(list(
    niter = 4L,
    family = "gaussian",
    sigma.obs = c(0.1, 0.2, 0.3, 0.4),
    original.series = c(1, 4, 2, 6),
    one.step.prediction.errors = matrix(seq_len(16) / 10, nrow = 4),
    has.regression = TRUE,
    coefficients = cbind(first = c(100, 200, 1, 3), second = c(-100, 0, -2, 0)),
    prior = list(prior.inclusion.probabilities = c(0.5, 0.5)),
    timestamp.info = list(timestamps.are.trivial = TRUE, timestamps = 1:4)
  ), class = "bsts")

  scratch <- tempfile("bsts-namespace-")
  dir.create(scratch)
  on.exit(unlink(scratch, recursive = TRUE), add = TRUE)
  input <- file.path(scratch, "input.rds")
  output <- file.path(scratch, "output.rds")
  script <- file.path(scratch, "check.R")
  modulePath <- getNamespaceInfo(asNamespace("jaspTimeSeries"), "path")
  saveRDS(list(fit = fit, libraries = unique(c(dirname(modulePath), .libPaths()))), input)

  check <- quote({
    args <- commandArgs(trailingOnly = TRUE)
    saved <- readRDS(args[1L])
    .libPaths(saved$libraries, include.site = FALSE)
    stopifnot(!"bsts" %in% loadedNamespaces())
    loadNamespace("jaspTimeSeries")

    # Reuse the saved fit with manual burn-in and no predictions or refit.
    cached <- list(bstsMainContainer = list(bstsModelResults = list(object = saved$fit)))
    options <- getFromNamespace(".bstsBurnHelper", "jaspTimeSeries")(cached,
      list(burninMethod = "manual", burninManualDraws = 2, posteriorSummaryCiLevel = 0.95))
    collector <- function() {
      table <- new.env(parent = emptyenv())
      table$rows <- list()
      table$addRows <- function(row, ...) table$rows[[length(table$rows) + 1L]] <- row
      table$addFootnote <- function(...) invisible(NULL)
      table
    }
    model <- collector()
    coefficients <- collector()
    getFromNamespace(".bstsFillModelSummaryTable", "jaspTimeSeries")(model, saved$fit, TRUE, options$burn)
    getFromNamespace(".bstsFillCoefficientTable", "jaspTimeSeries")(saved$fit, coefficients, options, TRUE)
    saveRDS(list(burn = options$burn, model = model$rows, coefficients = coefficients$rows,
                 fit = cached$bstsMainContainer$bstsModelResults$object), args[2L])
  })
  writeLines(deparse(check, width.cutoff = 100L), script)
  rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
  log <- suppressWarnings(system2(rscript, shQuote(c("--vanilla", script, input, output)),
                                  stdout = TRUE, stderr = TRUE))
  status <- attr(log, "status")
  if (is.null(status)) status <- 0L
  expect_identical(status, 0L, info = paste(log, collapse = "\n"))
  if (status == 0L) {
    result <- readRDS(output)
    expect_equal(result$burn, 2)
    expect_length(result$model, 1L)
    expect_equal(result$model[[1L]]$resSd, mean(fit$sigma.obs[3:4]))
    expect_length(result$coefficients, 2L)
    expect_equal(vapply(result$coefficients, `[[`, "", "coef"), c("first", "second"))
    expect_equal(vapply(result$coefficients, `[[`, 0, "mean"), c(2, -1))
    expect_equal(vapply(result$coefficients, `[[`, 0, "postIncP"), c(1, 0.5))
    expect_identical(result$fit, fit)
  }
})

# bsts-null-model ----
.bstsNullFunction <- function(name) getFromNamespace(name, "jaspTimeSeries")

.bstsNullData <- function(n = 120L, seed = 20261111L) {
  set.seed(seed)
  x <- rnorm(n)
  data.frame(x = x, z = 0.8 * x + 0.6 * rnorm(n),
             f = factor(rep(c("a", "b", "c"), length.out = n)),
             y = 10 + cumsum(rnorm(n, 0, .2)) + 0.25 * x + rnorm(n))
}

.bstsNullTerms <- function(terms, ticked = character()) {
  lapply(terms, function(term) list(components = strsplit(term, ":", fixed = TRUE)[[1L]], isNuisance = term %in% ticked))
}

# Only the state names matter for the inclusion prior: bsts calls every level
# component "trend".
.bstsNullLevel <- list(list(name = "trend"))
.bstsNullNoLevel <- list(list(name = "Ar1"), list(name = "seasonal.4.1"))

test_that("null-model terms get prior inclusion probability 1 on all of their design columns", {
  inclusion <- .bstsNullFunction(".bstsPriorInclusionProbabilities")
  data <- .bstsNullData()
  formula <- y ~ x + z + f + x:z
  terms <- c("x", "z", "f", "x:z")
  # Design columns: (Intercept), x, z, fb, fc, x:z.
  result <- inclusion(formula, data, list(expectedPredictors = 1, modelTerms = .bstsNullTerms(terms, c("f", "x:z"))), .bstsNullLevel)
  expect_equal(result$probabilities, c(1 / 6, 1 / 6, 1 / 6, 1, 1, 1))
  expect_identical(result$nullModelColumns, c(FALSE, FALSE, FALSE, TRUE, TRUE, TRUE))
  # Other columns keep BoomSpikeSlab's default, including its cap at 1.
  result <- inclusion(formula, data, list(expectedPredictors = 2, modelTerms = .bstsNullTerms(terms, "x")), .bstsNullLevel)
  expect_equal(result$probabilities, c(1 / 3, 1, 1 / 3, 1 / 3, 1 / 3, 1 / 3))
  result <- inclusion(formula, data, list(expectedPredictors = 7, modelTerms = .bstsNullTerms(terms, "x")), .bstsNullLevel)
  expect_equal(result$probabilities, rep(1, 6))
  # Nothing ticked, an older analysis without the field, or no regression: bsts' own default.
  expect_null(inclusion(formula, data, list(expectedPredictors = 1, modelTerms = .bstsNullTerms(terms)), .bstsNullLevel))
  expect_null(inclusion(formula, data, list(expectedPredictors = 1, modelTerms = lapply(terms, function(t) list(components = t))), .bstsNullLevel))
  expect_null(inclusion(data$y, data, list(expectedPredictors = 1, modelTerms = .bstsNullTerms(terms, "x")), .bstsNullLevel))
  for (size in list(0, -1, NA_real_))
    expect_error(inclusion(formula, data, list(expectedPredictors = size, modelTerms = .bstsNullTerms(terms, "x")), .bstsNullLevel),
                 "must be larger than 0")
})

test_that("null-model interactions are matched regardless of the order of their variables", {
  inclusion <- .bstsNullFunction(".bstsPriorInclusionProbabilities")
  data <- .bstsNullData()
  # Each case: formula as built from the model terms, the terms with their
  # stored component order, the ticked term, and the design column names that
  # must be forced in. R relabels interactions in formula order (x:z, f:x).
  cases <- list(
    list(formula = y ~ x + z + z:x, terms = list(c("x"), c("z"), c("z", "x")), ticked = "z:x", forced = "x:z"),
    list(formula = y ~ z + x + x:z, terms = list(c("z"), c("x"), c("x", "z")), ticked = "x:z", forced = "z:x"),
    list(formula = y ~ f + x + x:f, terms = list(c("f"), c("x"), c("x", "f")), ticked = "x:f", forced = c("fb:x", "fc:x")),
    list(formula = y ~ x + f + x:f, terms = list(c("x"), c("f"), c("x", "f")), ticked = "x:f", forced = c("x:fb", "x:fc")),
    list(formula = y ~ x + f + x:f, terms = list(c("x"), c("f"), c("x", "f")), ticked = "f", forced = c("fb", "fc"))
  )
  for (case in cases) {
    modelTerms <- lapply(case$terms, function(components)
      list(components = components, isNuisance = identical(paste(components, collapse = ":"), case$ticked)))
    result <- inclusion(case$formula, data, list(expectedPredictors = 1, modelTerms = modelTerms), .bstsNullLevel)
    frame <- stats::model.frame(case$formula, data)
    columns <- colnames(stats::model.matrix(attr(frame, "terms"), frame))
    expect_setequal(columns[result$nullModelColumns], case$forced)
    expect_true(all(result$probabilities[columns %in% case$forced] == 1))
    expect_true(all(result$probabilities[!columns %in% case$forced] == 1 / length(columns)))
  }
  # A ticked term that is not in the model gives a clear message.
  modelTerms <- list(list(components = "x", isNuisance = FALSE), list(components = c("x", "w"), isNuisance = TRUE))
  expect_error(inclusion(y ~ x, data, list(expectedPredictors = 1, modelTerms = modelTerms), .bstsNullLevel),
               "not part of the model: x:w")
})

test_that("the inclusion vector reproduces bsts' default prior exactly when it is not modified", {
  skip_if_not_installed("bsts")
  data <- .bstsNullData()
  fit <- function(...) bsts::bsts(y ~ x + z + f, data = data, state.specification = bsts::AddLocalLevel(list(), data$y),
                                  niter = 300, ping = 0, seed = 3, ...)
  default <- fit(expected.model.size = 1)
  explicit <- fit(expected.model.size = 1, prior.inclusion.probabilities = rep(1 / 5, 5))
  expect_identical(explicit$prior$prior.inclusion.probabilities, default$prior$prior.inclusion.probabilities)
  expect_identical(explicit$coefficients, default$coefficients)
})

# Runs the analysis with covariates x and z, either with a local level or with
# only an AR(1) component (no level).
.bstsNullRun <- function(data, ticked, level = TRUE) {
  options <- jaspTools::analysisOptions("bayesianStateSpace")
  options$dependent <- "y"
  options$covariates <- c("x", "z")
  options$localLevelComponent <- level
  options$autoregressiveComponent <- !level
  options$posteriorSummaryTable <- TRUE
  options$mcmcDraws <- 1000
  options$seed <- 1
  options$modelTerms <- .bstsNullTerms(c("x", "z"), ticked)
  result <- jaspTools::runAnalysis("bayesianStateSpace", data[c("y", "x", "z")], options, view = FALSE, quiet = TRUE)
  expect_identical(result$status, "complete")
  table <- result$results$bstsMainContainer$collection$bstsMainContainer_bstsCoefficientSummaryTable
  fits <- Filter(function(value) inherits(value, "bsts"), result$state$other)
  rowNotes <- Filter(function(note) length(note$rows) > 0L, table$footnotes)
  list(rows = setNames(table$data, vapply(table$data, function(row) row$coef, character(1L))),
       notes = vapply(table$footnotes, function(note) note$text, character(1L)),
       rowNotes = setNames(vapply(rowNotes, function(note) note$text, character(1L)),
                           vapply(rowNotes, function(note) unlist(note$rows)[1L], character(1L))),
       fit = if (length(fits)) fits[[1L]] else NULL)
}

test_that("ticking Add to null model keeps the predictor in every draw and conditions the others on it", {
  data <- .bstsNullData()
  run <- function(ticked) .bstsNullRun(data, ticked)
  free <- run(character())
  fixed <- run("x")
  expect_equal(free$rows$x$priorIncP, 1 / 3)
  expect_lt(free$rows$x$postIncP, 1)
  expect_false(any(grepl("added to the null model", free$notes, fixed = TRUE)))

  expect_equal(fixed$rows$x$priorIncP, 1)
  expect_equal(fixed$rows$x$postIncP, 1)
  expect_identical(fixed$rows$x$BFinc, "")
  expect_true(any(grepl("added to the null model", fixed$notes, fixed = TRUE)))
  expect_false(any(grepl("Lower the expected number of predictors", fixed$notes, fixed = TRUE)))
  expect_equal(fixed$rows$z$priorIncP, 1 / 3)
  expect_true(is.numeric(fixed$rows$z$BFinc))
  # Column names are encoded inside the analysis; the fit records which columns are in the null model.
  expect_false(is.null(fixed$fit))
  expect_identical(attr(fixed$fit, "bstsNullModelColumns"), c(FALSE, TRUE, FALSE))
  expect_equal(fixed$fit$prior$prior.inclusion.probabilities, c(1 / 3, 1, 1 / 3))
  expect_true(all(fixed$fit$coefficients[, 2L] != 0))
  expect_null(attr(free$fit, "bstsNullModelColumns"))
  # With a level, bsts absorbs the intercept: its prior is left at the default.
  expect_null(attr(free$fit, "bstsInterceptInNullModel"))
  expect_identical(attr(fixed$fit, "bstsInterceptInNullModel"), c(FALSE, FALSE, FALSE))
  expect_false(any(grepl("the intercept is part of the null model", c(free$notes, fixed$notes), fixed = TRUE)))
})

test_that("without a level component the intercept is in every model, with or without null-model terms", {
  inclusion <- .bstsNullFunction(".bstsPriorInclusionProbabilities")
  data <- .bstsNullData()
  formula <- y ~ x + z + f + x:z
  terms <- c("x", "z", "f", "x:z")
  # Design columns: (Intercept), x, z, fb, fc, x:z.
  result <- inclusion(formula, data, list(expectedPredictors = 1, modelTerms = .bstsNullTerms(terms)), .bstsNullNoLevel)
  expect_equal(result$probabilities, c(1, rep(1 / 6, 5)))
  expect_identical(result$interceptColumn, c(TRUE, rep(FALSE, 5)))
  expect_identical(result$nullModelColumns, rep(FALSE, 6))
  result <- inclusion(formula, data, list(expectedPredictors = 1, modelTerms = .bstsNullTerms(terms, "f")), .bstsNullNoLevel)
  expect_equal(result$probabilities, c(1, 1 / 6, 1 / 6, 1, 1, 1 / 6))
  expect_identical(result$nullModelColumns, c(FALSE, FALSE, FALSE, TRUE, TRUE, FALSE))
  expect_identical(result$interceptColumn, c(TRUE, rep(FALSE, 5)))
  result <- inclusion(formula, data, list(expectedPredictors = 7, modelTerms = .bstsNullTerms(terms)), .bstsNullNoLevel)
  expect_equal(result$probabilities, rep(1, 6))
  # A level keeps bsts' default for the intercept; no regression leaves nothing to set.
  expect_null(inclusion(formula, data, list(expectedPredictors = 1, modelTerms = .bstsNullTerms(terms)), .bstsNullLevel))
  expect_identical(inclusion(formula, data, list(expectedPredictors = 1, modelTerms = .bstsNullTerms(terms, "f")),
                             .bstsNullLevel)$interceptColumn, rep(FALSE, 6))
  expect_null(inclusion(data$y, data, list(expectedPredictors = 1, modelTerms = .bstsNullTerms(terms)), .bstsNullNoLevel))
})

test_that("only bsts' local level and trend components count as a level component", {
  skip_if_not_installed("bsts")
  hasLevel <- .bstsNullFunction(".bstsHasLevelComponent")
  data <- .bstsNullData()
  y <- data$y
  expect_true(hasLevel(bsts::AddLocalLevel(list(), y)))
  expect_true(hasLevel(bsts::AddLocalLinearTrend(list(), y)))
  expect_true(hasLevel(bsts::AddSemilocalLinearTrend(list(), y)))
  expect_true(hasLevel(bsts::AddSeasonal(bsts::AddLocalLevel(list(), y), y, nseasons = 4)))
  expect_false(hasLevel(bsts::AddAr(list(), y, lags = 1)))
  expect_false(hasLevel(bsts::AddAutoAr(list(), y, lags = 2)))
  expect_false(hasLevel(bsts::AddSeasonal(list(), y, nseasons = 4)))
  expect_false(hasLevel(bsts::AddDynamicRegression(list(), y ~ x, data = data)))
  expect_false(hasLevel(list()))
})

test_that("without a level component the analysis keeps the intercept in every draw and explains it", {
  data <- .bstsNullData()
  interceptNote <- "the intercept is part of the null model"
  for (ticked in list(character(), "x")) {
    run <- .bstsNullRun(data, ticked, level = FALSE)
    intercept <- run$rows[["(Intercept)"]]
    expect_equal(intercept$priorIncP, 1)
    expect_equal(intercept$postIncP, 1)
    expect_identical(intercept$BFinc, "")
    expect_match(run$rowNotes[["(Intercept)"]], interceptNote, fixed = TRUE)
    expect_equal(run$rows$z$priorIncP, 1 / 3)
    expect_identical(attr(run$fit, "bstsInterceptInNullModel"), c(TRUE, FALSE, FALSE))
    expect_equal(run$fit$prior$prior.inclusion.probabilities, c(1, if ("x" %in% ticked) 1 else 1 / 3, 1 / 3))
    expect_true(all(run$fit$coefficients[, "(Intercept)"] != 0))
    if ("x" %in% ticked) {
      expect_match(run$rowNotes[["x"]], "added to the null model", fixed = TRUE)
    } else {
      expect_equal(run$rows$x$priorIncP, 1 / 3)
      expect_false(any(grepl("added to the null model", run$notes, fixed = TRUE)))
    }
  }
})

test_that("a null-model column that bsts sets to prior 0 gets the prior-0 note, not the null-model note", {
  note <- .bstsNullFunction(".bstsInclusionBayesFactorNote")
  expect_match(note(FALSE, 0, 0, 100L, inNullModel = TRUE)$message, "prior inclusion probability is 0", fixed = TRUE)
  expect_match(note(FALSE, 1, 1, 100L, inNullModel = TRUE)$message, "added to the null model", fixed = TRUE)

  skip_if_not_installed("bsts")
  # Factor combination f = c, g = v never occurs, so the column fc:gv is zero
  # in every observation and bsts sets its prior inclusion probability to 0.
  set.seed(5)
  data <- data.frame(f = factor(rep(c("a", "b", "c", "a", "b", "c"), 20)),
                     g = factor(rep(c("u", "u", "u", "v", "v", "u"), 20)))
  data$y <- 10 + cumsum(rnorm(120, 0, .2)) + rnorm(120)
  expect_identical(sum(data$f == "c" & data$g == "v"), 0L)
  options <- list(expectedPredictors = 1, modelTerms = list(
    list(components = "f", isNuisance = FALSE), list(components = "g", isNuisance = FALSE),
    list(components = c("f", "g"), isNuisance = TRUE)))
  formula <- y ~ f + g + f:g
  inclusion <- .bstsNullFunction(".bstsPriorInclusionProbabilities")(formula, data, options, .bstsNullLevel)
  fit <- bsts::bsts(formula, data = data, state.specification = bsts::AddLocalLevel(list(), data$y),
                    niter = 200, ping = 0, seed = 1, prior.inclusion.probabilities = inclusion$probabilities)
  attr(fit, "bstsNullModelColumns") <- inclusion$nullModelColumns

  table <- new.env(parent = emptyenv())
  table$rows <- table$footnotes <- list()
  table$addRows <- function(row, ...) table$rows[[length(table$rows) + 1L]] <- row
  table$addFootnote <- function(message, ...) table$footnotes[[length(table$footnotes) + 1L]] <- c(list(message = message), list(...))
  .bstsNullFunction(".bstsFillCoefficientTable")(fit, table, list(burn = 50, posteriorSummaryCiLevel = .95), TRUE)
  rows <- setNames(table$rows, vapply(table$rows, function(row) row$coef, character(1L)))
  notes <- setNames(vapply(table$footnotes, function(note) note$message, character(1L)),
                    vapply(table$footnotes, function(note) note$rowNames, character(1L)))
  expect_equal(rows[["fc:gv"]]$priorIncP, 0)
  expect_match(notes[["fc:gv"]], "prior inclusion probability is 0", fixed = TRUE)
  expect_equal(rows[["fb:gv"]]$priorIncP, 1)
  expect_match(notes[["fb:gv"]], "added to the null model", fixed = TRUE)
})

# bsts-option-contract ----
.bstsContractQml <- function() {
  path <- system.file("qml", "bayesianStateSpace.qml", package = "jaspTimeSeries")
  stopifnot(nzchar(path))
  text <- paste(readLines(path, warn = FALSE), collapse = "\n")
  # Commented controls are deliberately inactive, even if their historical
  # dependency keys remain in the model container.
  text <- gsub("//[^\n]*", "", text)
  matches <- regmatches(text, gregexpr('\\bname\\s*:\\s*"[^"]+"', text, perl = TRUE))[[1L]]
  names <- unique(sub('.*"([^"]+)"$', "\\1", matches))
  list(names = names, path = path, defaults = jaspTools::analysisOptions("bayesianStateSpace"))
}

.bstsContractWalk <- function(expression, inspect) {
  inspect(expression)
  if (is.call(expression) || is.expression(expression)) {
    children <- as.list(expression)
    for (index in seq_along(children))
      if (!identical(children[[index]], quote(expr = )))
        .bstsContractWalk(children[[index]], inspect)
  }
  invisible(NULL)
}

.bstsContractOptionKeys <- function(functions, object) {
  keys <- character()
  for (fun in functions) .bstsContractWalk(body(fun), function(expression) {
    if (!is.call(expression) || length(expression) < 3L ||
        !identical(expression[[2L]], as.name(object))) return()
    operator <- as.character(expression[[1L]])[1L]
    if (operator == "$")
      keys <<- c(keys, as.character(expression[[3L]]))
    else if (operator %in% c("[", "[["))
      .bstsContractWalk(expression[[3L]], function(index) {
        if (is.character(index)) keys <<- c(keys, index)
      })
  })
  unique(keys)
}

.bstsContractRowKeys <- c("name", "number", "duration", "inverseGammaPriorSd",
                        "inverseGammaPriorN", "normalPriorMean", "normalPriorSd")

test_that("BSTS active controls, wrapper arguments, and R option keys agree", {
  qml <- .bstsContractQml()
  # Available lists do not serialize as analysis options; seasonal controls
  # serialize inside each seasonalities row, not as top-level options.
  active <- setdiff(qml$names, c("allVariablesList", "availableTerm", .bstsContractRowKeys))
  wrapper <- formals(jaspTimeSeries::bayesianStateSpace)
  framework <- c("data", "version", "formula", "isNuisance", "plotWidth", "plotHeight")
  # The wrapper is generated from the form (update-wrappers workflow), so it has
  # exactly the active controls: an inactive control cannot remain an argument.
  expect_setequal(setdiff(names(wrapper), framework), active)

  namespace <- asNamespace("jaspTimeSeries")
  names <- c("bayesianStateSpaceInternal", grep("^\\.bsts", ls(namespace, all.names = TRUE), value = TRUE))
  functions <- mget(names, namespace)
  # burn and time0 are deliberately constructed internally after fitting.
  expect_setequal(setdiff(.bstsContractOptionKeys(functions, "options"), c("burn", "time0")), active)
  expect_setequal(.bstsContractOptionKeys(functions, "seas"), .bstsContractRowKeys)
  expect_true(all(.bstsContractRowKeys %in% qml$names))
})

test_that("BSTS option naming preserves every QML and wrapper default", {
  defaults <- list(
    posteriorSummaryTable = FALSE, posteriorSummaryConditionalEstimates = FALSE,
    posteriorSummaryCiLevel = .95, expectedPredictors = 1,
    autoregressiveComponent = FALSE, autoregressiveLagSelectionMethod = "manual",
    autoregressiveLags = 1, autoregressiveMaxLags = 1, localLevelComponent = TRUE,
    localLinearTrendComponent = FALSE, semiLocalLinearTrendComponent = FALSE,
    dynamicRegressionComponent = FALSE, aggregatedStateAndErrorPlotsCiLevel = .95,
    aggregatedStatesPlot = FALSE, aggregatedStatesPlotObservationsShown = FALSE,
    componentStatesPlot = FALSE, residualPlot = FALSE, forecastErrorPlot = FALSE,
    predictionHorizon = 0, controlChartPlot = FALSE, controlChartPeriodEnd = 100,
    controlChartSigmaThreshold = 2, controlChartProbabilisticPlot = FALSE,
    mcmcDraws = 2000, mcmcTimeoutSeconds = 120, burninMethod = "auto",
    burninAutomaticProportion = .1, burninManualDraws = 0, seed = 1)
  qml <- .bstsContractQml()
  wrapper <- lapply(formals(jaspTimeSeries::bayesianStateSpace), eval)
  assignments <- c("dependent", "covariates", "fixedFactors", "time")
  nested <- c("modelTerms", "seasonalities")
  active <- setdiff(qml$names, c("allVariablesList", "availableTerm", .bstsContractRowKeys))
  expect_setequal(names(defaults), setdiff(active, c(assignments, nested)))
  # Native QML parsing keeps IntegerField values as integers. Compare their
  # values, independent of R storage type and analysisOptions' tracking metadata.
  qmlDefaults <- setNames(lapply(names(defaults), function(name) qml$defaults[[name]]), names(defaults))
  expect_equal(qmlDefaults, defaults)
  expect_identical(wrapper[names(defaults)], defaults)

  for (name in assignments) {
    value <- if (name %in% c("dependent", "time")) "" else list()
    # analysisOptions deliberately omits empty list options; the real form
    # recreates these when options are passed to runAnalysis.
    if (is.list(value)) expect_null(qml$defaults[[name]])
    else expect_identical(qml$defaults[[name]], value)
    expect_identical(wrapper[[name]], list(types = list(), value = value))
  }
  # The generated defaults of the nested lists: modelTerms is a variables list
  # whose rows are stored under "components", seasonalities a ComponentsList.
  nestedDefaults <- list(
    modelTerms    = list(optionKey = "components", types = list(), value = list()),
    seasonalities = list())
  for (name in nested) {
    expect_null(qml$defaults[[name]])
    expect_identical(wrapper[[name]], nestedDefaults[[name]])
  }
  # Row controls are initialized only when a seasonal component exists.
  # Let the real QML form populate an empty row rather than flattening its fields.
  seasonal <- jaspSyntax::parseQmlOptions(
    qml$path, options = '{"seasonalities":[{}]}',
    moduleName = "jaspTimeSeries", analysisName = "bayesianStateSpace",
    version = as.character(utils::packageVersion("jaspTimeSeries")), preloadData = FALSE,
    includeMeta = FALSE, includeTypeOptions = FALSE, isolated = FALSE)$seasonalities
  expect_length(seasonal, 1L)
  expect_equal(seasonal[[1L]][.bstsContractRowKeys],
    list(name = "", number = 2, duration = 1, inverseGammaPriorSd = .01,
         inverseGammaPriorN = .01, normalPriorMean = 0, normalPriorSd = .01))
  expect_identical(wrapper[c("plotWidth", "plotHeight")], list(plotWidth = 480, plotHeight = 320))
})

test_that("BSTS dependency declarations use current option names", {
  namespace <- asNamespace("jaspTimeSeries")
  functions <- mget(grep("^\\.bsts", ls(namespace, all.names = TRUE), value = TRUE), namespace)
  helpers <- functions[grepl("Dependencies$", names(functions))]
  dependencies <- unlist(lapply(helpers, function(fun) fun()), use.names = FALSE)
  for (fun in functions) .bstsContractWalk(body(fun), function(expression) {
    if (!is.call(expression) || !is.call(expression[[1L]])) return()
    method <- expression[[1L]]
    if (length(method) != 3L || !identical(method[[1L]], as.name("$")) ||
        !identical(method[[3L]], as.name("dependOn"))) return()
    # Inspect dependency arguments only; the receiver may itself contain a
    # string subscript naming the result container.
    for (argument in as.list(expression)[-1L])
      .bstsContractWalk(argument, function(value) {
        if (is.character(value)) dependencies <<- c(dependencies, value)
      })
  })
  active <- setdiff(.bstsContractQml()$names,
                   c("allVariablesList", "availableTerm", .bstsContractRowKeys))
  dormant <- c("distFam", "arSdPrior", "arSigmaGuess", "arSigmaWeight", "localLevelSdPrior",
               "localLevelSigmaGuess", "localLevelSigmaWeight", "lltLevelPrior", "lltLevelSigmaGuess",
               "lltLevelSigmaWeight", "lltSlopePrior", "lltSlopeSigmaGuess", "lltSlopeSigmaWeight")
  expect_setequal(setdiff(unique(dependencies), active), dormant)
  # Every option consumed by the fit refits the model, including fixed factors
  # and the MCMC timeout.
  expect_setequal(helpers$.bstsModelDependencies(), c(
    "dependent", "time", "covariates", "fixedFactors", "mcmcTimeoutSeconds", "expectedPredictors", "mcmcDraws", "seed", "modelTerms",
    "seasonalities", "autoregressiveComponent", "autoregressiveLagSelectionMethod",
    "autoregressiveLags", "autoregressiveMaxLags", "localLevelComponent", "localLinearTrendComponent",
    "semiLocalLinearTrendComponent", "dynamicRegressionComponent", dormant))
})

# bsts-plot-axes ----
# Exercise the real component builder with deterministic draws. In particular,
# bsts can give distinct model components the same name, "trend".
.bstsAxesFixture <- function(names = rep("trend", 3L), specification = TRUE) {
  centers <- rbind(7 + sin(seq_len(80L) / 10),
                   50 + seq_len(80L) / 10,
                   -30 + cos(seq_len(80L) / 10))
  offsets <- seq(-1, 1, length.out = 11L)
  state <- array(NA_real_, c(11L, 3L, 80L), dimnames = list(NULL, names, NULL))
  for (i in seq_len(3L))
    state[, i, ] <- outer(offsets * c(7, 2, .2)[i], centers[i, ], "+")
  fit <- list(niter = 11L, state.contributions = state)
  if (specification)
    fit$state.specification <- lapply(c("LocalLevel", "LocalLinearTrend", "SemilocalLinearTrend"),
                                     function(class) structure(list(), class = class))
  fit
}

.bstsAxesComponent <- function(fit, time) {
  builder <- getFromNamespace(".bstsComponentStatePlot", "jaspTimeSeries")
  scope <- new.env(parent = environment(builder))
  scope$createJaspPlot <- function(...) new.env(parent = emptyenv())
  environment(builder) <- scope
  output <- new.env(parent = emptyenv())
  builder(output, fit, list(burn = 1L, time = time), TRUE)
  output$bstsComponentStatePlot$plotObject
}

test_that("component plots retain every identically named trend component", {
  fit <- .bstsAxesFixture()
  original <- serialize(fit, NULL)
  plot <- .bstsAxesComponent(fit, 2000 + (seq_len(80L) - 1L) / 4)
  built <- ggplot2::ggplot_build(plot)
  expect_identical(as.character(built$layout$layout$component),
                   c("Local level", "Local linear trend", "Semi-local linear trend"))
  expect_equal(nrow(built$data[[1L]]), 240L)
  expect_equal(nrow(built$data[[2L]]), 240L)
  for (i in seq_len(3L)) {
    draws <- fit$state.contributions[-1L, i, ]
    line <- built$data[[2L]][as.integer(built$data[[2L]]$PANEL) == i, ]
    ribbon <- built$data[[1L]][as.integer(built$data[[1L]]$PANEL) == i, ]
    expect_equal(line$y, colMeans(draws))
    expect_equal(ribbon$ymin, apply(draws, 2, stats::quantile, probs = .025))
    expect_equal(ribbon$ymax, apply(draws, 2, stats::quantile, probs = .975))
    # Labelled ticks should bracket the entire ribbon, not just its center.
    ticks <- built$layout$panel_params[[i]]$y$get_breaks()
    ticks <- ticks[is.finite(ticks)]
    expect_lte(min(ticks), min(ribbon$ymin))
    expect_gte(max(ticks), max(ribbon$ymax))
  }
  expect_identical(serialize(fit, NULL), original)
})

test_that("duplicate or reserved component names cannot hide series", {
  for (names in list(rep("trend", 3L), c("time", "time 1", "trend"))) {
    fit <- .bstsAxesFixture(names, specification = FALSE)
    plot <- .bstsAxesComponent(fit, seq_len(80L))
    built <- ggplot2::ggplot_build(plot)
    expect_equal(nrow(built$layout$layout), 3L)
    expect_equal(nrow(built$data[[2L]]), 240L)
    for (i in seq_len(3L)) {
      line <- built$data[[2L]][as.integer(built$data[[2L]]$PANEL) == i, ]
      expect_equal(line$x, seq_len(80L))
      expect_equal(line$y, colMeans(fit$state.contributions[-1L, i, ]))
    }
  }
})

test_that("component endpoints remain labelled for small and constant ranges", {
  fit <- .bstsAxesFixture(c("level", "linear", "semi-local"))
  values <- list(seq(0, .7, length.out = 80L),
                 seq(-.1, .6, length.out = 80L), rep(0, 80L))
  for (i in seq_len(3L))
    fit$state.contributions[, i, ] <- rep(values[[i]], each = fit$niter)
  built <- ggplot2::ggplot_build(.bstsAxesComponent(fit, seq_len(80L)))
  for (i in seq_len(3L)) {
    panel <- built$layout$panel_params[[i]]
    ticks <- panel$y$get_breaks()
    ticks <- ticks[is.finite(ticks)]
    expect_lte(min(ticks), min(values[[i]]))
    expect_gte(max(ticks), max(values[[i]]))
    expect_true(all(diff(ticks) > diff(range(ticks)) * sqrt(.Machine$double.eps)))
    expect_gt(diff(panel$y.range), 0)
    expect_equal(built$data[[2L]]$y[as.integer(built$data[[2L]]$PANEL) == i], values[[i]])
  }
})

test_that("calendar component axes are capped without losing time values or conversion", {
  times <- list(as.Date("2024-01-01") + 0:79,
                as.POSIXct("2024-01-01 00:00:00", tz = "UTC") + (0:79) * 3600)
  fit <- .bstsAxesFixture(c("level", "linear", "semi-local"))
  for (time in times) {
    plot <- .bstsAxesComponent(fit, time)
    built <- ggplot2::ggplot_build(plot)
    expect_identical(plot$guides$guides$x$params$cap, "both")
    expect_identical(plot$guides$guides$y$params$cap, "both")
    expect_equal(built$data[[2L]]$x, rep(as.numeric(time), 3L))
    expect_s3_class(ggplot2::ggplotGrob(plot), "gtable")
    converted <- withCallingHandlers(
      jaspGraphs::convertGgplotToPlotly(plot, returnJSON = FALSE),
      warning = function(warning) {
        if (identical(conditionMessage(warning), "Coercing LHS to a list"))
          invokeRestart("muffleWarning")
      })
    expect_s3_class(converted, "plotly")
    expect_gt(length(converted$x$data), 0L)
  }
})

# bsts-plot-style ----
# These deterministic draws exercise the seven real plot builders, without
# sampling or constructing native result objects. These checks do not exercise
# the native image editor.
.bstsStyleFixture <- function(components = 3L, missing = integer()) {
  centers <- rbind(
    level = c(0, .2, .1, .3, 3, 3.2, 3.5, 3.7),
    trend = c(10, 11, 10, 11, 20, 21, 22, 23),
    seasonal = c(-100, -90, -95, -92, -70, -60, -50, -40)
  )[seq_len(components), , drop = FALSE]
  offsets <- c(-.3, -.2, -.1, .1, .2, .3)
  state <- array(NA_real_, c(length(offsets), components, ncol(centers)),
    dimnames = list(NULL, rownames(centers), NULL))
  for (component in seq_len(components))
    state[, component, ] <- outer(offsets * component, centers[component, ], "+")
  response <- colSums(centers) + c(-.5, .1, .7, .2, -.2, .3, .6, -.1)
  response[missing] <- NA_real_
  structure(list(niter = length(offsets), family = "gaussian",
    original.series = stats::ts(response), state.contributions = state,
    one.step.prediction.errors = outer(seq_along(offsets) / 10, c(-2, -1, 1, 2, 3, 1, -1, .5), "*"),
    sigma.obs = rep(1, length(offsets)), has.regression = FALSE,
    timestamp.info = list(timestamps.are.trivial = TRUE, timestamps = seq_along(response))),
    class = "bsts")
}

.bstsStyleOptions <- function(time = seq_len(8L), ...) utils::modifyList(list(
  burn = 1L, time = time, time0 = "Time", aggregatedStateAndErrorPlotsCiLevel = .8,
  aggregatedStatesPlot = TRUE, aggregatedStatesPlotObservationsShown = TRUE,
  componentStatesPlot = TRUE, residualPlot = TRUE, forecastErrorPlot = TRUE,
  predictionHorizon = 3L, controlChartPeriodEnd = 3L, controlChartSigmaThreshold = 2
), list(...))

.bstsStyleForecast <- function(fit) list(original.series = as.numeric(fit$original.series),
  mean = c(4, 5, 6), interval = rbind(c(3, 3.5, 4), c(5, 6.5, 8)))

.bstsStyleKinds <- c("aggregated", "component", "prediction", "threshold", "probability", "residual", "forecastError")
.bstsStyleTitles <- c(aggregated = "Aggregated State", component = "Component States",
  prediction = "Prediction Plot", threshold = "Threshold Plot", probability = "Probability Plot",
  residual = "Residual Plot", forecastError = "Forecast Error Plot")
.bstsStyleYLabels <- c(aggregated = "State contribution", component = "State contribution",
  prediction = "Observed and predicted values", threshold = "State contribution",
  probability = "Probability", residual = "Residual", forecastError = "Forecast error")

.bstsStyleBuild <- function(kind, fit, options, translate = identity) {
  functions <- c(aggregated = ".bstsAggregatedStatePlot", component = ".bstsComponentStatePlot",
    prediction = ".bstsCreatePredictionPlot", threshold = ".bstsFillControlPlotThreshold",
    probability = ".bstsFillControlPlotProbability", residual = ".bstsResidualPlot",
    forecastError = ".bstsForecastErrorPlot")
  keys <- c(aggregated = "bstsAggregatedStatePlot", component = "bstsComponentStatePlot",
    prediction = "bstsPredictionPlot", threshold = "bstsControlPlotThreshold",
    probability = "bstsControlPlotProbability", residual = "bstsResidualPlot",
    forecastError = "bstsForecastErrorPlot")
  builder <- getFromNamespace(functions[[kind]], "jaspTimeSeries")
  scope <- new.env(parent = environment(builder))
  scope$createJaspPlot <- function(title = "", height = 320, width = 480, ...) {
    output <- new.env(parent = emptyenv())
    output$title <- title
    output$height <- height
    output$width <- width
    output$dependOn <- function(dependencies) output$dependencies <- dependencies
    output
  }
  scope$createJaspHtml <- function(text, position, ...) list(text = text, position = position)
  scope$gettext <- function(message, ...) translate(message)
  environment(builder) <- scope
  output <- new.env(parent = emptyenv())
  if (kind == "prediction") {
    output$bstsModelResults <- list(object = fit)
    output$bstsModelPredictions <- list(object = .bstsStyleForecast(fit))
    builder(list(bstsMainContainer = output), options, TRUE)
  } else if (kind == "aggregated") {
    builder(output, fit, NULL, options, TRUE)
  } else {
    builder(output, fit, options, TRUE)
  }
  record <- output[[keys[[kind]]]]
  expect_s3_class(record$plotObject, "ggplot")
  list(record = record, plot = record$plotObject, built = ggplot2::ggplot_build(record$plotObject),
       note = output[["bstsControlPlotThresholdNote"]])
}

.bstsStyleLayer <- function(actual, geom) {
  index <- which(vapply(actual$plot$layers, function(layer) inherits(layer$geom, geom), logical(1L)))
  expect_length(index, 1L)
  actual$built$data[[index]]
}

.bstsStyleCheck <- function(actual) {
  theme <- jaspGraphs::themeJaspRaw()
  expect_equal(actual$plot$theme$text$family, theme$text$family)
  expect_equal(actual$plot$theme$text$size, theme$text$size)
  expect_s3_class(actual$plot$theme$panel.grid, "element_blank")
  expect_equal(actual$plot$theme$panel.border, theme$panel.border)
  expect_identical(actual$plot$theme$legend.position, "none")
  frames <- vapply(actual$plot$layers, function(layer) inherits(layer$geom, "GeomRangeFrame"), logical(1L))
  expect_equal(sum(frames), 1L)
  line <- .bstsStyleLayer(actual, "GeomLine")
  expect_true(all(line$colour == "black"))
  expect_true(all(line$linewidth == .7))
  if (any(vapply(actual$plot$layers, function(layer) inherits(layer$geom, "GeomRibbon"), logical(1L)))) {
    ribbon <- .bstsStyleLayer(actual, "GeomRibbon")
    expect_true(all(ribbon$fill == "grey70"))
    expect_true(all(ribbon$alpha == .5))
  }
}

test_that("all BSTS plot styles preserve posterior summaries and forecast values", {
  fit <- .bstsStyleFixture()
  before <- serialize(fit, NULL)
  options <- .bstsStyleOptions()
  keep <- seq_len(fit$niter) > options$burn
  total <- apply(fit$state.contributions[keep, , , drop = FALSE], c(1, 3), sum)
  residuals <- bsts::residuals.bsts(fit, burn = options$burn)
  errors <- fit$one.step.prediction.errors[keep, , drop = FALSE]
  stateMean <- colMeans(total)
  limit <- mean(stateMean[1:3]) + 2 * stats::sd(stateMean[1:3])
  forecast <- .bstsStyleForecast(fit)
  componentSummary <- function(fun, ...) unlist(lapply(seq_len(3L), function(component)
    apply(fit$state.contributions[keep, component, , drop = FALSE], 3, fun, ...)), use.names = FALSE)
  means <- list(aggregated = stateMean, component = componentSummary(mean),
    prediction = c(as.numeric(fit$original.series), forecast$mean), threshold = stateMean,
    probability = colMeans(total > limit), residual = colMeans(residuals), forecastError = colMeans(errors))
  for (kind in .bstsStyleKinds) {
    actual <- .bstsStyleBuild(kind, fit, options)
    .bstsStyleCheck(actual)
    expect_identical(actual$record$title, .bstsStyleTitles[[kind]])
    expect_identical(actual$plot$labels$y, .bstsStyleYLabels[[kind]])
    expect_identical(actual$plot$labels$x, if (kind == "prediction") "Observation step" else "Time")
    line <- .bstsStyleLayer(actual, "GeomLine")
    expect_equal(line$y, unname(means[[kind]]), tolerance = 1e-12)
    expectedTime <- if (kind == "prediction") 1:11 else rep(1:8, if (kind == "component") 3L else 1L)
    expect_equal(line$x, expectedTime)
    if (kind != "probability") {
      ribbon <- .bstsStyleLayer(actual, "GeomRibbon")
      if (kind == "prediction") {
        lower <- c(rep(NA_real_, 8L), forecast$interval[1, ])
        upper <- c(rep(NA_real_, 8L), forecast$interval[2, ])
      } else if (kind == "component") {
        lower <- componentSummary(stats::quantile, probs = .025)
        upper <- componentSummary(stats::quantile, probs = .975)
      } else {
        draws <- switch(kind, residual = residuals, forecastError = errors, total)
        probabilities <- if (kind == "threshold") c(.025, .975) else c(.1, .9)
        lower <- apply(draws, 2, stats::quantile, probs = probabilities[1L])
        upper <- apply(draws, 2, stats::quantile, probs = probabilities[2L])
      }
      expect_equal(ribbon$ymin, unname(lower), tolerance = 1e-12)
      expect_equal(ribbon$ymax, unname(upper), tolerance = 1e-12)
    } else {
      expect_equal(actual$plot$scales$get_scales("y")$limits, c(0, 1))
    }
  }
  expect_identical(serialize(fit, NULL), before)
})

test_that("BSTS plot axes preserve numeric, Date and POSIXct observation times", {
  fit <- .bstsStyleFixture()
  times <- list(2000 + cumsum(c(.1, .3, .2, .5, .1, .4, .2, .3)),
    as.Date("2098-01-01") + c(0, 1, 3, 6, 10, 15, 21, 28),
    as.POSIXct("2098-01-01 00:00:00", tz = "UTC") + c(0, 1, 3, 6, 10, 15, 21, 28) * 3600)
  for (time in times) for (kind in setdiff(.bstsStyleKinds, "prediction")) {
    actual <- .bstsStyleBuild(kind, fit, .bstsStyleOptions(time))
    line <- .bstsStyleLayer(actual, "GeomLine")
    expect_equal(line$x, rep(as.numeric(time), if (kind == "component") 3L else 1L))
    if (inherits(time, "Date"))
      expect_s3_class(actual$built$layout$panel_scales_x[[1L]], "ScaleContinuousDate")
    if (inherits(time, "POSIXct"))
      expect_s3_class(actual$built$layout$panel_scales_x[[1L]], "ScaleContinuousDatetime")
  }
  unassigned <- .bstsStyleBuild("prediction", fit, .bstsStyleOptions(time0 = ""))
  expect_identical(unassigned$plot$labels$x, "Time")
})

test_that("BSTS plots retain interactive conversion with numeric and calendar axes", {
  # Rangeframes ask jaspGraphs for editable numeric axis metadata during
  # conversion. Calendar axes use capped guides to keep their native scales.
  times <- list(seq_len(8L), as.Date("2098-01-01") + seq_len(8L),
    as.POSIXct("2098-01-01 00:00:00", tz = "UTC") + seq_len(8L) * 3600)
  for (time in times) for (kind in .bstsStyleKinds) {
    actual <- .bstsStyleBuild(kind, .bstsStyleFixture(), .bstsStyleOptions(time))
    calendarAxis <- inherits(time, c("Date", "POSIXt")) && kind != "prediction"
    frames <- vapply(actual$plot$layers, function(layer)
      inherits(layer$geom, "GeomRangeFrame"), logical(1L))
    expect_equal(sum(frames), if (calendarAxis) 0L else 1L)
    if (calendarAxis) {
      expect_identical(actual$plot$theme$axis.line$colour, "black")
      expect_equal(actual$plot$theme$axis.line$linewidth, jaspGraphs::getGraphOption("axisTickWidth"))
    }
    converted <- withCallingHandlers(
      jaspGraphs::convertGgplotToPlotly(actual$plot, returnJSON = FALSE),
      warning = function(warning) {
        # Existing upstream ribbon conversion emits this coercion warning.
        if (identical(conditionMessage(warning), "Coercing LHS to a list"))
          invokeRestart("muffleWarning")
      })
    expect_s3_class(converted, "plotly")
    expect_s3_class(converted, "htmlwidget")
    expect_gt(length(converted$x$data), 0L)
    expect_true(any(vapply(converted$x$data, function(trace)
      length(trace$x) > 0L && length(trace$y) > 0L, logical(1L))))
  }
})

test_that("BSTS component panels retain independent y ranges and gain usable height", {
  single <- .bstsStyleBuild("component", .bstsStyleFixture(1L), .bstsStyleOptions())
  multiple <- .bstsStyleBuild("component", .bstsStyleFixture(3L), .bstsStyleOptions())
  expect_gt(multiple$record$height, single$record$height)
  expect_equal(multiple$record$width, single$record$width)
  expect_length(multiple$built$layout$panel_scales_y, 3L)
  expect_length(multiple$built$layout$panel_scales_x, 1L)
  ranges <- lapply(multiple$built$layout$panel_scales_y, function(scale) scale$range$range)
  expect_length(unique(ranges), 3L)
  expect_true(all(vapply(multiple$built$layout$panel_params, function(panel)
    identical(panel$x.range, multiple$built$layout$panel_params[[1L]]$x.range), logical(1L))))
  expect_false(identical(multiple$plot$theme$axis.text.x$angle, -90))
})

test_that("BSTS neutral bands preserve missing response gaps", {
  missing <- c(1L, 4L, 8L)
  fit <- .bstsStyleFixture(missing = missing)
  for (kind in c("aggregated", "residual", "prediction")) {
    actual <- .bstsStyleBuild(kind, fit, .bstsStyleOptions())
    if (kind == "aggregated") {
      points <- .bstsStyleLayer(actual, "GeomPoint")
      expect_identical(which(is.na(points$y)), missing)
      expect_false(anyNA(.bstsStyleLayer(actual, "GeomLine")$y))
    } else {
      line <- .bstsStyleLayer(actual, "GeomLine")
      expect_identical(which(is.na(line$y)), missing)
      if (kind == "residual") {
        ribbon <- .bstsStyleLayer(actual, "GeomRibbon")
        expect_identical(which(is.na(ribbon$ymin)), missing)
        expect_identical(which(is.na(ribbon$ymax)), missing)
      }
    }
  }
})

test_that("BSTS threshold notes report the actual crossing outside the plot", {
  fit <- .bstsStyleFixture()
  for (time in list(2000 + seq_len(8L), as.Date("2098-01-01") + seq_len(8L))) {
    actual <- .bstsStyleBuild("threshold", fit, .bstsStyleOptions(time))
    expect_null(actual$plot$labels$caption)
    text <- actual$note$text
    expect_match(text, "<i>Note.</i> The lower bound", fixed = TRUE)
    total <- apply(fit$state.contributions[-1L, , , drop = FALSE], c(1, 3), sum)
    average <- colMeans(total)
    threshold <- mean(average[1:3]) + 2 * stats::sd(average[1:3])
    first <- which(apply(total, 2, stats::quantile, probs = .025) > threshold)[1L]
    expect_false(is.na(first))
    expect_match(text, as.character(time[first]), fixed = TRUE)
    expect_match(text, "95% state credible interval", fixed = TRUE)
    expect_equal(actual$note$position, 1.1)
  }
})

test_that("BSTS plot titles and axis labels pass through translation", {
  translate <- function(text) paste0("translated: ", text)
  for (kind in .bstsStyleKinds) {
    actual <- .bstsStyleBuild(kind, .bstsStyleFixture(), .bstsStyleOptions(), translate)
    expect_identical(actual$record$title, translate(.bstsStyleTitles[[kind]]))
    expect_identical(actual$plot$labels$y, translate(.bstsStyleYLabels[[kind]]))
    expect_identical(actual$plot$labels$x,
      translate(if (kind == "prediction") "Observation step" else "Time"))
  }
})

# bsts-residuals ----
# Deterministic state draws exercise the actual bsts residual method and plot
# builder without making the regression test depend on a sampled model.
.bstsResidualTestFit <- function(missing = integer()) {
  response <- c(4, 7, 3, 9, 2, 8, 1, 6)
  residuals <- outer(c(-2, -1, 0, 1, 3), seq_along(response), function(draw, step) draw + step / 10)
  state <- sweep(residuals, 2, response, "+")
  response[missing] <- NA_real_
  list(
    fit = structure(list(
      family = "gaussian", niter = nrow(residuals),
      original.series = stats::ts(response),
      state.contributions = array(state, dim = c(nrow(state), 1L, ncol(state))),
      timestamp.info = list(timestamps.are.trivial = TRUE)
    ), class = "bsts"),
    residuals = residuals
  )
}

.bstsResidualTestPlot <- function(fit, burn, ci = .95) {
  builder <- getFromNamespace(".bstsResidualPlot", "jaspTimeSeries")
  scope <- new.env(parent = environment(builder))
  # A plain R collector, never a manually constructed native result object.
  scope$createJaspPlot <- function(...) new.env(parent = emptyenv())
  environment(builder) <- scope
  plots <- new.env(parent = emptyenv())
  time <- seq(2001, by = .25, length.out = length(fit$original.series))
  builder(plots, fit, list(residualPlot = TRUE, burn = burn, time = time,
                          aggregatedStateAndErrorPlotsCiLevel = ci), ready = TRUE)
  list(plot = plots$bstsResidualPlot$plotObject, time = time)
}

test_that("BSTS residual intervals preserve internal and endpoint missing observations", {
  for (missing in list(c(3L, 6L), c(1L, 8L), c(1L, 4L, 8L))) {
    fixture <- .bstsResidualTestFit(missing)
    before <- serialize(fixture$fit, NULL)
    observed <- setdiff(seq_len(8L), missing)
    for (burn in c(0L, 2L, 4L)) {
      actual <- .bstsResidualTestPlot(fixture$fit, burn)
      built <- ggplot2::ggplot_build(actual$plot)
      ribbon <- built$data[[1L]]
      line <- built$data[[2L]]
      expect_equal(line$x, actual$time)
      expect_equal(ribbon$x, actual$time)
      expect_identical(which(is.na(line$y)), missing)
      expect_identical(which(is.na(ribbon$ymin)), missing)
      expect_identical(which(is.na(ribbon$ymax)), missing)
      # Missing time columns stay present. Observed summaries are the same
      # posterior summaries as before, including when just one draw remains.
      retained <- fixture$residuals[seq_len(5L) > burn, observed, drop = FALSE]
      expect_equal(line$y[observed], colMeans(retained), tolerance = 1e-12)
      expect_equal(ribbon$ymin[observed], unname(apply(retained, 2, stats::quantile, probs = .025)), tolerance = 1e-12)
      expect_equal(ribbon$ymax[observed], unname(apply(retained, 2, stats::quantile, probs = .975)), tolerance = 1e-12)
      expect_identical(serialize(fixture$fit, NULL), before)
    }
  }
})

test_that("BSTS complete-data residual summaries retain their values and interval level", {
  fixture <- .bstsResidualTestFit()
  for (ci in c(.8, .95)) {
    for (burn in c(0L, 2L, 4L)) {
      actual <- .bstsResidualTestPlot(fixture$fit, burn, ci)
      built <- ggplot2::ggplot_build(actual$plot)
      retained <- fixture$residuals[seq_len(5L) > burn, , drop = FALSE]
      expect_equal(built$data[[2L]]$x, actual$time)
      expect_equal(built$data[[2L]]$y, colMeans(retained), tolerance = 1e-12)
      expect_equal(built$data[[1L]]$ymin, unname(apply(retained, 2, stats::quantile, probs = (1 - ci) / 2)), tolerance = 1e-12)
      expect_equal(built$data[[1L]]$ymax, unname(apply(retained, 2, stats::quantile, probs = 1 - (1 - ci) / 2)), tolerance = 1e-12)
    }
  }
})

# bsts-runner ----
.bstsRunnerFixture <- function() {
  scope <- new.env(parent = baseenv())
  scope$outputFiles <- scope$nestedFiles <- character()
  scope$outputExistedAtExit <- logical()
  scope$nestedHelper <- function() {
    path <- tempfile()
    writeLines("nested helper artifact", path)
    nestedFiles <<- c(nestedFiles, path)
  }
  environment(scope$nestedHelper) <- scope
  scope$runner <- function(value, fail = FALSE) {
    path <- tempfile()
    outputFiles <<- c(outputFiles, path)
    sink(path)
    on.exit({
      sink(NULL)
      outputExistedAtExit <<- c(outputExistedAtExit, file.exists(path))
    }, add = TRUE)
    cat("discarded analysis output\n")
    nestedHelper()
    if (fail) stop("runner failed", call. = FALSE)
    invisible(value)
  }
  environment(scope$runner) <- scope
  scope
}

test_that("BSTS runner removes only its own output file after normal return", {
  fixture <- .bstsRunnerFixture()
  unrelated <- tempfile()
  writeLines("unrelated artifact", unrelated)
  on.exit(unlink(c(unrelated, fixture$outputFiles, fixture$nestedFiles)), add = TRUE)
  local_mocked_bindings(runAnalysis = fixture$runner, .package = "jaspTools")

  expected <- list(status = "complete", estimates = c(1.25, -0.5))
  actual <- withVisible(runBsts(value = expected))
  expect_identical(actual$value, expected)
  expect_false(actual$visible)
  expect_length(fixture$outputFiles, 1L)
  expect_identical(fixture$outputExistedAtExit, TRUE)
  expect_false(file.exists(fixture$outputFiles))
  expect_identical(readLines(unrelated), "unrelated artifact")
  expect_identical(readLines(fixture$nestedFiles), "nested helper artifact")
})

test_that("BSTS runner cleans its output after an error without swallowing the error", {
  fixture <- .bstsRunnerFixture()
  on.exit(unlink(c(fixture$outputFiles, fixture$nestedFiles)), add = TRUE)
  local_mocked_bindings(runAnalysis = fixture$runner, .package = "jaspTools")
  sinkDepth <- sink.number()

  expect_error(runBsts(value = NULL, fail = TRUE), "runner failed", fixed = TRUE)
  expect_identical(sink.number(), sinkDepth)
  expect_length(fixture$outputFiles, 1L)
  expect_identical(fixture$outputExistedAtExit, TRUE)
  expect_false(file.exists(fixture$outputFiles))
  expect_true(file.exists(fixture$nestedFiles))
})

test_that("repeated BSTS calls leave the original runner and helper environments unchanged", {
  fixture <- .bstsRunnerFixture()
  on.exit(unlink(c(fixture$outputFiles, fixture$nestedFiles)), add = TRUE)
  originalRunner <- fixture$runner
  local_mocked_bindings(runAnalysis = originalRunner, .package = "jaspTools")

  for (value in seq_len(3L)) {
    expect_identical(runBsts(value), value)
    expect_false(any(file.exists(fixture$outputFiles)))
    expect_true(all(file.exists(fixture$nestedFiles)))
    expect_identical(jaspTools::runAnalysis, originalRunner)
    expect_identical(environment(jaspTools::runAnalysis), fixture)
    expect_identical(environment(fixture$nestedHelper), fixture)
  }
  expect_length(fixture$outputFiles, 3L)
  expect_length(fixture$nestedFiles, 3L)
})

# bsts-samples ----
.bstsSamplesTestOptions <- function(samples) {
  list(dependent = "response", covariates = character(), fixedFactors = character(),
       autoregressiveComponent = FALSE, localLevelComponent = TRUE,
       localLinearTrendComponent = FALSE, semiLocalLinearTrendComponent = FALSE,
       dynamicRegressionComponent = FALSE, seasonalities = NULL,
       mcmcDraws = samples, seed = 123, expectedPredictors = 1, mcmcTimeoutSeconds = 120)
}

test_that("BSTS rejects invalid draw counts before constructing or sampling a model", {
  fit <- getFromNamespace(".bstsResultsHelper", "jaspTimeSeries")
  # An empty dataset makes an accidental attempt to prepare the model fail,
  # distinguishing early validation from a later error in the sampler.
  invalid <- list(NULL, numeric(), c(7, 25), NA_real_, NaN, Inf, -Inf,
                  0, -1, .5, 25.5, "25", TRUE, 1 + 1i, list(25))
  for (samples in invalid) {
    error <- tryCatch(fit(data.frame(), .bstsSamplesTestOptions(samples)), error = identity)
    expect_s3_class(error, "validationError")
    expect_identical(conditionMessage(error), "Desired MCMC draws must be a positive whole number.")
  }
})

test_that("BSTS completes requested draw counts that are not multiples of ten", {
  fit <- getFromNamespace(".bstsResultsHelper", "jaspTimeSeries")
  step <- seq_len(40L)
  data <- data.frame(response = 10 + .03 * step + sin(step / 2.7) + .4 * cos(step / 1.3))
  before <- serialize(data, NULL)
  for (samples in c(1L, 7L, 25L, 1005L)) {
    options <- .bstsSamplesTestOptions(samples)
    optionsBefore <- serialize(options, NULL)
    set.seed(123)
    result <- fit(data, options)
    expect_s3_class(result, "bsts")
    expect_equal(result$niter, samples)
    expect_length(result$sigma.obs, samples)
    expect_equal(dim(result$state.contributions)[1L], samples)
    expect_true(all(is.finite(result$sigma.obs)))
    expect_identical(serialize(options, NULL), optionsBefore)
    expect_identical(serialize(data, NULL), before)
  }
})

test_that("BSTS disabling console progress preserves posterior draws and burn-in rules", {
  fit <- getFromNamespace(".bstsResultsHelper", "jaspTimeSeries")
  resolveBurn <- getFromNamespace(".bstsResolveBurn", "jaspTimeSeries")
  step <- seq_len(40L)
  data <- data.frame(response = 10 + .03 * step + sin(step / 2.7) + .4 * cos(step / 1.3))
  options <- .bstsSamplesTestOptions(40)
  set.seed(123)
  actual <- fit(data, options)
  set.seed(123)
  # Reference call uses the previous bsts default ping = niter / 10.
  invisible(capture.output(expected <- bsts::bsts(
    formula = data$response, data = data,
    state.specification = bsts::AddLocalLevel(list(), data$response),
    niter = options$mcmcDraws, timestamps = NULL, seed = options$seed,
    expected.model.size = options$expectedPredictors,
    model.options = bsts::BstsOptions(timeout.seconds = options$mcmcTimeoutSeconds))))
  for (name in c("sigma.obs", "state.contributions", "one.step.prediction.errors",
                 "log.likelihood", "final.state"))
    expect_identical(actual[[name]], expected[[name]])
  expect_equal(resolveBurn(actual, list(burninMethod = "manual", burninManualDraws = 0)), 0)
  expect_error(resolveBurn(actual, list(burninMethod = "manual", burninManualDraws = 40)),
               "leaving at least one", fixed = TRUE)
})

# bsts-seed ----
test_that("BSTS seed changes invalidate the model container and its cached fit", {
  dependencies <- getFromNamespace(".bstsModelDependencies", "jaspTimeSeries")()
  expect_true("seed" %in% dependencies)

  builder <- getFromNamespace(".bstsCreateContainerMain", "jaspTimeSeries")
  scope <- new.env(parent = environment(builder))
  # Plain R collector checks the actual dependency declaration.
  container <- new.env(parent = emptyenv())
  container$dependOn <- function(dependencies) container$dependencies <- dependencies
  scope$createJaspContainer <- function(...) container
  environment(builder) <- scope
  results <- new.env(parent = emptyenv())
  builder(results, list(), TRUE)
  expect_identical(results$bstsMainContainer$dependencies, dependencies)
  expect_true("seed" %in% results$bstsMainContainer$dependencies)
})

test_that("BSTS fixed-factor and timeout changes invalidate the cached fit", {
  dependencies <- getFromNamespace(".bstsModelDependencies", "jaspTimeSeries")()
  # Both are consumed by .bstsResultsHelper: fixed factors enter the formula and
  # the timeout bounds sampling, so changing either must refit.
  expect_true(all(c("fixedFactors", "mcmcTimeoutSeconds") %in% dependencies))
})

# bsts-threshold-note ----
.bstsThresholdNoteFixture <- function() {
  state <- array(outer(c(-.3, -.2, -.1, .1, .2, .3), c(0, 1, 0, 5, 6, 7), "+"),
                 dim = c(6L, 1L, 6L))
  list(state.contributions = state, niter = 6L)
}

.bstsThresholdNoteOptions <- function(time = seq_len(6L), ...) {
  utils::modifyList(list(time = time, burn = 1L, controlChartPeriodEnd = 3L,
    controlChartSigmaThreshold = 2, controlChartPlot = TRUE,
    controlChartProbabilisticPlot = TRUE), list(...))
}

.bstsThresholdNoteScope <- function() {
  scope <- new.env(parent = asNamespace("jaspTimeSeries"))
  for (name in c(".bstsCreateControlPlots", ".bstsFillControlPlotThreshold",
                 ".bstsFillControlPlotProbability")) {
    fun <- getFromNamespace(name, "jaspTimeSeries")
    environment(fun) <- scope
    scope[[name]] <- fun
  }
  scope$createJaspPlot <- scope$createJaspContainer <- function(...) {
    object <- list2env(list(...), parent = emptyenv())
    object$dependOn <- function(dependencies) object$dependencies <- dependencies
    object$setError <- function(message) object$error <- message
    object
  }
  scope$createJaspHtml <- function(...) list(...)
  scope
}

.bstsThresholdNoteRun <- function(options = .bstsThresholdNoteOptions(), ready = TRUE,
                                  fit = .bstsThresholdNoteFixture()) {
  scope <- .bstsThresholdNoteScope()
  main <- new.env(parent = emptyenv())
  main$bstsModelResults <- list(object = fit)
  scope$.bstsCreateControlPlots(list(bstsMainContainer = main), options, ready)
  main$bstsControlPlots
}

test_that("BSTS threshold explanations are separate notes immediately below the plot", {
  times <- list(2000 + seq_len(6L) / 4,
    as.Date("2024-01-01") + 0:5,
    as.POSIXct("2024-01-01 00:00:00", tz = "UTC") + (0:5) * 3600)
  for (time in times) {
    result <- .bstsThresholdNoteRun(.bstsThresholdNoteOptions(time))
    note <- result$bstsControlPlotThresholdNote
    expect_match(note$text, "<i>Note.</i> The lower bound of the 95% state credible interval", fixed = TRUE)
    expect_match(note$text, "upper control limit (2&sigma;)", fixed = TRUE)
    expect_match(note$text, paste0("at Time = ", as.character(time[4L]), "."), fixed = TRUE)
    expect_null(result$bstsControlPlotThreshold$plotObject$labels$caption)
    expect_lt(result$bstsControlPlotThreshold$position, note$position)
    expect_lt(note$position, result$bstsControlPlotProbability$position)
    expect_equal(lengths(regmatches(note$text, gregexpr("<i>", note$text, fixed = TRUE))), 1L)
  }
})

test_that("BSTS threshold notes distinguish no crossing and changed control settings", {
  result <- .bstsThresholdNoteRun(.bstsThresholdNoteOptions(controlChartSigmaThreshold = 100))
  expect_match(result$bstsControlPlotThresholdNote$text,
    "does not exceed the upper control limit (100&sigma;) at any time point.", fixed = TRUE)
  expect_false(grepl("at Time =", result$bstsControlPlotThresholdNote$text, fixed = TRUE))

  changedSigma <- .bstsThresholdNoteRun(.bstsThresholdNoteOptions(controlChartSigmaThreshold = 10))
  expect_match(changedSigma$bstsControlPlotThresholdNote$text, "at Time = 6.", fixed = TRUE)
  changedPeriod <- .bstsThresholdNoteRun(.bstsThresholdNoteOptions(controlChartPeriodEnd = 4L))
  expect_match(changedPeriod$bstsControlPlotThresholdNote$text, "at Time = 6.", fixed = TRUE)

  # Equality is not a crossing: the existing comparison is strictly greater.
  fit <- .bstsThresholdNoteFixture()
  fit$state.contributions[] <- 0
  equalLimit <- .bstsThresholdNoteRun(fit = fit)
  expect_match(equalLimit$bstsControlPlotThresholdNote$text, "does not exceed", fixed = TRUE)
})

test_that("BSTS threshold notes inherit control dependencies and are absent without a valid plot", {
  result <- .bstsThresholdNoteRun()
  expect_true(all(c("time", "burninMethod", "burninAutomaticProportion", "burninManualDraws",
    "controlChartPlot", "controlChartPeriodEnd", "controlChartSigmaThreshold",
    "controlChartProbabilisticPlot") %in% result$dependencies))

  hidden <- .bstsThresholdNoteRun(.bstsThresholdNoteOptions(controlChartPlot = FALSE))
  expect_null(hidden$bstsControlPlotThreshold)
  expect_null(hidden$bstsControlPlotThresholdNote)
  expect_s3_class(hidden$bstsControlPlotProbability$plotObject, "ggplot")

  invalid <- .bstsThresholdNoteRun(.bstsThresholdNoteOptions(controlChartPeriodEnd = 1L))
  expect_match(invalid$bstsControlPlotThreshold$error, "Control period end", fixed = TRUE)
  expect_null(invalid$bstsControlPlotThresholdNote)
  expect_null(.bstsThresholdNoteRun(ready = FALSE))
})

test_that("BSTS threshold note text is translated as complete messages", {
  scope <- .bstsThresholdNoteScope()
  messages <- character()
  scope$gettextf <- function(fmt, ...) {
    messages <<- c(messages, fmt)
    paste0("translated: ", sprintf(fmt, ...))
  }
  for (sigma in c(2, 100)) {
    output <- new.env(parent = emptyenv())
    scope$.bstsFillControlPlotThreshold(output, .bstsThresholdNoteFixture(),
      .bstsThresholdNoteOptions(controlChartSigmaThreshold = sigma), TRUE)
    expect_match(output$bstsControlPlotThresholdNote$text, "translated: <i>Note.</i>", fixed = TRUE)
  }
  expect_length(unique(messages), 2L)
  expect_true(all(grepl("%1$.0f%%", messages, fixed = TRUE)))
  expect_true(all(grepl("%2$g", messages, fixed = TRUE)))
  expect_true(any(grepl("%3$s", messages, fixed = TRUE)))
})

# bsts-time-preparation ----
.bstsTimePreparationOptions <- function(regression = FALSE, dynamic = FALSE) {
  predictors <- if (regression) c("x", "group") else character()
  list(dependent = "y", time = "Time",
       covariates = if (regression) "x" else character(),
       fixedFactors = if (regression) "group" else character(),
       modelTerms = lapply(predictors, function(x) list(components = x, isNuisance = FALSE)),
       autoregressiveComponent = FALSE, localLevelComponent = TRUE,
       localLinearTrendComponent = FALSE, semiLocalLinearTrendComponent = FALSE,
       dynamicRegressionComponent = dynamic, seasonalities = NULL,
       mcmcDraws = 30L, seed = 123, expectedPredictors = 1,
       mcmcTimeoutSeconds = 120, predictionHorizon = 0L)
}

.bstsTimePreparationFixture <- function() {
  step <- seq_len(48L)
  group <- factor(rep(c("control", "treatment"), length.out = 48L),
                  levels = c("treatment", "control"))
  predictor <- sin(step / 4)
  data.frame(y = 20 + .03 * step - 1.4 * predictor +
               .9 * (group == "treatment") + .12 * cos(step * .8),
             Time = -3 + cumsum(rep(c(.1, .3, .2), 16L)),
             x = predictor, group = group,
             row.names = as.character(2L * step))
}

test_that("BSTS Time preparation sorts full rows without inferring gaps", {
  prepare <- getFromNamespace(".bstsPrepareData", "jaspTimeSeries")
  options <- .bstsTimePreparationOptions(regression = TRUE)
  # Spreadsheet identities intentionally differ from both input and Time order.
  input <- data.frame(y = c(NA_real_, 10, 20, NA_real_, 50),
                      Time = c(2001.8, -2.5, 2001.5, 2001.6, 4000),
                      x = c(3, 1, 2, 4, 5),
                      group = factor(c("b", "a", "c", "a", "b"),
                                     levels = c("c", "a", "b", "unused")),
                      extra = c("three", "one", "two", "four", "five"),
                      row.names = c("12", "4", "18", "7", "25"))
  before <- serialize(input, NULL)
  optionsBefore <- serialize(options, NULL)
  expected <- input[c(2L, 3L, 4L, 1L, 5L), , drop = FALSE]
  actual <- prepare(NULL, input, options, TRUE)

  expect_identical(actual$data, expected)
  expect_identical(actual$time, c(-2.5, 2001.5, 2001.6, 2001.8, 4000))
  expect_identical(which(is.na(actual$data$y)), c(3L, 4L))
  expect_identical(levels(actual$data$group), levels(input$group))
  expect_identical(serialize(input, NULL), before)
  expect_identical(serialize(options, NULL), optionsBefore)
  expect_identical(prepare(NULL, actual$data, options, TRUE), actual)
})

test_that("BSTS Time preparation preserves tied observation order and column classes", {
  prepare <- getFromNamespace(".bstsPrepareData", "jaspTimeSeries")
  input <- data.frame(y = c(10, 20, 30, 40, 50),
                      Time = c(2, 1, 2, 1, 3),
                      group = ordered(c("low", "high", "low", "high", "low")),
                      row.names = c("20", "2", "8", "17", "4"))
  expected <- input[c(2L, 4L, 1L, 3L, 5L), , drop = FALSE]
  actual <- prepare(NULL, input, .bstsTimePreparationOptions(), TRUE)
  expect_identical(actual$data, expected)
  expect_identical(actual$time, c(1, 1, 2, 2, 3))
  expect_identical(rownames(actual$data), c("2", "17", "20", "8", "4"))
  expect_true(is.ordered(actual$data$group))
})

test_that("BSTS Time accepts numeric text and unambiguous dates without changing step count", {
  prepare <- getFromNamespace(".bstsPrepareData", "jaspTimeSeries")
  dateText <- c("2020-03-17 12:00:00", "2020-01-10 12:00:00", "2020-02-01 12:00:00")
  dates <- as.POSIXct(dateText, format = "%Y-%m-%d %H:%M:%S", tz = "UTC")
  cases <- list(
    list(time = c("30", "-1.5", "2"), expected = c(-1.5, 2, 30)),
    list(time = factor(c("30", "-1.5", "2")), expected = c(-1.5, 2, 30)),
    list(time = dateText, expected = dates[c(2L, 3L, 1L)]),
    list(time = factor(dateText), expected = dates[c(2L, 3L, 1L)]),
    list(time = dates, expected = dates[c(2L, 3L, 1L)]),
    list(time = as.Date(dates), expected = as.POSIXct(as.Date(dates[c(2L, 3L, 1L)]), tz = "UTC")))
  for (case in cases) {
    input <- data.frame(y = c(30, 10, 20), Time = case$time,
                        row.names = c("9", "4", "12"))
    actual <- prepare(NULL, input, .bstsTimePreparationOptions(), TRUE)
    expect_identical(actual$data, input[c(2L, 3L, 1L), , drop = FALSE])
    expect_equal(actual$time, case$expected)
    expect_identical(nrow(actual$data), 3L)
  }
})

test_that("BSTS unusable or absent Time retains spreadsheet order and response gaps", {
  prepare <- getFromNamespace(".bstsPrepareData", "jaspTimeSeries")
  cases <- list(c("France", "Germany", "Italy"),
                c("01-10", "02-10", "03-10"),
                c("03/02/2020", "01/02/2020", "02/02/2020"),
                c("2020-01-01", "not-a-date", "2020-01-03"),
                c(3, NA_real_, 1), c(3, Inf, 1))
  for (time in cases) {
    input <- data.frame(y = c(10, NA_real_, 20), Time = time,
                        row.names = c("8", "2", "19"))
    actual <- prepare(NULL, input, .bstsTimePreparationOptions(), TRUE)
    expect_identical(actual$data, input)
    expect_identical(actual$time, seq_len(3L))
  }
  options <- .bstsTimePreparationOptions()
  options$time <- ""
  input <- data.frame(y = c(10, NA_real_, 20), row.names = c("8", "2", "19"))
  actual <- prepare(NULL, input, options, TRUE)
  expect_identical(actual$data, input)
  expect_identical(actual$time, seq_len(3L))
})

test_that("BSTS preparation clears stale Time notes when unassigned or not ready", {
  prepare <- getFromNamespace(".bstsPrepareData", "jaspTimeSeries")
  noteNames <- c("timeSortingNote", "timeInterpretationNote", "timeWarning",
                 "timeTiesNote", "timeFilterWarning")
  for (ready in c(TRUE, FALSE)) {
    # Ordinary R collector: these branches clear notes and create no C++ output.
    results <- list2env(setNames(as.list(rep("stale note", length(noteNames))), noteNames),
                       parent = emptyenv())
    options <- .bstsTimePreparationOptions()
    options$time <- ""
    input <- if (ready) data.frame(y = c(3, NA_real_, 2)) else NULL
    actual <- prepare(results, input, options, ready)
    for (name in noteNames) expect_null(results[[name]])
    expect_length(actual$time, if (ready) 3L else 0L)
  }
})

test_that("BSTS entry validates covariates against original rows before using sorted data", {
  raw <- data.frame(y = c(10, 20, 30), Time = c(3, 1, 2), x = c(NA, "2", "3"))
  namespace <- asNamespace("jaspTimeSeries")
  scope <- new.env(parent = namespace)
  scope$.readDataSetToEnd <- function(...) jaspBase::.vdf(raw, ...)
  for (name in c("bayesianStateSpaceInternal", ".bstsReadData", ".bstsErrorHandling")) {
    fun <- get(name, namespace)
    environment(fun) <- scope
    scope[[name]] <- fun
  }
  options <- .bstsTimePreparationOptions()
  options$covariates <- "x"
  # With a NULL results collector, preparation is data-only. Validation must stop
  # before fitting/creating output. Comparing a sorted numeric mask against an
  # unsorted diagnostic factor reread would falsely call this nonnumeric input.
  error <- tryCatch(scope$bayesianStateSpaceInternal(NULL, NULL, options),
                    validationError = identity)
  expect_s3_class(error, "validationError")
  expect_match(conditionMessage(error), "covariates contain missing values: x.", fixed = TRUE)
  expect_false(grepl("cannot be interpreted", conditionMessage(error), fixed = TRUE))
})

test_that("BSTS ordered and shuffled inputs yield the same seeded model with response gaps", {
  prepare <- getFromNamespace(".bstsPrepareData", "jaspTimeSeries")
  fit <- getFromNamespace(".bstsResultsHelper", "jaspTimeSeries")
  expectedData <- .bstsTimePreparationFixture()
  missing <- c(1L, 2L, 17L, 47L, 48L)
  expectedData$y[missing] <- NA_real_
  permutation <- c(seq(2L, 48L, 2L), seq(1L, 47L, 2L))
  dateText <- format(as.Date("2020-01-01") + cumsum(rep(c(1, 3, 7), 16L)))
  for (configuration in c("response", "regression", "dynamic")) {
    options <- .bstsTimePreparationOptions(configuration != "response", configuration == "dynamic")
    set.seed(123)
    reference <- fit(expectedData, options)
    for (time in list(expectedData$Time, dateText)) {
      input <- expectedData
      input$Time <- time
      input <- input[permutation, , drop = FALSE]
      before <- serialize(input, NULL)
      prepared <- prepare(NULL, input, options, TRUE)
      set.seed(123)
      actual <- fit(prepared$data, options)

      expect_s3_class(actual, "bsts")
      expect_identical(as.numeric(actual$original.series), expectedData$y)
      expect_equal(dim(actual$state.contributions)[3L], nrow(expectedData))
      for (name in c("sigma.obs", "state.contributions", "one.step.prediction.errors",
                     "log.likelihood", "final.state",
                     if (configuration != "response") "coefficients"))
        expect_identical(actual[[name]], reference[[name]])
      residuals <- bsts::residuals.bsts(actual, burn = 10L)
      expect_identical(unname(which(colSums(!is.na(residuals)) == 0L)), missing)
      expect_identical(prepared$data$group, expectedData$group)
      expect_identical(prepared$data$x, expectedData$x)
      # Reading row names may materialize an internal ALTREP representation;
      # values and attributes must remain identical to the independent snapshot.
      expect_identical(input, unserialize(before))
    }
  }
})

.bstsTimePreparationRun <- function(input, time = TRUE) {
  options <- jaspTools::analysisOptions("bayesianStateSpace")
  options$dependent <- list(types = "scale", value = "y")
  options$time <- if (time)
    list(types = if (is.numeric(input$Time)) "scale" else "nominal", value = "Time")
  else list(types = list(), value = "")
  options$covariates <- options$fixedFactors <- list(types = list(), value = list())
  options$modelTerms <- options$seasonalities <- list()
  options$mcmcDraws <- 30L
  options$seed <- 123L
  options$burninMethod <- "manual"
  options$burninManualDraws <- 5L
  options$aggregatedStatesPlot <- options$residualPlot <- TRUE
  options$predictionHorizon <- 2L
  # A fresh bridge dataset uses its current spreadsheet row order. The direct
  # preparation tests above cover identities retained after global filtering.
  rownames(input) <- NULL
  set.seed(123)
  result <- jaspTools::runAnalysis("bayesianStateSpace", dataset = input,
                                  options = options,
                                  view = FALSE, makeTests = FALSE)
  expect_identical(result$status, "complete")
  expect_false(isTRUE(result$results$error))
  fits <- Filter(function(value) inherits(value, "bsts"), result$state$other)
  expect_length(fits, 1L)
  list(result = result, fit = fits[[1L]])
}

.bstsTimePreparationPlot <- function(run, key, container = NULL) {
  collection <- run$result$results$bstsMainContainer$collection
  prefix <- "bstsMainContainer"
  if (!is.null(container)) {
    prefix <- paste(prefix, container, sep = "_")
    collection <- collection[[prefix]]$collection
  }
  record <- collection[[paste(prefix, key, sep = "_")]]
  expect_identical(record$status, "complete")
  plot <- run$result$state$figures[[record$data]]$obj
  expect_s3_class(plot, "ggplot")
  plot
}

.bstsExpectTimePreparationPlots <- function(run, time, expectedY) {
  fit <- run$fit
  draws <- fit$state.contributions[6L:30L, , , drop = FALSE]
  stateMean <- colMeans(rowSums(aperm(draws, c(1L, 3L, 2L)), dims = 2L))
  residualMean <- colMeans(bsts::residuals.bsts(fit, burn = 5L))
  aggregated <- ggplot2::ggplot_build(.bstsTimePreparationPlot(run, "bstsAggregatedStatePlot", "bstsStatePlots"))
  residual <- ggplot2::ggplot_build(.bstsTimePreparationPlot(run, "bstsResidualPlot", "bstsErrorPlots"))
  expect_equal(aggregated$data[[2L]]$x, as.numeric(time))
  expect_equal(aggregated$data[[2L]]$y, unname(stateMean), tolerance = 1e-12)
  expect_equal(residual$data[[2L]]$x, as.numeric(time))
  expect_equal(residual$data[[2L]]$y, unname(residualMean), tolerance = 1e-12)
  expect_identical(which(is.na(residual$data[[2L]]$y)), which(is.na(expectedY)))

  forecast <- .bstsTimePreparationPlot(run, "bstsPredictionPlot")
  expect_equal(forecast$data$time, seq_len(length(expectedY) + 2L))
  expect_equal(forecast$data$mean[seq_along(expectedY)], expectedY)
  expect_equal(which(is.na(forecast$data$mean)), which(is.na(expectedY)))
}

test_that("BSTS analysis uses prepared numeric and date order in fitting, notes and plots", {
  ordered <- .bstsTimePreparationFixture()
  ordered$y[c(1L, 2L, 17L, 47L, 48L)] <- NA_real_
  reference <- .bstsTimePreparationRun(ordered, time = FALSE)
  permutation <- c(seq(2L, 48L, 2L), seq(1L, 47L, 2L))
  dates <- as.Date("2020-01-01") + cumsum(rep(c(1, 3, 7), 16L))
  for (time in list(ordered$Time, as.character(dates))) {
    input <- ordered
    input$Time <- time
    input <- input[permutation, , drop = FALSE]
    run <- .bstsTimePreparationRun(input)
    # The supported reader serializes doubles; compare input values within
    # rounding precision, then require exact equality of the two fitted models.
    expect_equal(as.numeric(run$fit$original.series), ordered$y, tolerance = 1e-12)
    for (name in c("sigma.obs", "state.contributions", "one.step.prediction.errors",
                   "log.likelihood", "final.state"))
      expect_identical(run$fit[[name]], reference$fit[[name]])
    expect_match(run$result$results$timeSortingNote$rawtext, "sorted by Time", fixed = TRUE)
    expect_null(run$result$results$timeWarning)
    expectedTime <- if (is.numeric(time)) time else as.POSIXct(dates, tz = "UTC")
    if (is.numeric(time)) {
      expect_null(run$result$results$timeInterpretationNote)
    } else {
      expect_match(run$result$results$timeInterpretationNote$rawtext,
                   "year-month-day (YYYY-MM-DD)", fixed = TRUE)
    }
    .bstsExpectTimePreparationPlots(run, expectedTime, ordered$y)
    expect_identical(.bstsTimePreparationPlot(run, "bstsPredictionPlot")$labels$x, "Observation step")
  }
  expect_null(reference$result$results$timeSortingNote)
  expect_null(reference$result$results$timeInterpretationNote)
  expect_identical(.bstsTimePreparationPlot(reference, "bstsPredictionPlot")$labels$x, "Time")
})

test_that("BSTS analysis reports ignored Time and fits spreadsheet order after fallback", {
  input <- .bstsTimePreparationFixture()
  input$y[c(1L, 2L, 17L, 47L, 48L)] <- NA_real_
  input <- input[c(seq(2L, 48L, 2L), seq(1L, 47L, 2L)), , drop = FALSE]
  reference <- .bstsTimePreparationRun(input, time = FALSE)
  cases <- list(
    list(time = rep(c("France", "Germany", "Italy"), 16L), text = "cannot be interpreted as numbers or dates"),
    list(time = rep(c("01-10", "02-10", "03-10"), 16L), text = "date format in Time is ambiguous"),
    list(time = replace(input$Time, 7L, NA_real_), text = "missing or non-finite values"))
  for (case in cases) {
    input$Time <- case$time
    run <- .bstsTimePreparationRun(input)
    expect_equal(as.numeric(run$fit$original.series), input$y, tolerance = 1e-12)
    for (name in c("sigma.obs", "state.contributions", "one.step.prediction.errors",
                   "log.likelihood", "final.state"))
      expect_identical(run$fit[[name]], reference$fit[[name]])
    expect_match(run$result$results$timeWarning$rawtext, case$text, fixed = TRUE)
    expect_match(run$result$results$timeWarning$rawtext, "spreadsheet row order", fixed = TRUE)
    expect_null(run$result$results$timeSortingNote)
    expect_null(run$result$results$timeInterpretationNote)
    .bstsExpectTimePreparationPlots(run, seq_len(nrow(input)), input$y)
  }
})
