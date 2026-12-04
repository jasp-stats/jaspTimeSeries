.stationarityNoteRun <- function(y, ..., table = FALSE) {
  options <- jaspTools::analysisOptions("StationarityTimeSeries")
  options$dependent <- "y"
  options$dependent.types <- "scale"
  options$adfTest <- TRUE
  options$kpssLevel <- TRUE
  options$kpssTrend <- TRUE
  options$timeSeriesPlot <- FALSE
  options <- utils::modifyList(options, list(...))
  result <- jaspTools::runAnalysis("StationarityTimeSeries", data.frame(y = y), options, view = FALSE, quiet = TRUE)
  expect_identical(result$status, "complete")
  stationaryTable <- result$results$stationaryTable
  expect_identical(stationaryTable$status, "complete")
  if (table) return(stationaryTable)
  stationaryTable$footnotes
}

.stationarityNote <- "These p-values assume at most a linear trend."
.stationarityKpssLevelNote <- "The KPSS Level p-value assumes that only the mean was removed."

# Which detrending notes a run produced: "all" (every p-value), "kpssLevel"
# (that row only) or "none". Fails if a note lands on the wrong cells.
.stationarityNoteKind <- function(footnotes) {
  texts <- vapply(footnotes, function(note) note$text, character(1L))
  all <- grepl(.stationarityNote, texts, fixed = TRUE)
  kpss <- grepl(.stationarityKpssLevelNote, texts, fixed = TRUE)
  expect_false(any(all) && any(kpss))
  if (any(all)) {
    expect_length(footnotes[[which(all)]]$rows, 0L)
    return("all")
  }
  if (any(kpss)) {
    expect_identical(unlist(footnotes[[which(kpss)]]$rows), "kpssLevel")
    expect_identical(unlist(footnotes[[which(kpss)]]$cols), "p")
    return("kpssLevel")
  }
  "none"
}

test_that("detrending notes follow the trend degree left after differencing", {
  set.seed(20261112)
  y <- cumsum(rnorm(120))
  custom <- function(degree, ...) .stationarityNoteKind(.stationarityNoteRun(y, detrend = TRUE,
    polynomialSpecification = "custom", detrendPoly = degree, ...))

  expect_identical(.stationarityNoteKind(.stationarityNoteRun(y, detrend = FALSE)), "none")
  # Linear trend: only KPSS Level, whose reference distribution allows no trend.
  expect_identical(custom(1L), "kpssLevel")
  expect_identical(custom(1L, kpssLevel = FALSE), "none")
  expect_identical(custom(1L, difference = TRUE, differenceOrder = 1L), "none")
  expect_identical(custom(1L, difference = TRUE, differenceLag = 4L, differenceOrder = 1L), "none")
  # Degree 2 or more: every p-value, unless differencing lowers the degree.
  expect_identical(custom(2L, difference = TRUE, differenceOrder = 1L), "kpssLevel")
  expect_identical(custom(2L, difference = TRUE, differenceOrder = 2L), "none")

  texts <- vapply(.stationarityNoteRun(y, detrend = TRUE, polynomialSpecification = "custom", detrendPoly = 3L),
                  function(note) note$text, character(1L))
  expect_true(any(grepl("After removing a polynomial trend of degree 3 they are not valid.", texts, fixed = TRUE)))
  texts <- vapply(.stationarityNoteRun(y, detrend = TRUE, polynomialSpecification = "custom", detrendPoly = 3L,
                                       difference = TRUE, differenceLag = 4L, differenceOrder = 1L),
                  function(note) note$text, character(1L))
  expect_true(any(grepl("degree 3, which still has degree 2 after differencing, they are not valid.", texts, fixed = TRUE)))

  # Automatic selection uses the degree it chose.
  t <- seq_along(y)
  aic <- vapply(0:5, function(d) AIC(if (d == 0) lm(y ~ 1) else lm(y ~ poly(t, d))), numeric(1L))
  selected <- which.min(aic) - 1L
  footnotes <- .stationarityNoteRun(y, detrend = TRUE, polynomialSpecification = "auto",
                                    polynomialSpecificationAutoMax = 5L, polynomialSpecificationAutoIc = "aic")
  expected <- if (selected >= 2L) "all" else if (selected == 1L) "kpssLevel" else "none"
  expect_identical(.stationarityNoteKind(footnotes), expected)
  if (selected >= 2L) {
    texts <- vapply(footnotes, function(note) note$text, character(1L))
    expect_true(any(grepl(paste0("degree ", selected, " they are not valid"), texts, fixed = TRUE)))
  }

  # Best fitting can select degree 0 (demeaning only), which needs no note.
  set.seed(3)
  flat <- rnorm(120)
  bic <- vapply(0:1, function(d) BIC(if (d == 0) lm(flat ~ 1) else lm(flat ~ poly(t, d))), numeric(1L))
  expect_identical(which.min(bic) - 1L, 0L)
  footnotes <- .stationarityNoteRun(flat, detrend = TRUE, polynomialSpecification = "auto",
                                    polynomialSpecificationAutoMax = 1L, polynomialSpecificationAutoIc = "bic")
  expect_identical(.stationarityNoteKind(footnotes), "none")
})

test_that("after linear detrending, the KPSS Level statistic is the KPSS Trend statistic", {
  # This is why the KPSS Level p-value (level table) is flagged and KPSS Trend is not.
  set.seed(20261112)
  y <- 2 + .05 * seq_len(120) + as.numeric(stats::arima.sim(list(ar = .4), n = 120))
  statistic <- function(stationaryTable, row) stationaryTable$data[[row]]$statistic
  detrended <- .stationarityNoteRun(y, adfTest = FALSE, detrend = TRUE, polynomialSpecification = "custom",
                                    detrendPoly = 1L, table = TRUE)
  raw <- .stationarityNoteRun(y, adfTest = FALSE, detrend = FALSE, table = TRUE)
  expect_equal(statistic(detrended, 1L), statistic(raw, 2L))
  expect_equal(statistic(detrended, 2L), statistic(raw, 2L))
})
