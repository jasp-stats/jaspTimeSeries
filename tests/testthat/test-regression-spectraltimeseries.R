
# A real spectrum is cached in a plain R collector; no native output object is constructed.
test_that("Spectral logarithmic axes translate without changing the plotted spectrum", {
  series <- withr::with_seed(801, stats::rnorm(64))
  spectrum <- stats::spec.pgram(series, plot = FALSE, taper = 0)
  results <- new.env(parent = emptyenv())
  results$spectralResultWithMissingValues <- list(object = list(spectrum = spectrum))
  plot <- new.env(parent = emptyenv())
  builder <- getFromNamespace(".tsFillPowerSpectralDensity", "jaspTimeSeries")
  scope <- new.env(parent = environment(builder))
  scope$gettext <- function(message, ...) {
    switch(message, "log(Frequency)" = "i18n log frequency", "log(Power)" = "i18n log power", message)
  }
  environment(builder) <- scope
  builder(plot, results, data.frame(y = series),
          list(whiteNoise = FALSE, pinkNoise = FALSE, brownNoise = FALSE), TRUE)
  expect_identical(plot$plotObject$scales$get_scales("x")$name, "i18n log frequency")
  expect_identical(plot$plotObject$scales$get_scales("y")$name, "i18n log power")
  expect_equal(plot$plotObject$data$x, log(spectrum$freq))
  expect_equal(plot$plotObject$data$y, log(spectrum$spec))
})
