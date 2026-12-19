# forecasting-cache ----
test_that("legacy forecast states and displayed results are rebuilt with covariates", {
  set.seed(713)
  n <- 80L
  h <- 3L
  x <- c(stats::rnorm(n), -1, 0, 1)
  y <- 12 + 3 * x[seq_len(n)] + stats::rnorm(n, sd = .1)
  data <- data.frame(symptom = c(y, rep(NA_real_, h)),
                     time = 100 + 7 * (seq_len(n + h) - 1L), stress = x)
  options <- jaspTools::analysisOptions("Forecasting")
  options$enableIntroText <- FALSE
  options$inputType <- "loadData"
  options$dependent <- "symptom"
  options$time <- "time"
  options$covariates <- "stress"
  options$modelSpecification <- "custom"
  options$p <- options$d <- options$q <- 0L
  options$plotData <- FALSE
  options$forecastLength <- h
  options$forecastTable <- TRUE
  options$forecastTimeSeries <- FALSE
  options$forecastSave <- ""

  originalUpgrade <- getFromNamespace(".ln1ForeUpgradeState", "jaspLearnN1")
  for (previousVersion in list(NULL, 3L, 4L)) {
    recorded <- new.env(parent = emptyenv())
    recorded$called <- FALSE
    testthat::local_mocked_bindings(.ln1ForeUpgradeState = function(jaspResults) {
      # These constructors run inside runAnalysis's initialized native context.
      # Seed the old outcome-only fit and old dataframe-shaped forecast cache,
      # together with displayed results that would otherwise skip recomputation.
      recorded$called <- TRUE
      oldFit <- forecast::Arima(y, order = c(0, 0, 0), include.constant = TRUE)
      jaspResults[["modelState"]] <- jaspBase::createJaspState(object = oldFit)
      jaspResults[["forecastResult"]] <- jaspBase::createJaspState(object =
        data.frame(t = 999, y = -999, lower80 = -1000, upper80 = -998,
                   lower95 = -1001, upper95 = -997))
      oldCoefficients <- jaspBase::createJaspTable("Legacy coefficients")
      oldCoefficients$addColumnInfo(name = "coefficients", type = "string")
      oldCoefficients$addColumnInfo(name = "estimate", type = "number")
      oldCoefficients$addRows(data.frame(coefficients = c("Intercept", "stress"),
                                        estimate = rep(unname(oldFit$coef), 2L)))
      jaspResults[["coefTable"]] <- oldCoefficients
      oldForecasts <- jaspBase::createJaspTable("Legacy forecasts")
      oldForecasts$addColumnInfo(name = "t", type = "string")
      oldForecasts$addColumnInfo(name = "y", type = "number")
      oldForecasts$addRows(data.frame(t = "999", y = -999))
      jaspResults[["forecastTable"]] <- oldForecasts
      jaspResults[["forecastPlot"]] <- jaspBase::createJaspPlot(title = "Legacy forecast plot")
      journal <- list(version = 1L, session = "preserved-session", observedRequest = TRUE,
                      request = list(path = "saved.csv"), status = "success")
      jaspResults[["forecastExportState"]] <- jaspBase::createJaspState(object = journal)
      jaspResults[["forecastCacheVersion"]] <- if (is.null(previousVersion)) NULL else
        jaspBase::createJaspState(object = previousVersion)

      originalUpgrade(jaspResults)
      recorded$cleared <- vapply(c("modelState", "forecastResult", "coefTable", "forecastTable", "forecastPlot"),
        function(key) is.null(jaspResults[[key]]), logical(1))
      recorded$version <- jaspResults[["forecastCacheVersion"]]$object
      recorded$journalPreserved <- identical(jaspResults[["forecastExportState"]]$object, journal)
    }, .package = "jaspLearnN1")

    result <- jaspTools::runAnalysis("Forecasting", data, options, view = FALSE)
    expect_true(recorded$called)
    expect_true(all(recorded$cleared))
    expect_identical(recorded$version, 5L)
    expect_true(recorded$journalPreserved)
    expect_identical(result$status, "complete")

    reference <- forecast::Arima(y, order = c(0, 0, 0),
      xreg = matrix(x[seq_len(n)], ncol = 1L, dimnames = list(NULL, "xreg1")),
      include.constant = TRUE)
    referenceForecast <- forecast::forecast(reference,
      xreg = matrix(x[n + seq_len(h)], ncol = 1L, dimnames = list(NULL, "xreg1")))
    tableRows <- function(table) do.call(rbind, lapply(table$data, as.data.frame))
    coefficients <- tableRows(result$results$coefTable)
    predictions <- tableRows(result$results$forecastTable)
    expect_equal(coefficients$coefficients, c("Intercept", "stress"))
    expect_equal(coefficients$estimate, unname(reference$coef), tolerance = 1e-7)
    expect_equal(as.numeric(predictions$t), data$time[n + seq_len(h)])
    expect_equal(predictions$y, as.numeric(referenceForecast$mean), tolerance = 1e-7)
  }
})

# forecasting-constant ----
.foreConstantOptions <- function() {
  options <- jaspTools::analysisOptions("Forecasting")
  options$enableIntroText <- FALSE
  options$inputType <- "simulateData"
  options$noiseSd <- 0
  options$numSamples <- 100L
  options$modelSpecification <- "custom"
  options$p <- 1L; options$d <- options$q <- 0L
  options$plotData <- options$forecastTimeSeries <- FALSE
  options$forecastTable <- TRUE
  options$forecastLength <- 3L
  options$forecastSave <- ""
  options$forecastExportSession <- "constant-series-test"
  options$forecastExportRequest <- FALSE
  options
}

test_that("failed constant-series fits explain the problem without rejecting zero noise", {
  options <- .foreConstantOptions()
  simulate <- getFromNamespace(".ln1ForeSimulateData", "jaspLearnN1")
  estimate <- getFromNamespace(".ln1ForeEstimateModelHelper", "jaspLearnN1")
  data <- simulate(options)
  expect_identical(data$y, rep(0, 100L))
  for (order in list(c(1L, 0L, 0L), c(0L, 0L, 0L), c(0L, 1L, 0L), c(0L, 0L, 1L))) {
    options$p <- order[1L]; options$d <- order[2L]; options$q <- order[3L]
    expect_error(estimate(data, options), "constant series.*positive noise standard deviation")
  }
  options <- .foreConstantOptions()
  result <- jaspTools::runAnalysis("Forecasting", NULL, options, view = FALSE)
  expect_identical(result$status, "validationError")
  expect_match(result$results$errorMessage, "constant series.*positive noise standard deviation")
  expect_false(grepl("optim", result$results$errorMessage, fixed = TRUE))
})

test_that("successful automatic and coefficient-free constant fits remain unchanged", {
  for (automatic in c(TRUE, FALSE)) {
    options <- .foreConstantOptions()
    options$modelSpecification <- if (automatic) "auto" else "custom"
    options$p <- options$q <- 0L; options$d <- 2L
    result <- jaspTools::runAnalysis("Forecasting", NULL, options, view = FALSE)
    expect_identical(result$status, "complete")
    forecasts <- result$results$forecastTable$data
    expect_length(forecasts, 3L)
    for (column in c("y", "lower80", "upper80", "lower95", "upper95"))
      expect_identical(vapply(forecasts, `[[`, numeric(1), column), rep(0, 3L))
  }
})

test_that("a click blocked by constant-series fitting is not replayed after model repair", {
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  options <- .foreConstantOptions()
  options$modelSpecification <- "auto"
  options$forecastSave <- path
  module <- function(name) getFromNamespace(name, "jaspLearnN1")
  run <- module("Forecasting")
  save <- module(".ln1ForeSaveForecast")
  load <- getFromNamespace("loadJaspResults", "jaspBase")
  native <- NULL
  entered <- FALSE
  testthat::local_mocked_bindings(loadJaspResults = function(name) {
    native <<- load(name)
    native
  }, .package = "jaspBase")
  result <- testthat::with_mocked_bindings({
    jaspTools::runAnalysis("Forecasting", NULL, options, view = FALSE)
  }, .ln1ForeSaveForecast = function(jaspResults, dataset, options, result, ready, clicked) {
    save(jaspResults, dataset, options, result, ready, clicked)
    if (entered) return(invisible(NULL))
    entered <<- TRUE
    change <- function() native$changeOptions(jsonlite::toJSON(options))
    expect_false(file.exists(path))
    options$modelSpecification <- "custom"
    options$forecastExportRequest <- TRUE
    change()
    expect_error(run(jaspResults, NULL, options), "constant series")
    expect_true(jaspResults[["forecastExportState"]]$object$observedRequest)
    expect_false(file.exists(path))
    options$modelSpecification <- "auto"
    change()
    run(jaspResults, NULL, options)
    expect_false(file.exists(path))
    expect_identical(jaspResults[["forecastExportState"]]$object$status, "pending")
    options$forecastExportRequest <- FALSE
    change()
    run(jaspResults, NULL, options)
    expect_true(file.exists(path))
    expect_identical(jaspResults[["forecastExportState"]]$object$status, "success")
  }, .package = "jaspLearnN1")
  expect_identical(result$status, "complete")
  expect_true(entered)
})

# forecasting-covariates ----
# Regression and integration tests for regression with ARIMA errors.
# Numerical reference fits deliberately bypass the module's data/model helpers.

.foreCovFunction <- function(name) getFromNamespace(name, "jaspLearnN1")

.foreCovOptions <- function(covariates = "stress", d = 0L, p = 0L, q = 0L) {
  options <- jaspTools::analysisOptions("Forecasting")
  options$enableIntroText <- FALSE
  options$inputType <- "loadData"
  options$dependent <- "symptom"
  options$time <- "clock"
  options$covariates <- covariates
  options$modelSpecification <- "custom"
  options$p <- p
  options$d <- d
  options$q <- q
  options$plotData <- FALSE
  options$forecastLength <- 0L
  options$forecastTable <- FALSE
  options$forecastTimeSeries <- FALSE
  options$forecastSave <- ""
  options
}

.foreCovFixture <- function(n = 90L, h = 4L, d = 0L) {
  set.seed(7041 + d)
  stress <- rnorm(n + h)
  sleep <- rnorm(n + h)
  noise <- as.numeric(stats::arima.sim(list(ar = .35), n = n, sd = .3))
  if (d > 0L)
    for (i in seq_len(d)) noise <- cumsum(noise)
  data.frame(symptom = c(10 + 3 * stress[seq_len(n)] - 2 * sleep[seq_len(n)] + noise,
                         rep(NA_real_, h)),
             clock = 100 + 7 * (seq_len(n + h) - 1L),
             stress = stress, sleep = sleep)
}

.foreCovPrepare <- function(data, options) {
  .foreCovFunction(".ln1ForePrepareData")(data, options)
}

.foreCovFit <- function(data, options) {
  .foreCovFunction(".ln1ForeEstimateModelHelper")(data, options)
}

.foreCovPredict <- function(data, fit, options) {
  .foreCovFunction(".ln1ForeForecastHelper")(data, fit, options)
}

.foreCovRows <- function(table) {
  do.call(rbind, lapply(table$data, function(row) {
    as.data.frame(row, stringsAsFactors = FALSE)
  }))
}

.foreCovRun <- function(data, options, encoded = FALSE) {
  if (encoded) {
    options$dependent.types <- "scale"
    options$time.types <- if (nzchar(options$time)) "scale" else character()
    options$covariates.types <- rep("scale", length(options$covariates))
  }
  result <- jaspTools::runAnalysis("Forecasting", data, options, view = FALSE)
  if (encoded) {
    # runAnalysis now owns encoding. Check the actual bridge columns while
    # this analysis is still loaded, including non-syntactic predictor names.
    loaded <- jaspSyntax::readLoadedDataset(decode = FALSE)
    original <- jaspSyntax::decodeColumnNames(names(loaded))
    selected <- unique(c(options$dependent, options$time, options$covariates))
    index <- match(selected, original)
    expect_false(anyNA(index))
    expect_true(all(names(loaded)[index] != selected))
    expect_identical(jaspBase::decodeColNames(names(loaded)[index]), selected)
    for (i in seq_along(selected))
      expect_equal(as.numeric(loaded[[index[i]]]), as.numeric(data[[selected[i]]]))
  }
  result
}

test_that("forecast data preserve predictor values while sorting the time grid", {
  data <- .foreCovFixture()
  options <- .foreCovOptions(c("stress", "sleep"))
  scrambled <- data[c(seq(2, nrow(data), 2), seq(1, nrow(data), 2)), ]
  prepared <- .foreCovPrepare(scrambled, options)
  expect_equal(prepared$y, data$symptom)
  expect_equal(prepared$t, data$clock)
  expect_equal(prepared$xreg1, data$stress)
  expect_equal(prepared$xreg2, data$sleep)
  historical <- .foreCovFunction(".ln1ForeHistoricalData")(prepared)
  expect_equal(nrow(historical), 90L)
  expect_equal(tail(historical$t, 1), data$clock[90])

  options$time <- ""
  rowOrder <- .foreCovPrepare(scrambled, options)
  expect_equal(rowOrder$t, seq_len(nrow(scrambled)))
  expect_equal(rowOrder$y, scrambled$symptom)
})

test_that("zero, one and multiple predictors match independent manual ARIMA fits", {
  data <- .foreCovFixture(h = 0L)
  for (predictors in list(character(), "stress", c("stress", "sleep"))) {
    options <- .foreCovOptions(predictors, p = 1L)
    fit <- .foreCovFit(.foreCovPrepare(data, options), options)
    xreg <- if (length(predictors)) as.matrix(data[predictors]) else NULL
    if (!is.null(xreg)) colnames(xreg) <- paste0("xreg", seq_along(predictors))
    reference <- forecast::Arima(data$symptom, order = c(1, 0, 0),
                                 xreg = xreg, include.constant = TRUE)
    expect_equal(stats::coef(fit), stats::coef(reference), tolerance = 1e-7)
    expect_equal(fit$var.coef, reference$var.coef, tolerance = 1e-7)
    expect_equal(as.numeric(stats::fitted(fit)),
                 as.numeric(stats::fitted(reference)), tolerance = 1e-7)
  }
})

test_that("automatic model selection includes all selected predictors", {
  data <- .foreCovFixture(h = 0L)
  options <- .foreCovOptions(c("stress", "sleep"))
  options$modelSpecification <- "auto"
  options$modelSpecificationAutoIc <- "aicc"
  fit <- .foreCovFit(.foreCovPrepare(data, options), options)
  xreg <- as.matrix(data[c("stress", "sleep")])
  colnames(xreg) <- c("xreg1", "xreg2")
  reference <- forecast::auto.arima(data$symptom, xreg = xreg,
                                   allowdrift = TRUE, allowmean = TRUE, ic = "aicc")
  expect_equal(forecast::arimaorder(fit), forecast::arimaorder(reference))
  expect_equal(stats::coef(fit), stats::coef(reference), tolerance = 1e-7)
  expect_true(all(c("xreg1", "xreg2") %in% names(stats::coef(fit))))
})

test_that("internal missing outcomes preserve occasions and predictor alignment", {
  data <- .foreCovFixture()
  data$symptom[c(8, 37, 64)] <- NA_real_
  options <- .foreCovOptions(c("stress", "sleep"), p = 1L)
  options$forecastLength <- 4L
  prepared <- .foreCovPrepare(data, options)
  historical <- .foreCovFunction(".ln1ForeHistoricalData")(prepared)
  expect_equal(nrow(historical), 90L)
  expect_equal(historical$t, data$clock[1:90])
  expect_equal(which(is.na(historical$y)), c(8L, 37L, 64L))
  xreg <- as.matrix(data[1:90, c("stress", "sleep")])
  colnames(xreg) <- c("xreg1", "xreg2")
  reference <- forecast::Arima(data$symptom[1:90], order = c(1, 0, 0),
                               xreg = xreg, include.constant = TRUE)
  fit <- .foreCovFit(prepared, options)
  expect_equal(stats::coef(fit), stats::coef(reference), tolerance = 1e-7)
  expect_equal(fit$var.coef, reference$var.coef, tolerance = 1e-7)
  originalPrediction <- .foreCovPredict(prepared, fit, options)

  options$covariates <- rev(options$covariates)
  reversedData <- .foreCovPrepare(data, options)
  reversedFit <- .foreCovFit(reversedData, options)
  expect_equal(unname(stats::coef(reversedFit)[c("xreg2", "xreg1")]),
               unname(stats::coef(fit)[c("xreg1", "xreg2")]), tolerance = 1e-5)
  expect_equal(.foreCovPredict(reversedData, reversedFit, options)$y,
               originalPrediction$y, tolerance = 1e-5)
})

test_that("valid differenced predictor models match reference fits and forecasts", {
  for (d in c(1L, 2L)) {
    data <- .foreCovFixture(d = d)
    options <- .foreCovOptions(c("stress", "sleep"), d = d)
    options$forecastLength <- 4L
    prepared <- .foreCovPrepare(data, options)
    fit <- .foreCovFit(prepared, options)
    trainingX <- as.matrix(data[1:90, c("stress", "sleep")])
    futureX <- as.matrix(data[91:94, c("stress", "sleep")])
    colnames(trainingX) <- colnames(futureX) <- c("xreg1", "xreg2")
    reference <- forecast::Arima(data$symptom[1:90], order = c(0, d, 0),
                                 xreg = trainingX, include.constant = TRUE)
    prediction <- forecast::forecast(reference, xreg = futureX, level = c(80, 95))
    actual <- .foreCovPredict(prepared, fit, options)
    expect_equal(stats::coef(fit), stats::coef(reference), tolerance = 1e-7)
    expect_equal(actual$y, as.numeric(prediction$mean), tolerance = 1e-7)
    expect_equal(actual$lower80, as.numeric(prediction$lower[, "80%"]), tolerance = 1e-7)
    expect_equal(actual$upper95, as.numeric(prediction$upper[, "95%"]), tolerance = 1e-7)
  }
})

test_that("future predictor scenarios change forecasts without changing the fit", {
  data <- .foreCovFixture()
  options <- .foreCovOptions(c("stress", "sleep"))
  options$forecastLength <- 4L
  changed <- data
  changed$stress[91:94] <- changed$stress[91:94] + 2
  first <- .foreCovPrepare(data, options)
  second <- .foreCovPrepare(changed, options)
  firstFit <- .foreCovFit(first, options)
  secondFit <- .foreCovFit(second, options)
  expect_equal(stats::coef(firstFit), stats::coef(secondFit))
  expect_equal(firstFit$var.coef, secondFit$var.coef)
  firstForecast <- .foreCovPredict(first, firstFit, options)
  secondForecast <- .foreCovPredict(second, secondFit, options)
  expect_equal(secondForecast$y - firstForecast$y,
               rep(2 * unname(stats::coef(firstFit)["xreg1"]), 4), tolerance = 1e-7)

  changed$stress[1:90] <- changed$stress[1:90] * 2
  changedFit <- .foreCovFit(.foreCovPrepare(changed, options), options)
  expect_equal(unname(stats::coef(changedFit)["xreg1"]),
               unname(stats::coef(firstFit)["xreg1"]) / 2, tolerance = 1e-5)
})

test_that("forecast horizons use future rows and selected numeric time units", {
  data <- .foreCovFixture()
  options <- .foreCovOptions("stress")
  prepared <- .foreCovPrepare(data, options)
  fit <- .foreCovFit(prepared, options)
  for (h in c(1L, 4L)) {
    options$forecastLength <- h
    actual <- .foreCovPredict(prepared, fit, options)
    futureX <- matrix(data$stress[90 + seq_len(h)], ncol = 1L,
                      dimnames = list(NULL, "xreg1"))
    reference <- forecast::forecast(fit, xreg = futureX, level = c(80, 95))
    expect_equal(nrow(actual), h)
    expect_equal(actual$t, data$clock[90 + seq_len(h)])
    expect_equal(actual$y, as.numeric(reference$mean), tolerance = 1e-7)
    expect_equal(actual$lower95, as.numeric(reference$lower[, "95%"]), tolerance = 1e-7)
  }

  options$covariates <- character()
  options$forecastLength <- 6L
  noPredictors <- .foreCovPrepare(data, options)
  noPredictorFit <- .foreCovFit(noPredictors, options)
  actual <- .foreCovPredict(noPredictors, noPredictorFit, options)
  reference <- forecast::forecast(noPredictorFit, h = 6, level = c(80, 95))
  expect_equal(actual$t, data$clock[90] + 7 * seq_len(6))
  expect_equal(actual$y, as.numeric(reference$mean), tolerance = 1e-7)
})

test_that("unsupported historical data are rejected before misleading estimation", {
  data <- .foreCovFixture(h = 0L)
  options <- .foreCovOptions("stress")
  for (badValue in c(NA_real_, Inf, -Inf)) {
    invalid <- data
    invalid$stress[12] <- badValue
    expect_error(.foreCovFit(.foreCovPrepare(invalid, options), options),
                 "missing|finite|covariate|predictor", ignore.case = TRUE)
  }
  invalid <- data
  invalid$symptom <- 5
  options$modelSpecification <- "auto"
  expect_error(.foreCovFit(.foreCovPrepare(invalid, options), options),
               "constant|vary|variation", ignore.case = TRUE)
  options$covariates <- "symptom"
  expect_error(.foreCovFit(.foreCovPrepare(data, options), options),
               "dependent|outcome|covariate|predictor", ignore.case = TRUE)
})

test_that("rank and differencing checks reject unidentifiable predictors", {
  data <- .foreCovFixture(h = 0L)
  options <- .foreCovOptions(c("stress", "sleep"))
  invalid <- data
  invalid$sleep <- 2 * invalid$stress + 3
  expect_error(.foreCovFit(.foreCovPrepare(invalid, options), options),
               "rank|dependent|collinear|identif", ignore.case = TRUE)
  invalid <- data
  invalid$stress <- 1
  expect_error(.foreCovFit(.foreCovPrepare(invalid, options), options),
               "constant|vary|variation|rank|collinear", ignore.case = TRUE)
  for (d in c(1L, 2L)) {
    options <- .foreCovOptions("stress", d = d)
    invalid <- data
    invalid$stress <- seq_len(nrow(invalid))
    expect_error(.foreCovFit(.foreCovPrepare(invalid, options), options),
                 "differ|rank|drift|identif|collinear", ignore.case = TRUE)
  }
  options <- .foreCovOptions("stress", d = 2L)
  for (offset in c(100, 1e6)) {
    invalid <- data
    invalid$stress <- offset + (seq_len(nrow(data)) - 1L) / 10
    expect_error(.foreCovFit(.foreCovPrepare(invalid, options), options),
                 "differ|rank|drift|identif|collinear", ignore.case = TRUE)
  }
})

test_that("ambiguous time grids and inadequate future predictors fail clearly", {
  data <- .foreCovFixture()
  options <- .foreCovOptions("stress")
  for (badTime in c(data$clock[1], NA_real_, Inf, data$clock[2] + .5)) {
    invalid <- data
    invalid$clock[2] <- badTime
    expect_error(.foreCovPrepare(invalid, options), "time|interval|spac", ignore.case = TRUE)
  }
  prepared <- .foreCovPrepare(data, options)
  fit <- .foreCovFit(prepared, options)
  options$forecastLength <- 5L
  expect_error(.foreCovPredict(prepared, fit, options),
               "future|forecast|covariate|predictor", ignore.case = TRUE)
  options$forecastLength <- 4L
  for (badValue in c(NA_real_, Inf)) {
    invalid <- data
    invalid$stress[92] <- badValue
    expect_error(.foreCovPredict(.foreCovPrepare(invalid, options), fit, options),
                 "future|missing|finite|covariate|predictor", ignore.case = TRUE)
  }
})

test_that("unused future rows do not invalidate historical estimation or shorter forecasts", {
  data <- .foreCovFixture()
  options <- .foreCovOptions("stress")
  valid <- .foreCovPrepare(data, options)
  referenceFit <- .foreCovFit(valid, options)

  invalid <- data
  invalid$clock[92] <- NA_real_
  prepared <- .foreCovPrepare(invalid, options)
  fit <- .foreCovFit(prepared, options)
  expect_equal(stats::coef(fit), stats::coef(referenceFit))
  result <- .foreCovRun(invalid, options)
  expect_identical(result$status, "complete")
  expect_equal(nrow(.foreCovRows(result$results$coefTable)), 2L)
  options$forecastLength <- 2L
  expect_error(.foreCovPredict(prepared, fit, options), "time|future", ignore.case = TRUE)

  # The malformed second future row is unused for a one-step forecast.
  options$forecastLength <- 1L
  expect_equal(.foreCovPredict(prepared, fit, options),
               .foreCovPredict(valid, referenceFit, options), tolerance = 1e-7)
  invalid$stress[92:94] <- NA_real_
  invalid$clock[93:94] <- c(Inf, NA_real_)
  extraInvalid <- .foreCovPrepare(invalid, options)
  expect_equal(.foreCovPredict(extraInvalid, .foreCovFit(extraInvalid, options), options),
               .foreCovPredict(valid, referenceFit, options), tolerance = 1e-7)

  options$forecastTimeSeries <- TRUE
  options$forecastTimeSeriesObserved <- FALSE
  options$forecastTimeSeriesType <- "line"
  result <- .foreCovRun(invalid, options)
  expect_identical(result$status, "complete")
  plot <- result$state$figures[[result$results$forecastPlot$data]]$obj
  built <- ggplot2::ggplot_build(plot)
  expect_true(all(is.finite(built$layout$panel_params[[1]]$x.range)))
  pointLayers <- Filter(function(layer) all(c("x", "y") %in% names(layer)), built$data)
  expect_true(any(vapply(pointLayers, function(layer)
    any(is.finite(layer$x) & layer$x == data$clock[91]), logical(1))))
  forecastPoints <- which(vapply(plot$layers, function(layer) inherits(layer$geom, "GeomPoint"), logical(1)))
  expect_length(forecastPoints, 1L)
  expect_identical(built$data[[forecastPoints]]$colour, "#0072B2")

  # An unused missing time must not disable sorting of the requested rows.
  unsorted <- data[c(seq_len(90), 92, 91, 93, 94), ]
  unsorted$clock[94] <- NA_real_
  options$forecastLength <- 2L
  unsortedPrepared <- .foreCovPrepare(unsorted, options)
  expect_equal(.foreCovPredict(unsortedPrepared, .foreCovFit(unsortedPrepared, options), options),
               .foreCovPredict(valid, referenceFit, options), tolerance = 1e-7)
})

test_that("reserved and nonsyntactic predictor names preserve values and labels", {
  data <- .foreCovFixture(h = 0L)
  predictorNames <- c("y", "t", "intercept", "drift", "ar1", "xreg1", "daily stress", "sleep-score")
  for (predictor in predictorNames) {
    renamed <- data
    names(renamed)[names(renamed) == "stress"] <- predictor
    options <- .foreCovOptions(predictor)
    prepared <- .foreCovPrepare(renamed, options)
    expect_equal(prepared$xreg1, data$stress)
    expected <- .foreCovFit(prepared, options)
    for (encoded in c(FALSE, TRUE)) {
      result <- .foreCovRun(renamed, options, encoded = encoded)
      expect_identical(result$status, "complete")
      rows <- .foreCovRows(result$results$coefTable)
      expect_equal(nrow(rows), length(stats::coef(expected)))
      expect_equal(sum(rows$coefficients == predictor), 1L)
      expect_equal(rows$estimate[rows$coefficients == predictor],
                   unname(stats::coef(expected)["xreg1"]), tolerance = 1e-7)
    }
  }
})

test_that("public coefficient tables report the fitted effects and requested intervals", {
  set.seed(25)
  x <- rnorm(100)
  data <- data.frame(symptom = 10 + 8 * x + rnorm(100, sd = .1),
                     clock = seq_len(100), stress = x)
  options <- .foreCovOptions("stress")
  reference <- forecast::Arima(data$symptom, order = c(0, 0, 0),
                               xreg = matrix(x, ncol = 1, dimnames = list(NULL, "xreg1")))
  tables <- lapply(c(.80, .99), function(level) {
    options$coefficientCiLevel <- level
    result <- .foreCovRun(data, options)
    expect_identical(result$status, "complete")
    .foreCovRows(result$results$coefTable)
  })
  expect_equal(tables[[1]]$estimate, unname(stats::coef(reference)), tolerance = 1e-7)
  expect_equal(tables[[1]]$SE, unname(sqrt(diag(reference$var.coef))), tolerance = 1e-7)
  expect_equal(tables[[1]]$estimate, tables[[2]]$estimate)
  expect_true(all(tables[[2]]$upper - tables[[2]]$lower >
                  tables[[1]]$upper - tables[[1]]$lower))
  expect_equal(tables[[1]]$estimate[tables[[1]]$coefficients == "stress"], 8, tolerance = .02)
  expect_gt(abs(diff(tables[[1]]$estimate)), 1)
})

test_that("forecast table plot and CSV share the same conditional predictions", {
  data <- .foreCovFixture()
  options <- .foreCovOptions(c("stress", "sleep"))
  options$forecastLength <- 4L
  options$forecastTable <- TRUE
  options$forecastTimeSeries <- TRUE
  options$forecastTimeSeriesObserved <- TRUE
  options$forecastTimeSeriesType <- "both"
  options$forecastSave <- tempfile(fileext = ".csv")
  options$forecastExportSession <- "native-forecast-covariates"
  options$forecastExportRequest <- TRUE # First explicit click after QML resets FALSE.
  on.exit(unlink(options$forecastSave), add = TRUE)
  result <- .foreCovRun(data, options)
  expect_identical(result$status, "complete")
  prepared <- .foreCovPrepare(data, options)
  reference <- .foreCovPredict(prepared, .foreCovFit(prepared, options), options)
  rows <- .foreCovRows(result$results$forecastTable)
  for (column in names(reference))
    expect_equal(as.numeric(rows[[column]]), reference[[column]], tolerance = 1e-7)
  expect_true(file.exists(options$forecastSave))
  exported <- utils::read.csv(options$forecastSave, check.names = FALSE)
  for (column in names(reference)) {
    exportedColumn <- if (column == "y") options$dependent else column
    expect_equal(exported[[exportedColumn]], reference[[column]], tolerance = 1e-7)
  }

  plotName <- result$results$forecastPlot$data
  plot <- result$state$figures[[plotName]]$obj
  layers <- ggplot2::ggplot_build(plot)$data
  containsForecast <- function(layer) {
    if (!all(c("x", "y") %in% names(layer))) return(FALSE)
    selected <- layer[layer$x %in% reference$t, , drop = FALSE]
    selected <- selected[order(selected$x), , drop = FALSE]
    nrow(selected) == nrow(reference) &&
      isTRUE(all.equal(as.numeric(selected$x), reference$t, tolerance = 1e-7)) &&
      isTRUE(all.equal(as.numeric(selected$y), reference$y, tolerance = 1e-7))
  }
  expect_true(any(vapply(layers, containsForecast, logical(1))))
  seriesLayers <- which(vapply(plot$layers, function(layer)
    inherits(layer$geom, "GeomLine") || inherits(layer$geom, "GeomPoint"), logical(1)))
  expect_length(seriesLayers, 2L)
  for (index in seriesLayers) {
    layer <- layers[[index]]
    expect_true(containsForecast(layer))
    expect_identical(layer$colour, ifelse(layer$x %in% reference$t, "#0072B2", "black"))
    expect_length(unique(layer$group), 2L)
  }
})

test_that("unavailable future predictors leave valid coefficients visible", {
  data <- .foreCovFixture(h = 0L)
  options <- .foreCovOptions("stress")
  options$forecastLength <- 3L
  options$forecastTable <- TRUE
  options$forecastTimeSeries <- TRUE
  result <- .foreCovRun(data, options)
  expect_equal(nrow(.foreCovRows(result$results$coefTable)), 2L)
  expect_identical(result$results$coefTable$status, "complete")
  tableText <- paste(unlist(result$results$forecastTable, use.names = FALSE), collapse = " ")
  expect_match(tableText, "future|covariate|predictor", ignore.case = TRUE)
  expect_true(is.null(result$results$forecastTable$data) ||
                length(result$results$forecastTable$data) == 0L)
})

test_that("an unavailable export location preserves the fitted and forecast tables", {
  data <- .foreCovFixture()
  options <- .foreCovOptions("stress")
  options$forecastLength <- 2L
  options$forecastTable <- TRUE
  options$forecastSave <- file.path(tempfile("missing-forecast-directory-"), "forecasts.csv")
  options$forecastExportSession <- "native-forecast-covariates"
  options$forecastExportRequest <- TRUE
  result <- .foreCovRun(data, options)
  expect_identical(result$status, "complete")
  expect_identical(result$results$coefTable$status, "complete")
  expect_identical(result$results$forecastTable$status, "complete")
  expect_equal(length(result$results$forecastTable$data), 2L)
  exportText <- paste(unlist(result$results$forecastExport, use.names = FALSE), collapse = " ")
  expect_match(exportText, "could not be saved|writable", ignore.case = TRUE)
  expect_false(file.exists(options$forecastSave))
})

test_that("simulation ignores stale covariates and valid coefficient-free models forecast", {
  options <- .foreCovOptions("previous predictor")
  options$inputType <- "simulateData"
  expect_length(.foreCovFunction(".ln1ForeCovariates")(options), 0L)
  stale <- .foreCovRun(NULL, options)
  options$covariates <- character()
  clean <- .foreCovRun(NULL, options)
  expect_identical(stale$status, "complete")
  expect_equal(stale$results$coefTable$data, clean$results$coefTable$data)

  data <- .foreCovFixture(h = 0L, d = 2L)
  options <- .foreCovOptions(character(), d = 2L)
  options$forecastLength <- 2L
  options$forecastTable <- TRUE
  prepared <- .foreCovPrepare(data, options)
  fit <- .foreCovFit(prepared, options)
  expect_length(stats::coef(fit), 0L)
  expect_equal(nrow(.foreCovPredict(prepared, fit, options)), 2L)
  result <- .foreCovRun(data, options)
  expect_identical(result$status, "complete")
  expect_equal(length(result$results$forecastTable$data), 2L)
})

# forecasting-export ----
.foreExportFunction <- function(name) getFromNamespace(name, "jaspLearnN1")
.foreExportOptions <- function(path = "") {
  options <- jaspTools::analysisOptions("Forecasting")
  options$enableIntroText <- FALSE
  options$inputType <- "simulateData"
  options$modelSpecification <- "custom"
  options$p <- 0L; options$d <- 1L; options$q <- 0L
  options$plotData <- FALSE
  options$forecastTimeSeries <- FALSE
  options$forecastTable <- TRUE
  options$forecastLength <- 3L
  options$forecastSave <- path
  options$forecastExportSession <- "native-forecast-export"
  options$forecastExportRequest <- FALSE
  options
}

.foreExportStep <- function(results, data, options, prediction, ready = TRUE) {
  clicked <- .foreExportFunction(".ln1ForeBeginExport")(results, options)
  .foreExportFunction(".ln1ForeSaveForecast")(results, data, options, prediction, ready, clicked)
  results[["forecastExportState"]]$object
}

.foreExportRun <- function(options, callback = NULL) {
  original <- .foreExportFunction(".ln1ForeSaveForecast")
  recorded <- new.env(parent = emptyenv())
  result <- testthat::with_mocked_bindings({
    jaspTools::runAnalysis("Forecasting", NULL, options, view = FALSE)
  }, .ln1ForeSaveForecast = function(jaspResults, dataset, options, result, ready, clicked) {
    original(jaspResults, dataset, options, result, ready, clicked)
    recorded$initial <- jaspResults[["forecastExportState"]]$object
    if (!is.null(callback)) testthat::with_mocked_bindings({
      callback(jaspResults, dataset, options, result, recorded)
    }, .ln1ForeSaveForecast = original, .package = "jaspLearnN1")
    recorded$final <- jaspResults[["forecastExportState"]]$object
  }, .package = "jaspLearnN1")
  list(result = result, recorded = as.list(recorded))
}

test_that("selecting or restoring a forecast destination never writes without a click", {
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  writeLines("user file", path)
  options <- .foreExportOptions(path)
  output <- .foreExportRun(options)
  expect_identical(output$result$status, "complete")
  expect_identical(readLines(path), "user file")
  expect_identical(output$recorded$initial$status, "pending")
  for (session in list(NULL, "")) {
    for (request in c(FALSE, TRUE)) {
      options$forecastExportSession <- session
      options$forecastExportRequest <- request
      # An omitted session gets a new ID at form initialization. Exercise
      # the pre-initialization state at the export handler itself.
      begin <- .foreExportFunction(".ln1ForeBeginExport")
      output <- testthat::with_mocked_bindings({
        .foreExportRun(options)
      }, .ln1ForeBeginExport = function(jaspResults, options) {
        options$forecastExportSession <- session
        begin(jaspResults, options)
      }, .package = "jaspLearnN1")
      expect_identical(output$result$status, "complete")
      expect_identical(output$recorded$initial$session, session)
      expect_identical(readLines(path), "user file")
    }
  }
})

test_that("both explicit forecast button transitions save and cosmetic reruns do not", {
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  options <- .foreExportOptions(path)
  output <- .foreExportRun(options, function(results, data, opts, prediction, recorded) {
    recorded$unwritten <- !file.exists(path)
    opts$forecastExportRequest <- TRUE
    recorded$first <- .foreExportStep(results, data, opts, prediction)
    recorded$csv <- utils::read.csv(path, check.names = FALSE)
    writeLines("external edits", path)
    opts$plotLine <- !isTRUE(opts$plotLine)
    opts$coefficientCiLevel <- .8
    opts$modelSpecificationAutoIc <- "bic" # Inactive in manual mode.
    .foreExportStep(results, data, opts, prediction)
    recorded$preserved <- identical(readLines(path), "external edits")
    opts$forecastExportRequest <- FALSE
    recorded$second <- .foreExportStep(results, data, opts, prediction)
  })
  expect_true(output$recorded$unwritten)
  expect_identical(output$recorded$first$status, "success")
  expect_identical(output$recorded$second$status, "success")
  expect_true(output$recorded$preserved)
  expect_equal(nrow(output$recorded$csv), 3L)
  expect_equal(utils::read.csv(path, check.names = FALSE), output$recorded$csv)
})

test_that("a first forecast click works before a baseline run and fresh sessions do not replay it", {
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  options <- .foreExportOptions(path)
  options$forecastExportRequest <- TRUE
  output <- .foreExportRun(options, function(results, data, opts, prediction, recorded) {
    recorded$firstWritten <- file.exists(path)
    for (oldToken in c(FALSE, TRUE)) {
      previous <- results[["forecastExportState"]]$object
      previous$session <- "old-form"
      previous$observedRequest <- oldToken
      results[["forecastExportState"]] <- jaspBase::createJaspState(previous)
      writeLines("preserve when reopening", path)
      # Actual QML initialization resets either saved checkbox value FALSE.
      opts$forecastExportSession <- "reopened-form"
      opts$forecastExportRequest <- FALSE
      .foreExportStep(results, data, opts, prediction)
      expect_identical(readLines(path), "preserve when reopening")
      opts$forecastExportRequest <- TRUE
      expect_identical(.foreExportStep(results, data, opts, prediction)$status, "success")
    }
  })
  expect_identical(output$result$status, "complete")
  expect_true(output$recorded$firstWritten)
  expect_identical(output$recorded$initial$status, "success")
})

test_that("forecast data, horizon and path changes stay pending until another click", {
  path <- tempfile(fileext = ".csv")
  nextPath <- tempfile(fileext = ".csv")
  on.exit(unlink(c(path, nextPath)), add = TRUE)
  options <- .foreExportOptions(path)
  options$forecastExportRequest <- TRUE
  output <- .foreExportRun(options, function(results, data, opts, prediction, recorded) {
    writeLines("keep previous export", path)
    changed <- data; changed$y[1] <- changed$y[1] + 1
    expect_identical(.foreExportStep(results, changed, opts, prediction)$status, "pending")
    expect_identical(readLines(path), "keep previous export")
    # Undoing the data change remains pending; it is not a file-write request.
    expect_identical(.foreExportStep(results, data, opts, prediction)$status, "pending")
    opts$forecastLength <- 2L
    opts$forecastSave <- nextPath
    .foreExportStep(results, data, opts, prediction)
    recorded$pathPending <- !file.exists(nextPath)
    opts$forecastExportRequest <- FALSE
    nextPrediction <- prediction
    nextPrediction$predictions <- prediction$predictions[1:2, ]
    .foreExportStep(results, data, opts, nextPrediction)
    recorded$rows <- nrow(utils::read.csv(nextPath))
    opts$forecastSave <- ""
    .foreExportStep(results, data, opts, nextPrediction)
    expect_null(results[["forecastExport"]])
    writeLines("keep after path reselection", nextPath)
    opts$forecastSave <- nextPath
    .foreExportStep(results, data, opts, nextPrediction)
    recorded$reselected <- identical(readLines(nextPath), "keep after path reselection")
  })
  expect_true(output$recorded$pathPending)
  expect_true(output$recorded$reselected)
  expect_identical(output$recorded$rows, 2L)
})

test_that("failed and pathless forecast export clicks are consumed and require explicit retry", {
  directory <- tempfile("forecast-export-missing-")
  path <- file.path(directory, "forecast.csv")
  on.exit(unlink(directory, recursive = TRUE), add = TRUE)
  output <- .foreExportRun(.foreExportOptions(), function(results, data, opts, prediction, recorded) {
    opts$forecastExportRequest <- TRUE
    .foreExportStep(results, data, opts, prediction) # No path: consume this click.
    opts$forecastSave <- path
    expect_identical(.foreExportStep(results, data, opts, prediction)$status, "pending")
    opts$forecastExportRequest <- FALSE
    recorded$failed <- .foreExportStep(results, data, opts, prediction)
    dir.create(directory)
    .foreExportStep(results, data, opts, prediction)
    recorded$notRetried <- !file.exists(path)
    opts$forecastExportRequest <- TRUE
    recorded$retried <- .foreExportStep(results, data, opts, prediction)
  })
  expect_identical(output$result$status, "complete")
  expect_identical(output$recorded$failed$status, "failed")
  expect_true(output$recorded$notRetried)
  expect_identical(output$recorded$retried$status, "success")
})

test_that("forecast requests blocked before output creation cannot replay after repair", {
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  output <- .foreExportRun(.foreExportOptions(path), function(results, data, opts, prediction, recorded) {
    opts$forecastExportRequest <- TRUE
    # This is the entrypoint's exact order: consume the event, then validate.
    expect_true(.foreExportFunction(".ln1ForeBeginExport")(results, opts))
    invalid <- opts; invalid$noiseSd <- -1
    expect_error(.foreExportFunction(".ln1ForeSimulateData")(invalid), "standard deviation")
    expect_identical(.foreExportStep(results, data, opts, prediction)$status, "pending")
    recorded$notReplayed <- !file.exists(path)
    # A forecast-specific failure also consumes the event while keeping tables.
    opts$forecastExportRequest <- FALSE
    failedPrediction <- list(predictions = NULL, error = "Supply future covariates <required>")
    expect_identical(.foreExportStep(results, data, opts, failedPrediction)$status, "failed")
    expect_match(results[["forecastExport"]]$text, "&lt;required&gt;", fixed = TRUE)
    .foreExportStep(results, data, opts, prediction)
    recorded$noAutomaticRepair <- !file.exists(path)
    opts$forecastExportRequest <- TRUE
    .foreExportStep(results, data, opts, prediction)
  })
  expect_true(output$recorded$notReplayed)
  expect_true(output$recorded$noAutomaticRepair)
  expect_identical(output$recorded$final$status, "success")
  expect_identical(output$result$results$coefTable$status, "complete")
})

test_that("forecast CSV replacement failures retain old bytes and clean temporary files", {
  directory <- tempfile("forecast-rename-")
  dir.create(directory)
  on.exit(unlink(directory, recursive = TRUE), add = TRUE)
  path <- file.path(directory, "forecast.csv")
  writeLines("existing complete file", path)
  testthat::with_mocked_bindings({
    expect_error(.foreExportFunction(".ln1ForeWriteCsv")(data.frame(y = 1:3), path), "could not replace")
  }, file.rename = function(from, to) FALSE, .package = "base")
  expect_identical(readLines(path), "existing complete file")
  expect_identical(list.files(directory, all.files = TRUE, no.. = TRUE), "forecast.csv")
})

test_that("forecast CSV headers distinguish outcome names from time and interval bounds", {
  set.seed(918)
  data <- data.frame(symptom = stats::rnorm(40L), clock = seq_len(40L))
  reserved <- c("t", "lower80", "upper80", "lower95", "upper95")
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  for (outcome in c(reserved, "symptom", "t_forecast", "daily symptom", "sympt\u00f4me")) {
    options <- .foreExportOptions(path)
    options$inputType <- "loadData"
    options$dependent <- outcome
    options$time <- "clock"
    options$covariates <- character()
    options$p <- options$d <- options$q <- 0L
    options$forecastExportRequest <- TRUE
    renamed <- data
    names(renamed)[1L] <- outcome
    result <- jaspTools::runAnalysis("Forecasting", renamed, options, view = FALSE)
    expect_identical(result$status, "complete")
    expect_match(result$results$forecastExport$rawtext, "Forecasts saved")
    exported <- utils::read.csv(path, check.names = FALSE)
    outcomeHeader <- if (outcome %in% reserved) paste0(outcome, "_forecast") else outcome
    expect_identical(names(exported), c("t", outcomeHeader, reserved[-1L]))
    expect_identical(anyDuplicated(names(exported)), 0L)
    rows <- result$results$forecastTable$data
    expect_equal(exported[[outcomeHeader]], vapply(rows, `[[`, numeric(1), "y"))
    for (bound in reserved[-1L])
      expect_equal(exported[[bound]], vapply(rows, `[[`, numeric(1), bound))
  }
})

test_that("an earlier CSV format becomes pending without replaying the saved click", {
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  options <- .foreExportOptions(path)
  options$forecastExportRequest <- TRUE
  output <- .foreExportRun(options, function(results, data, opts, prediction, recorded) {
    previous <- results[["forecastExportState"]]$object
    previous$request$formatVersion <- NULL
    results[["forecastExportState"]] <- jaspBase::createJaspState(previous)
    writeLines("keep previous CSV format", path)
    expect_identical(.foreExportStep(results, data, opts, prediction)$status, "pending")
    expect_identical(readLines(path), "keep previous CSV format")
    opts$forecastExportRequest <- FALSE
    expect_identical(.foreExportStep(results, data, opts, prediction)$status, "success")
  })
  expect_identical(output$result$status, "complete")
})

# forecasting-fit-validation ----
.foreFitFunction <- function(name) getFromNamespace(name, "jaspLearnN1")

.foreFitOptions <- function(p = 0L, q = 0L) {
  options <- jaspTools::analysisOptions("Forecasting")
  options$enableIntroText <- FALSE
  options$inputType <- "loadData"
  options$dependent <- "symptom"
  options$time <- "clock"
  options$covariates <- character()
  options$modelSpecification <- "custom"
  options$p <- p; options$d <- 0L; options$q <- q
  options$plotData <- options$forecastTimeSeries <- FALSE
  options$forecastTable <- TRUE
  options$forecastLength <- 2L
  options$forecastSave <- ""
  options$forecastExportSession <- "fit-validation"
  options$forecastExportRequest <- FALSE
  options
}

.foreFitData <- function(seed = 13L, n = 10L, ar = .5, ma = NULL) {
  set.seed(seed)
  data.frame(symptom = as.numeric(stats::arima.sim(list(ar = ar, ma = ma), n = n)),
             clock = seq_len(n))
}

test_that("overparameterized ARIMA models cannot display or export invalid intervals", {
  data <- .foreFitData()
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  for (p in c(4L, 5L)) {
    options <- .foreFitOptions(p = p, q = 5L)
    prepared <- .foreFitFunction(".ln1ForePrepareData")(data, options)
    # These numerical fixtures formerly returned Inf or a negative variance.
    reference <- forecast::Arima(data$symptom, order = c(p, 0L, 5L), include.constant = TRUE)
    expect_lte(reference$nobs, sum(reference$mask))
    expect_error(.foreFitFunction(".ln1ForeEstimateModelHelper")(prepared, options),
                 "did not converge|too few observations.*residual variance")
    options$forecastSave <- path
    options$forecastExportRequest <- TRUE
    writeLines("keep valid export", path)
    result <- jaspTools::runAnalysis("Forecasting", data, options, view = FALSE)
    expect_identical(result$status, "validationError")
    expect_match(result$results$errorMessage, "did not converge|too few observations.*residual variance")
    expect_null(result$results$forecastTable$data)
    expect_identical(readLines(path), "keep valid export")
  }
})

test_that("the numerical convergence fixture follows the optimizer diagnostics", {
  data <- .foreFitData(seed = 17L, n = 12L, ar = .8, ma = -.7)
  options <- .foreFitOptions(p = 3L, q = 3L)
  reference <- forecast::Arima(data$symptom, order = c(3L, 0L, 3L), include.constant = TRUE)
  expect_gt(reference$nobs - sum(reference$mask), 0)
  expect_true(is.finite(reference$sigma2) && reference$sigma2 > 0)
  prepared <- .foreFitFunction(".ln1ForePrepareData")(data, options)
  # This fixture reached the iteration limit in the audit environment. Other
  # supported optimizers/platforms may converge it; both outcomes are checked.
  if (reference$code != 0L) {
    expect_error(.foreFitFunction(".ln1ForeEstimateModelHelper")(prepared, options), "did not converge")
  } else {
    fit <- .foreFitFunction(".ln1ForeEstimateModelHelper")(prepared, options)
    expect_equal(fit$coef, reference$coef)
    actual <- .foreFitFunction(".ln1ForeForecastHelper")(prepared, fit, options)
    expected <- forecast::forecast(reference, h = 2L, level = c(80, 95))
    expect_true(all(is.finite(as.matrix(actual))))
    expect_equal(actual$y, as.numeric(expected$mean))
    expect_equal(actual$lower95, as.numeric(expected$lower[, "95%"]))
  }
})

test_that("nonconvergence diagnostics block inference and export independently of optimizer behavior", {
  data <- .foreFitData(seed = 71L, n = 80L)
  options <- .foreFitOptions(p = 1L)
  failed <- forecast::Arima(data$symptom, order = c(1L, 0L, 0L), include.constant = TRUE)
  expect_identical(failed$code, 0L)
  for (variance in c(-1, Inf, NaN)) {
    invalidVariance <- failed
    invalidVariance$sigma2 <- variance
    expect_error(.foreFitFunction(".ln1ForeValidateFit")(invalidVariance), "invalid residual variance")
  }
  failed$code <- 1L
  expect_error(.foreFitFunction(".ln1ForeValidateFit")(failed), "did not converge")
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  options$forecastSave <- path
  options$forecastExportRequest <- TRUE
  result <- testthat::with_mocked_bindings({
    jaspTools::runAnalysis("Forecasting", data, options, view = FALSE)
  }, Arima = function(...) failed, .package = "forecast")
  expect_identical(result$status, "validationError")
  expect_match(result$results$errorMessage, "did not converge")
  expect_null(result$results$coefTable$data)
  expect_false(file.exists(path))
})

test_that("converged fits and supported zero-variance forecasts keep reference values", {
  data <- .foreFitData(seed = 71L, n = 80L)
  options <- .foreFitOptions(p = 1L)
  prepared <- .foreFitFunction(".ln1ForePrepareData")(data, options)
  fit <- .foreFitFunction(".ln1ForeEstimateModelHelper")(prepared, options)
  reference <- forecast::Arima(data$symptom, order = c(1L, 0L, 0L), include.constant = TRUE)
  expect_equal(fit$coef, reference$coef)
  prediction <- .foreFitFunction(".ln1ForeForecastHelper")(prepared, fit, options)
  expected <- forecast::forecast(reference, h = 2L, level = c(80, 95))
  expect_equal(prediction$y, as.numeric(expected$mean))
  expect_equal(prediction$lower95, as.numeric(expected$lower[, "95%"]))

  for (automatic in c(TRUE, FALSE)) {
    options$modelSpecification <- if (automatic) "auto" else "custom"
    options$p <- options$q <- 0L; options$d <- 2L
    prepared <- data.frame(y = rep(0, 100L), t = seq_len(100L))
    fit <- .foreFitFunction(".ln1ForeEstimateModelHelper")(prepared, options)
    expect_identical(fit$sigma2, 0)
    expect_true(all(!fit$mask))
    prediction <- .foreFitFunction(".ln1ForeForecastHelper")(prepared, fit, options)
    expect_equal(unname(as.matrix(prediction[, -1L])), matrix(0, 2L, 5L))
  }
})

test_that("invalid forecast values preserve coefficients and cannot overwrite a CSV", {
  set.seed(941)
  x <- stats::rnorm(60L)
  data <- data.frame(symptom = c(3 * x + stats::rnorm(60L, sd = .1), NA_real_),
                     clock = seq_len(61L), stress = c(x, 1e308))
  options <- .foreFitOptions()
  options$covariates <- "stress"
  options$forecastLength <- 1L
  prepared <- .foreFitFunction(".ln1ForePrepareData")(data, options)
  fit <- .foreFitFunction(".ln1ForeEstimateModelHelper")(prepared, options)
  expect_error(suppressWarnings(.foreFitFunction(".ln1ForeForecastHelper")(prepared, fit, options)),
                 "could not be computed as finite values")
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  writeLines("keep valid export", path)
  options$forecastSave <- path
  options$forecastExportRequest <- TRUE
  result <- suppressWarnings(jaspTools::runAnalysis("Forecasting", data, options, view = FALSE))
  expect_identical(result$status, "complete")
  expect_identical(result$results$coefTable$status, "complete")
  expect_gt(length(result$results$coefTable$data), 0L)
  expect_match(paste(unlist(result$results$forecastTable), collapse = " "),
               "could not be computed as finite values")
  expect_match(result$results$forecastExport$rawtext, "could not be saved")
  expect_identical(readLines(path), "keep valid export")
})

test_that("forecast result shapes cannot silently recycle values across requested times", {
  data <- .foreFitData(seed = 71L, n = 80L)
  options <- .foreFitOptions()
  prepared <- .foreFitFunction(".ln1ForePrepareData")(data, options)
  fit <- .foreFitFunction(".ln1ForeEstimateModelHelper")(prepared, options)
  complete <- forecast::forecast(fit, h = 2L, level = c(80, 95))
  for (field in c("mean", "lower", "upper")) {
    incomplete <- complete
    incomplete[[field]] <- if (field == "mean") complete$mean[1L] else
      complete[[field]][1L, , drop = FALSE]
    testthat::with_mocked_bindings({
      expect_error(.foreFitFunction(".ln1ForeForecastHelper")(prepared, fit, options),
                   "could not be computed as finite values")
    }, forecast = function(...) incomplete, .package = "forecast")
  }
})

test_that("a fit-validation failure consumes its export click until an explicit retry", {
  data <- .foreFitData()
  options <- .foreFitOptions()
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  options$forecastSave <- path
  run <- .foreFitFunction("Forecasting")
  save <- .foreFitFunction(".ln1ForeSaveForecast")
  load <- getFromNamespace("loadJaspResults", "jaspBase")
  native <- NULL
  entered <- FALSE
  testthat::local_mocked_bindings(loadJaspResults = function(name) {
    native <<- load(name)
    native
  }, .package = "jaspBase")
  result <- testthat::with_mocked_bindings({
    jaspTools::runAnalysis("Forecasting", data, options, view = FALSE)
  }, .ln1ForeSaveForecast = function(jaspResults, dataset, options, result, ready, clicked) {
    save(jaspResults, dataset, options, result, ready, clicked)
    if (entered) return(invisible(NULL))
    entered <<- TRUE
    change <- function() native$changeOptions(jsonlite::toJSON(options))
    options$p <- options$q <- 5L
    options$forecastExportRequest <- TRUE
    change()
    # The replay uses encoded option names. Read the matching native data
    # again, just as Forecasting does when the model changes in JASP.
    expect_error(run(jaspResults, NULL, options), "did not converge|too few observations")
    expect_true(jaspResults[["forecastExportState"]]$object$observedRequest)
    expect_false(file.exists(path))
    options$p <- options$q <- 0L
    change()
    run(jaspResults, NULL, options)
    expect_false(file.exists(path))
    expect_identical(jaspResults[["forecastExportState"]]$object$status, "pending")
    options$forecastExportRequest <- FALSE
    change()
    run(jaspResults, NULL, options)
    expect_true(file.exists(path))
    expect_identical(jaspResults[["forecastExportState"]]$object$status, "success")
  }, .package = "jaspLearnN1")
  expect_true(entered)
  expect_identical(result$status, "complete")
})

# forecasting-native-export ----
test_that("native forecast invalidation refreshes predictions without replaying CSV exports", {
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  options <- jaspTools::analysisOptions("Forecasting")
  options$enableIntroText <- FALSE
  options$inputType <- "simulateData"
  options$seed <- 713L
  options$numSamples <- 80L
  options$noiseSd <- 1
  options$simArEffects <- list(list(simArEffect = .7))
  options$simMaEffects <- list()
  options$simIEffect <- 0L
  options$modelSpecification <- "custom"
  options$p <- options$d <- options$q <- 0L
  options$plotData <- FALSE
  options$forecastTimeSeries <- TRUE
  options$forecastTimeSeriesObserved <- TRUE
  options$forecastTimeSeriesType <- "both"
  options$forecastTable <- TRUE
  options$forecastLength <- 3L
  options$forecastSave <- path
  options$forecastExportSession <- "native-invalidation-form"
  options$forecastExportRequest <- FALSE

  module <- function(name) getFromNamespace(name, "jaspLearnN1")
  run <- module("Forecasting")
  save <- module(".ln1ForeSaveForecast")
  estimate <- module(".ln1ForeEstimateModelHelper")
  predict <- module(".ln1ForeForecastHelper")
  plot <- module(".ln1ForeForecastPlotFill")
  write <- module(".ln1ForeWriteCsv")
  load <- getFromNamespace("loadJaspResults", "jaspBase")
  native <- NULL
  recorded <- new.env(parent = emptyenv())
  recorded$entered <- FALSE
  recorded$fits <- recorded$predictions <- recorded$plots <- recorded$writes <- 0L
  # Capture the initialized native context. changeOptions performs the actual
  # dependency invalidation used by JASP; this is not a Desktop lifecycle test.
  testthat::local_mocked_bindings(loadJaspResults = function(name) {
    native <<- load(name)
    native
  }, .package = "jaspBase")
  result <- testthat::with_mocked_bindings({
    jaspTools::runAnalysis("Forecasting", NULL, options, view = FALSE)
  }, .ln1ForeEstimateModelHelper = function(...) {
    recorded$fits <- recorded$fits + 1L
    estimate(...)
  }, .ln1ForeForecastHelper = function(...) {
    recorded$predictions <- recorded$predictions + 1L
    predict(...)
  }, .ln1ForeForecastPlotFill = function(...) {
    recorded$plots <- recorded$plots + 1L
    plot(...)
  }, .ln1ForeWriteCsv = function(data, path) {
    recorded$writes <- recorded$writes + 1L
    write(data, path)
  }, .ln1ForeSaveForecast = function(jaspResults, dataset, options, result, ready, clicked) {
    save(jaspResults, dataset, options, result, ready, clicked)
    if (recorded$entered) return(invisible(NULL))
    recorded$entered <- TRUE
    counts <- function() c(recorded$fits, recorded$predictions, recorded$plots)
    change <- function() {
      native$changeOptions(nativeOptionsJson(options))
    }
    journal <- function() jaspResults[["forecastExportState"]]$object
    recorded$initialWrites <- recorded$writes
    recorded$initialAbsent <- !file.exists(path)
    recorded$initialCounts <- counts()

    options$forecastExportRequest <- TRUE
    change()
    run(jaspResults, NULL, options)
    recorded$first <- journal()
    recorded$firstCsv <- utils::read.csv(path, check.names = FALSE)
    recorded$firstCounts <- counts()
    writeLines("external edits must survive recalculation", path)

    options$forecastTimeSeriesObserved <- FALSE
    change()
    recorded$appearanceRetainsModel <- !is.null(jaspResults[["modelState"]])
    recorded$appearanceRetainsPredictions <- !is.null(jaspResults[["forecastResult"]])
    recorded$appearanceClearsPlot <- is.null(jaspResults[["forecastPlot"]])
    recorded$appearanceRetainsEvent <- isTRUE(journal()$observedRequest)
    run(jaspResults, NULL, options)
    recorded$appearanceCounts <- counts()
    recorded$appearanceStatus <- journal()$status

    options$forecastLength <- 5L
    change()
    recorded$horizonRetainsModel <- !is.null(jaspResults[["modelState"]])
    recorded$horizonClearsPredictions <- is.null(jaspResults[["forecastResult"]])
    recorded$horizonRetainsEvent <- isTRUE(journal()$observedRequest)
    run(jaspResults, NULL, options)
    recorded$horizonCounts <- counts()
    recorded$horizonStatus <- journal()$status

    options$p <- 1L
    change()
    recorded$modelClears <- vapply(c("modelState", "forecastResult", "forecastPlot", "forecastTable"),
      function(key) is.null(jaspResults[[key]]), logical(1))
    recorded$modelRetainsEvent <- isTRUE(journal()$observedRequest)
    run(jaspResults, NULL, options)
    recorded$modelCounts <- counts()
    recorded$modelStatus <- journal()$status
    recorded$modelOrder <- jaspResults[["modelState"]]$object$arma[c(1L, 6L, 2L)]
    recorded$updatedPredictions <- jaspResults[["forecastResult"]]$object$predictions
    recorded$beforeSecondWrites <- recorded$writes
    recorded$preserved <- identical(readLines(path), "external edits must survive recalculation")

    # FALSE is the next real button transition, not an unchecked no-op.
    options$forecastExportRequest <- FALSE
    change()
    run(jaspResults, NULL, options)
    recorded$second <- journal()
    recorded$secondCounts <- counts()
    recorded$secondCsv <- utils::read.csv(path, check.names = FALSE)
    recorded$secondWrites <- recorded$writes

    # Leave a TRUE token in the old session, then model the actual form reset:
    # a fresh session and FALSE must not replay that saved export request.
    options$forecastExportRequest <- TRUE
    change()
    run(jaspResults, NULL, options)
    recorded$beforeRestoreWrites <- recorded$writes
    writeLines("preserve while reopening", path)
    options$forecastExportSession <- "reopened-invalidation-form"
    options$forecastExportRequest <- FALSE
    change()
    recorded$restoreRetainsJournal <- !is.null(jaspResults[["forecastExportState"]])
    run(jaspResults, NULL, options)
    recorded$reopened <- journal()
    recorded$reopenedPreserved <- identical(readLines(path), "preserve while reopening")
    recorded$finalCounts <- counts()
  }, .package = "jaspLearnN1")

  expect_identical(result$status, "complete")
  expect_identical(recorded$initialWrites, 0L)
  expect_true(recorded$initialAbsent)
  expect_identical(recorded$initialCounts, c(1L, 1L, 1L))
  expect_identical(recorded$first$status, "success")
  expect_equal(nrow(recorded$firstCsv), 3L)
  expect_identical(recorded$firstCounts, recorded$initialCounts)
  expect_true(recorded$appearanceRetainsModel)
  expect_true(recorded$appearanceRetainsPredictions)
  expect_true(recorded$appearanceClearsPlot)
  expect_true(recorded$appearanceRetainsEvent)
  expect_identical(recorded$appearanceCounts, c(1L, 1L, 2L))
  expect_identical(recorded$appearanceStatus, "success")
  expect_true(recorded$horizonRetainsModel)
  expect_true(recorded$horizonClearsPredictions)
  expect_true(recorded$horizonRetainsEvent)
  expect_identical(recorded$horizonCounts, c(1L, 2L, 3L))
  expect_identical(recorded$horizonStatus, "pending")
  expect_true(all(recorded$modelClears))
  expect_true(recorded$modelRetainsEvent)
  expect_identical(recorded$modelCounts, c(2L, 3L, 4L))
  expect_identical(recorded$modelStatus, "pending")
  expect_equal(recorded$modelOrder, c(1, 0, 0))
  expect_identical(recorded$beforeSecondWrites, 1L)
  expect_true(recorded$preserved)
  expect_identical(recorded$second$status, "success")
  expect_identical(recorded$secondCounts, recorded$modelCounts)
  expect_identical(recorded$secondWrites, 2L)
  expectedCsv <- recorded$updatedPredictions
  names(expectedCsv)[names(expectedCsv) == "y"] <- "Outcome"
  expect_equal(recorded$secondCsv, expectedCsv, ignore_attr = TRUE)
  expect_equal(nrow(recorded$secondCsv), 5L)
  expect_gt(max(abs(recorded$firstCsv$Outcome - recorded$secondCsv$Outcome[1:3])), 1e-4)
  expect_identical(recorded$beforeRestoreWrites, 3L)
  expect_true(recorded$restoreRetainsJournal)
  expect_true(recorded$reopenedPreserved)
  expect_identical(recorded$reopened$session, "reopened-invalidation-form")
  expect_false(recorded$reopened$observedRequest)
  expect_identical(recorded$writes, recorded$beforeRestoreWrites)
  expect_identical(recorded$finalCounts, recorded$modelCounts)
})

# forecasting-time ----
# Timing tolerances must be relative to the sampling interval, not to an
# arbitrary unit of 1. These tests cover both history and requested future rows.
.foreTimeFunction <- function(name) getFromNamespace(name, "jaspLearnN1")

.foreTimeOptions <- function() {
  options <- jaspTools::analysisOptions("Forecasting")
  options$enableIntroText <- FALSE
  options$inputType <- "loadData"
  options$dependent <- "symptom"
  options$time <- "clock"
  options$covariates <- "stress"
  options$modelSpecification <- "custom"
  options$p <- 0L
  options$d <- 0L
  options$q <- 0L
  options$plotData <- FALSE
  options$forecastLength <- 2L
  options$forecastTable <- FALSE
  options$forecastTimeSeries <- FALSE
  options$forecastSave <- ""
  options
}

.foreTimeFixture <- function(step = 1e-9, origin = 0) {
  set.seed(8704)
  stress <- rnorm(63L)
  data.frame(symptom = c(3 + 2 * stress[1:60] + rnorm(60L, sd = .2), rep(NA_real_, 3L)),
             clock = origin + step * seq_len(63L), stress = stress)
}

.foreTimePrepare <- function(data, options) {
  .foreTimeFunction(".ln1ForePrepareData")(data, options)
}

.foreTimeFit <- function(data, options) {
  .foreTimeFunction(".ln1ForeEstimateModelHelper")(data, options)
}

.foreTimePredict <- function(data, fit, options) {
  .foreTimeFunction(".ln1ForeForecastHelper")(data, fit, options)
}

test_that("tiny time units cannot conceal irregular historical sampling", {
  step <- .foreTimeFunction(".ln1ForeTimeStep")
  expect_error(step(data.frame(t = c(0, 1e-9, 4e-9, 1e-8))), "equally spaced")
  for (scale in c(1e-12, .1, 7)) {
    regular <- data.frame(t = scale * seq_len(60L))
    expect_lt(abs(step(regular) / scale - 1), 1e-12)
    regular$t[30L] <- regular$t[30L] + .25 * scale
    expect_error(step(regular), "equally spaced")
  }
  for (invalid in list(c(1, 2, Inf), c(1, NA_real_, 3), c(1, 1, 2)))
    expect_error(step(data.frame(t = invalid)), "finite|unique")
})

test_that("tiny future time units preserve the intended forecast horizon", {
  options <- .foreTimeOptions()
  data <- .foreTimeFixture()
  prepared <- .foreTimePrepare(data, options)
  fit <- .foreTimeFit(prepared, options)
  prediction <- .foreTimePredict(prepared, fit, options)
  expect_lt(max(abs(prediction$t - data$clock[61:62])), 1e-20)

  # These were previously accepted because 50 intervals were less than 1e-7.
  invalid <- data
  invalid$clock[61:63] <- invalid$clock[61:63] + 50e-9
  invalidPrepared <- .foreTimePrepare(invalid, options)
  expect_equal(stats::coef(.foreTimeFit(invalidPrepared, options)), stats::coef(fit))
  expect_error(.foreTimePredict(invalidPrepared, fit, options), "requested future time")
  invalid <- data
  invalid$clock[62L] <- invalid$clock[61L]
  expect_error(.foreTimePredict(.foreTimePrepare(invalid, options), fit, options),
               "requested future time")
})

test_that("fractional clocks tolerate representable roundoff at a large origin", {
  options <- .foreTimeOptions()
  smallOrigin <- .foreTimeFixture(step = .1)
  largeOrigin <- .foreTimeFixture(step = .1, origin = 1e9)
  smallPrepared <- .foreTimePrepare(smallOrigin, options)
  largePrepared <- .foreTimePrepare(largeOrigin, options)
  smallFit <- .foreTimeFit(smallPrepared, options)
  largeFit <- .foreTimeFit(largePrepared, options)
  expect_equal(stats::coef(largeFit), stats::coef(smallFit), tolerance = 1e-12)
  smallPrediction <- .foreTimePredict(smallPrepared, smallFit, options)
  largePrediction <- .foreTimePredict(largePrepared, largeFit, options)
  expect_equal(largePrediction$y, smallPrediction$y, tolerance = 1e-12)
  expect_lt(max(abs(largePrediction$t - largeOrigin$clock[61:62])), 2e-6)
  invalid <- largeOrigin
  invalid$clock[62L] <- invalid$clock[62L] + .01
  expect_error(.foreTimePredict(.foreTimePrepare(invalid, options), largeFit, options),
               "requested future time")
})

test_that("forecast clocks reject inadequate precision and overflowing future times", {
  step <- .foreTimeFunction(".ln1ForeTimeStep")
  # At this origin, adding successive unit steps would repeat a timestamp.
  expect_error(step(data.frame(t = c(2^53 - 2, 2^53 - 1))), "precision|relative")
  options <- .foreTimeOptions()
  options$covariates <- character()
  options$forecastLength <- 2000L
  historical <- data.frame(y = seq_len(60L), t = 1e307 + seq_len(60L) * 1e305)
  # Clock validation happens before forecasting, so no fitted object is needed.
  expect_error(.foreTimePredict(historical, NULL, options), "cannot be represented")
})

test_that("bad future clocks affect only requested forecast outputs", {
  options <- .foreTimeOptions()
  data <- .foreTimeFixture()
  reference <- .foreTimePrepare(data, options)
  fit <- .foreTimeFit(reference, options)
  invalid <- data
  invalid$clock[62L] <- invalid$clock[62L] + .4e-9
  invalid$clock[63L] <- NA_real_
  invalid$stress[63L] <- NA_real_
  prepared <- .foreTimePrepare(invalid, options)
  expect_equal(stats::coef(.foreTimeFit(prepared, options)), stats::coef(fit))
  options$forecastLength <- 1L
  expect_equal(.foreTimePredict(prepared, fit, options),
               .foreTimePredict(reference, fit, options), tolerance = 1e-12)

  options$forecastLength <- 2L
  options$forecastTable <- TRUE
  result <- jaspTools::runAnalysis("Forecasting", invalid, options, view = FALSE)
  expect_identical(result$status, "complete")
  expect_gt(length(result$results$coefTable$data), 0L)
  expect_match(paste(unlist(result$results$forecastTable), collapse = " "),
               "requested future time")
  # Shortening the requested horizon leaves the malformed later rows unused.
  options$forecastLength <- 1L
  shorter <- jaspTools::runAnalysis("Forecasting", invalid, options, view = FALSE)
  expect_identical(shorter$status, "complete")
  expect_length(shorter$results$forecastTable$data, 1L)
})

# forecasting-validation ----
.foreValidationFunction <- function(name) getFromNamespace(name, "jaspLearnN1")
.foreSimulationOptions <- function() list(seed = 1L, noiseSd = 1, numSamples = 100L,
  simArEffects = list(list(simArEffect = .2)), simMaEffects = list(list(simMaEffect = .8)), simIEffect = 1L)

test_that("forecast simulation returns N observations and preserves the seeded d=1 sequence", {
  simulate <- .foreValidationFunction(".ln1ForeSimulateData")
  for (d in 0:2) {
    options <- .foreSimulationOptions()
    options$simIEffect <- d
    actual <- simulate(options)
    set.seed(options$seed)
    reference <- as.numeric(stats::arima.sim(list(ar = .2, ma = .8, order = c(1, d, 1)),
                                             n = options$numSamples, sd = options$noiseSd))
    if (d > 0) reference <- reference[-seq_len(d)]
    expect_identical(nrow(actual), 100L)
    expect_identical(actual$t, seq_len(100L))
    expect_identical(actual$y, reference)
    expect_identical(simulate(options), actual)
  }
  options$numSamples <- 2L
  for (d in 0:2) {
    options$simIEffect <- d
    expect_identical(nrow(simulate(options)), 2L)
  }
})

test_that("simulation input validation handles counts, noise, coefficients and AR stationarity", {
  validate <- .foreValidationFunction(".ln1ForeValidateSimulation")
  simulate <- .foreValidationFunction(".ln1ForeSimulateData")
  for (n in c(0, 1, 2.5, NA, Inf)) {
    options <- .foreSimulationOptions(); options$numSamples <- n
    expect_error(validate(options), "at least two|whole number")
  }
  for (sd in c(-1, Inf, NA)) {
    options <- .foreSimulationOptions(); options$noiseSd <- sd
    expect_error(validate(options), "standard deviation")
  }
  for (d in c(-1, .5, Inf, NA)) {
    options <- .foreSimulationOptions(); options$simIEffect <- d
    expect_error(validate(options), "differencing")
  }
  for (ar in list(c(1), c(-1), c(1.2), c(.9, .9))) {
    options <- .foreSimulationOptions()
    options$simArEffects <- lapply(ar, function(value) list(simArEffect = value))
    expect_error(simulate(options), "stationary")
  }
  for (value in c(Inf, NA)) {
    options <- .foreSimulationOptions(); options$simMaEffects[[1]]$simMaEffect <- value
    expect_error(validate(options), "finite number")
  }
  for (ar in list(c(.5), c(-.5), c(.4, -.2), numeric())) {
    options <- .foreSimulationOptions()
    options$simArEffects <- lapply(ar, function(value) list(simArEffect = value))
    expect_true(all(is.finite(simulate(options)$y)))
  }
  options <- .foreSimulationOptions(); options$noiseSd <- 0
  expect_equal(simulate(options)$y, rep(0, 100L))
  options$seed <- Inf
  expect_error(validate(options), "seed")
})

test_that("forecast horizon resource bounds reject rather than truncate requests", {
  validate <- .foreValidationFunction(".ln1ForeValidateHorizon")
  for (h in c(1, 10000)) expect_silent(validate(h))
  for (h in c(0, -1, 1.5, 10001, Inf, NA))
    expect_error(validate(h), "between 1 and 10000")
})

test_that("forecast labels and caveats describe unchanged coefficient and interval calculations", {
  set.seed(308)
  y <- 8 + as.numeric(stats::arima.sim(list(ar = .3), 80L))
  rows <- .foreValidationFunction(".ln1ForeCoefficientRows")
  note <- .foreValidationFunction(".ln1ForeModelNote")
  options <- list(inputType = "simulateData", coefficientCiLevel = .975, modelSpecification = "custom")
  fit <- forecast::Arima(y, order = c(1, 0, 0), include.constant = TRUE)
  actual <- rows(fit, options)
  expect_identical(actual$coefficients[1L], "Mean")
  expect_match(note(fit, options), "process mean")
  df <- fit$nobs - length(fit$coef)
  expectedOrder <- c(which(names(fit$coef) == "intercept"), which(names(fit$coef) != "intercept"))
  expectedSe <- unname(sqrt(diag(fit$var.coef))[expectedOrder])
  expected <- unname(fit$coef[expectedOrder])
  expect_equal(actual$SE, expectedSe)
  expect_equal(actual$p, 2 * (1 - stats::pt(abs(expected / expectedSe), df)))
  expect_equal(actual$lower, expected - stats::qt(.9875, df) * expectedSe)
  drift <- forecast::Arima(y, order = c(0, 1, 0), include.constant = TRUE)
  expect_match(note(drift, options), "drift term")
  predictor <- matrix(rnorm(80), ncol = 1, dimnames = list(NULL, "xreg1"))
  regression <- forecast::Arima(y, order = c(0, 0, 0), xreg = predictor, include.constant = TRUE)
  options$inputType <- "loadData"; options$covariates <- "stress"
  expect_identical(rows(regression, options)$coefficients[1L], "Intercept")
  expect_match(note(regression, options), "regression intercept")
  options$modelSpecification <- "auto"; options$modelSpecificationAutoIc <- "aicc"
  expect_match(note(regression, options), "AICc")
  predictionNote <- .foreValidationFunction(".ln1ForePredictionNote")(options)
  expect_match(predictionNote, "parameter estimates and model selection")
  expect_match(predictionNote, "future covariate")
})

# forecasting ----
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
	# The seeded Windows and Linux fits differ by 1.6e-8 relatively at MA(1)'s p-value.
	jaspTools::expect_snapshot_table(snapshotTableNode, "simulated-data-input-works",
	                                 columns = list(p = list(rtol = 2e-8)))

	plotName <- results[["results"]][["dataPlot"]][["data"]]
	testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
	jaspTools::expect_equal_plots(testPlot, "data-plot")
})
