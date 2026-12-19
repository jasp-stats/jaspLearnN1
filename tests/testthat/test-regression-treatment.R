# treatment-plot-legend ----
# Inspect the rendered guide, not just a theme declaration: JASP's raw theme
# suppresses legends even when the phase colour mapping and scale are present.
.treatLegendText <- function(grob) {
  if (inherits(grob, "text"))
    return(as.character(grob$label))
  children <- c(grob$grobs, as.list(grob$children))
  unlist(lapply(children, .treatLegendText), use.names = FALSE)
}

test_that("Treatment raw-data plots identify every phase in a vertical legend", {
  phases <- c("Baseline without treatment", "Treatment with support",
              "Treatment without support", "Follow-up after treatment")
  data <- data.frame(y = c(1, 3, 2, 4, 3, 5, 2, 3, 1, 2, 1, 3),
                     t = seq_len(12),
                     phase = factor(rep(phases, each = 3), levels = phases))
  plotFunction <- getFromNamespace(".ln1TreatCreateDataPlotFill", "jaspLearnN1")

  for (mode in c("simulateData", "loadData")) {
    options <- list(inputType = mode, dependent = "Outcome", time = "Clock",
                    phase = "Treatment stage")
    plotData <- data
    if (mode == "loadData")
      names(plotData) <- c("Outcome", "Clock", "Treatment stage")
    plot <- plotFunction(plotData, options)
    built <- ggplot2::ggplot_build(plot)
    figure <- ggplot2::ggplotGrob(plot)
    guides <- figure$grobs[grepl("^guide-box", figure$layout$name)]
    guides <- Filter(function(grob) inherits(grob, "gtable"), guides)
    expect_equal(length(guides), 1L, info = mode)
    legend <- guides[[1L]]
    expect_equal(sort(.treatLegendText(legend)), sort(c("Phase", phases)), info = mode)
    expect_equal(plot$theme$legend.position, "bottom", info = mode)

    # Long phase names occupy separate rows instead of sharing a crowded row.
    keys <- legend$grobs[[which(legend$layout$name == "guides")]]
    labelPositions <- keys$layout[grepl("^label", keys$layout$name), ]
    expect_equal(nrow(labelPositions), length(phases), info = mode)
    expect_equal(length(unique(labelPositions$l)), 1L, info = mode)
    expect_equal(length(unique(labelPositions$t)), length(phases), info = mode)

    # The legend is backed by the same phase scale as both observed layers.
    scale <- built$plot$scales$get_scales("colour")
    expect_equal(as.character(scale$get_labels()), phases, info = mode)
    phaseColumn <- if (mode == "loadData") "Treatment stage" else "phase"
    expectedColours <- unname(scale$map(plotData[[phaseColumn]]))
    for (layer in built$data[1:2])
      expect_equal(layer$colour, expectedColours, info = mode)
  }
})

# treatment-time-cache ----
test_that("legacy Treatment models and outputs are rebuilt with phase comparisons", {
  set.seed(447)
  n <- 120L
  clock <- seq_len(n)
  data <- data.frame(
    symptom = 1 + .02 * clock + rep(c(0, 2, 1), each = 40L) +
      as.numeric(stats::arima.sim(list(ar = .6), n = n, sd = .4)),
    clock = clock,
    stage = factor(rep(c("baseline", "treatment", "followup"), each = 40L)))
  permutation <- c(seq(2L, 120L, 2L), seq(1L, 119L, 2L))
  options <- jaspTools::analysisOptions("Treatment")
  options$enableIntroText <- FALSE
  options$inputType <- "loadData"
  options$dependent <- "symptom"
  options$time <- "clock"
  options$phase <- "stage"
  options$plotData <- FALSE
  options$plotAnalysis <- FALSE
  options$coefficientsTable <- TRUE
  options$autocorrelationTable <- TRUE
  options$phaseComparisons <- TRUE
  options$phaseSummary <- TRUE
  options$comparisonPhase <- ""
  options$referencePhase <- ""

  referenceData <- data.frame(y = data$symptom, time = data$clock,
                              phase = data$stage, occasion = clock)
  reference <- nlme::gls(y ~ time * phase, data = referenceData, method = "REML",
                         correlation = nlme::corAR1(form = ~ occasion),
                         na.action = stats::na.exclude)
  referencePhi <- unname(stats::coef(reference$modelStruct$corStruct, unconstrained = FALSE))
  rows <- function(table) do.call(rbind, lapply(table$data, as.data.frame))

  originalUpgrade <- getFromNamespace(".ln1TreatUpgradeState", "jaspLearnN1")
  originalEstimate <- getFromNamespace(".ln1TreatEstimateModel", "jaspLearnN1")
  for (oldVersion in list(NULL, 1L, 2L, 3L, 4L, 5L, 6L)) {
    recorded <- new.env(parent = emptyenv())
    recorded$called <- FALSE
    result <- testthat::with_mocked_bindings({
      jaspTools::runAnalysis("Treatment", data[permutation, ], options, view = FALSE)
    }, .ln1TreatUpgradeState = function(jaspResults) {
      # Construct native objects only inside runAnalysis's initialized context.
      recorded$called <- TRUE
      # Version 1 fixed chronology but retained the random intercept; version 2
      # already used GLS. Older unmarked caches also used input row order.
      oldData <- if (is.null(oldVersion)) data[permutation, , drop = FALSE] else data
      oldData$g <- 1L
      oldData$occasion <- oldData$clock
      correlation <- if (is.null(oldVersion)) nlme::corAR1() else nlme::corAR1(form = ~ occasion)
      oldFit <- if (!is.null(oldVersion) && oldVersion >= 2L) {
        nlme::gls(symptom ~ clock * stage, data = oldData, correlation = correlation,
                   method = "REML", na.action = stats::na.exclude)
      } else {
        nlme::lme(symptom ~ clock * stage, data = oldData,
                    random = ~ 1 | g, correlation = correlation)
      }
      recorded$oldPhi <- unname(stats::coef(oldFit$modelStruct$corStruct, unconstrained = FALSE))
      jaspResults[["modelState"]] <- jaspBase::createJaspState(object = oldFit)
      jaspResults[["modelErrorState"]] <- jaspBase::createJaspState(object = "Earlier fit failure")
      jaspResults[["simulatedDataState"]] <- jaspBase::createJaspState(object = oldData)
      for (key in c("coefTable", "autoCorTable", "phaseComparisons", "phaseSummary")) {
        table <- jaspBase::createJaspTable(paste("Legacy", key))
        table$addColumnInfo(name = "coef", type = "number")
        table$addRows(data.frame(coef = -999))
        jaspResults[[key]] <- table
      }
      for (key in c("dataPlot", "analysisPlot")) {
        jaspResults[[key]] <- jaspBase::createJaspPlot(
          plot = ggplot2::ggplot(oldData, ggplot2::aes(x = clock, y = symptom)) +
            ggplot2::geom_point(), title = paste("Legacy", key))
      }
      for (key in c("timeInfo", "introText"))
        jaspResults[[key]] <- jaspBase::createJaspHtml("Legacy timing", title = key)
      if (is.null(oldVersion)) {
        jaspResults[["treatmentTimeVersion"]] <- NULL
      } else {
        jaspResults[["treatmentTimeVersion"]] <- jaspBase::createJaspState(object = oldVersion)
      }

      originalUpgrade(jaspResults)
      keys <- c("simulatedDataState", "modelState", "modelErrorState", "coefTable", "autoCorTable",
                "dataPlot", "analysisPlot", "timeInfo", "introText", "phaseComparisons", "phaseSummary")
      recorded$cleared <- vapply(keys, function(key) is.null(jaspResults[[key]]), logical(1))
      recorded$version <- jaspResults[["treatmentTimeVersion"]]$object

      # Once the current marker exists, another entry must keep valid states.
      sentinel <- list(marker = "already rebuilt")
      jaspResults[["modelState"]] <- jaspBase::createJaspState(object = sentinel)
      originalUpgrade(jaspResults)
      recorded$idempotent <- identical(jaspResults[["modelState"]]$object, sentinel)
      recorded$secondVersion <- jaspResults[["treatmentTimeVersion"]]$object
      jaspResults[["modelState"]] <- NULL
    }, .ln1TreatEstimateModel = function(jaspResults, dataset, options, ready) {
      originalEstimate(jaspResults, dataset, options, ready)
      recorded$rebuilt <- jaspResults[["modelState"]]$object
    }, .package = "jaspLearnN1")

    expect_true(recorded$called)
    expect_true(all(recorded$cleared))
    expect_identical(recorded$version, 7L)
    expect_true(recorded$idempotent)
    expect_identical(recorded$secondVersion, 7L)
    expect_identical(result$status, "complete")
    expect_s3_class(recorded$rebuilt, "gls")
    expect_null(recorded$rebuilt$modelStruct$reStruct)
    expect_false(inherits(recorded$rebuilt, "lme"))

    coefficients <- rows(result$results$coefTable)
    autocorrelation <- rows(result$results$autoCorTable)
    expect_equal(coefficients$coef, unname(stats::coef(reference)), tolerance = 1e-7)
    expect_equal(coefficients$SE, unname(sqrt(diag(stats::vcov(reference)))), tolerance = 1e-7)
    expect_equal(autocorrelation$coef, referencePhi, tolerance = 1e-7)
    if (is.null(oldVersion))
      expect_gt(abs(recorded$oldPhi - referencePhi), .1)
    expect_null(result$results$dataPlot)
    expect_null(result$results$analysisPlot)
    expect_null(result$results$introText)
    expect_false(is.null(result$results$timeInfo))
    comparisons <- rows(result$results$phaseComparisons)
    summaries <- rows(result$results$phaseSummary)
    expect_equal(comparisons$comparisonPhase, rep("treatment", 2L))
    expect_equal(comparisons$referencePhase, rep("baseline", 2L))
    expect_equal(nrow(summaries), 6L)
    expect_true(all(is.finite(comparisons$estimate)))
    expect_true(all(is.finite(summaries$estimate)))
  }
})

# treatment-time-output ----
test_that("Treatment plots preserve missing positions and decode selected labels", {
  set.seed(447)
  n <- 120L
  occasion <- seq_len(n)
  phase <- factor(rep(c("baseline", "treatment", "followup"), each = 40L))
  y <- 1 + .02 * occasion + rep(c(0, 2, 1), each = 40L) +
    as.numeric(stats::arima.sim(list(ar = .6), n = n, sd = .4))
  missing <- c(1L, 8L, 9L, 40L, 65L, 120L)
  y[missing] <- NA_real_
  # 'fitted' was previously overwritten when constructing the analysis plot.
  data <- data.frame(fitted = y, check.names = FALSE)
  data[["Measurement clock"]] <- 100 + 7 * (occasion - 1L)
  data[["Treatment phase"]] <- phase
  options <- jaspTools::analysisOptions("Treatment")
  # jaspTools does not resolve dynamic dropdown defaults.
  options$comparisonPhase <- options$referencePhase <- ""
  options$inputType <- "loadData"
  options$enableIntroText <- FALSE
  options$dependent <- "fitted"
  options$time <- "Measurement clock"
  options$phase <- "Treatment phase"
  options$dependent.types <- options$time.types <- "scale"
  options$phase.types <- "nominal"
  options$plotData <- options$plotAnalysis <- TRUE
  options$coefficientsTable <- TRUE
  options$autocorrelationTable <- FALSE

  # The native bridge encodes the input and installs its own decoder.
  result <- jaspTools::runAnalysis("Treatment", data[n:1, ], options, view = FALSE)
  columns <- names(jaspSyntax::readLoadedDataset(decode = FALSE))
  expect_length(columns, 3L)
  expect_setequal(jaspSyntax::decodeColumnNames(columns), names(data))
  expect_false(any(columns %in% names(data)))
  expect_identical(result$status, "complete")
  expect_match(result$results$timeInfo$rawtext, "114 observed outcomes and 6 missing")
  expect_match(result$results$timeInfo$rawtext, "time units\\): 7")
  expect_match(result$results$timeInfo$rawtext, "not imputed")
  labels <- vapply(result$results$coefTable$data, `[[`, character(1), "name")
  expect_equal(labels, c("(Intercept)", "Measurement clock",
    "Treatment phasefollowup", "Treatment phasetreatment",
    "Measurement clock:Treatment phasefollowup", "Measurement clock:Treatment phasetreatment"))

  referenceData <- data.frame(y = y, time = data[[options$time]], phase = phase,
                              occasion = occasion)
  reference <- nlme::gls(y ~ time * phase, data = referenceData, method = "REML",
    correlation = nlme::corAR1(form = ~ occasion), na.action = stats::na.exclude)
  for (key in c("dataPlot", "analysisPlot")) {
    expect_identical(result$results[[key]]$status, "complete")
    plot <- result$state$figures[[result$results[[key]]$data]]$obj
    labels <- jaspSyntax::decodeColumnNames(names(plot$data))
    expect_equal(plot$data[[match(options$time, labels)]], data[[options$time]])
    expect_equal(plot$data[[match(options$dependent, labels)]], y)
    expect_equal(plot$scales$get_scales("x")$name, options$time)
    expect_equal(plot$scales$get_scales("y")$name, options$dependent)
    built <- ggplot2::ggplot_build(plot)
    points <- built$data[[if (key == "dataPlot") 2L else 1L]]
    points <- points[order(points$x), ]
    expect_equal(points$x, data[[options$time]])
    expect_equal(points$y, y)
    if (key == "analysisPlot") {
      expect_equal(plot$theme$legend.position, "bottom")
      expect_equal(plot$labels$colour, "Phase")
      expect_setequal(as.character(built$plot$scales$get_scales("colour")$get_labels()),
                       levels(phase))
      line <- built$data[[2L]]
      line <- line[order(line$x), ]
      expect_equal(line$x, data[[options$time]])
      expect_equal(which(is.na(line$y)), missing)
      expect_equal(line$y, as.numeric(stats::fitted(reference)), tolerance = 1e-6)
    }
  }
})

test_that("Treatment explains numerically unestimable absolute time values", {
  set.seed(9)
  data <- data.frame(y = rnorm(120), clock = 1.7e9 + seq_len(120),
                     phase = factor(rep(c("baseline", "treatment", "followup"), each = 40)))
  options <- jaspTools::analysisOptions("Treatment")
  # jaspTools does not resolve dynamic dropdown defaults.
  options$comparisonPhase <- options$referencePhase <- ""
  options$inputType <- "loadData"
  options$dependent <- "y"
  options$time <- "clock"
  options$phase <- "phase"
  options$enableIntroText <- FALSE
  options$plotData <- options$plotAnalysis <- FALSE
  result <- jaspTools::runAnalysis("Treatment", data, options, view = FALSE)
  expect_identical(result$status, "complete")
  expect_identical(result$results$phaseComparisons$status, "error")
  expect_match(result$results$phaseComparisons$error$errorMessage, "time relative to the start")
})

# treatment-time ----
# Chronology regression tests. Reference models deliberately construct their
# own observation index instead of using the module's preparation helper.

.treatTimeFunction <- function(name) getFromNamespace(name, "jaspLearnN1")

.treatTimeOptions <- function() {
  options <- jaspTools::analysisOptions("Treatment")
  # jaspTools does not resolve dynamic dropdown defaults.
  options$comparisonPhase <- options$referencePhase <- ""
  options$enableIntroText <- FALSE
  options$inputType <- "loadData"
  options$dependent <- "symptom"
  options$time <- "clock"
  options$phase <- "stage"
  options$plotData <- FALSE
  options$plotAnalysis <- FALSE
  options$coefficientsTable <- TRUE
  options$autocorrelationTable <- TRUE
  options
}

.treatTimeFixture <- function() {
  set.seed(447)
  occasion <- seq_len(120L)
  noise <- as.numeric(stats::arima.sim(list(ar = .6), n = 120L, sd = .4))
  data.frame(symptom = 1 + .02 * occasion + rep(c(0, 2, 1), each = 40L) + noise,
             clock = occasion,
             stage = factor(rep(c("baseline", "treatment", "followup"), each = 40L)))
}

.treatTimePrepare <- function(data, options = .treatTimeOptions()) {
  .treatTimeFunction(".ln1TreatPrepareData")(data, options)
}

.treatTimeFit <- function(data, options = .treatTimeOptions()) {
  .treatTimeFunction(".ln1TreatEstimateModelHelper")(data, options)
}

.treatTimePhi <- function(model) {
  unname(stats::coef(model$modelStruct$corStruct, unconstrained = FALSE))
}

.treatTimeReference <- function(data) {
  ordered <- data[order(data$clock), , drop = FALSE]
  reference <- data.frame(y = ordered$symptom, time = ordered$clock,
                          phase = ordered$stage,
                          occasion = seq_len(nrow(ordered)))
  nlme::gls(y ~ time * phase, data = reference, method = "REML",
            correlation = nlme::corAR1(form = ~ occasion),
            na.action = stats::na.exclude)
}

.treatTimeRows <- function(table) {
  do.call(rbind, lapply(table$data, function(row) {
    as.data.frame(row, stringsAsFactors = FALSE)
  }))
}

test_that("Treatment sorts the whole record by the selected chronological clock", {
  data <- .treatTimeFixture()
  data$clock <- 100 + 7 * (data$clock - 1L)
  permutation <- c(seq(2L, 120L, 2L), seq(1L, 119L, 2L))
  prepared <- .treatTimePrepare(data[permutation, ])
  timing <- attr(prepared, "ln1TreatTime")
  expect_equal(prepared$symptom, data$symptom)
  expect_equal(prepared$clock, data$clock)
  expect_equal(as.character(prepared$stage), as.character(data$stage))
  expect_identical(rownames(prepared), as.character(seq_len(nrow(data))))
  expect_equal(prepared[[timing$occasion]], seq_len(nrow(data)))
  expect_setequal(names(timing), c("occasion", "step"))
  expect_equal(timing$step, 7)
})

test_that("Treatment AR1 estimates follow time rather than input row order", {
  data <- .treatTimeFixture()
  permutation <- c(seq(2L, 120L, 2L), seq(1L, 119L, 2L))
  sorted <- .treatTimeFit(.treatTimePrepare(data))
  shuffled <- .treatTimeFit(.treatTimePrepare(data[permutation, ]))
  reference <- .treatTimeReference(data)
  for (actual in list(sorted, shuffled)) {
    expect_equal(stats::coef(actual), stats::coef(reference), tolerance = 1e-7)
    expect_equal(stats::vcov(actual), stats::vcov(reference), tolerance = 1e-7)
    expect_equal(.treatTimePhi(actual), .treatTimePhi(reference), tolerance = 1e-7)
    expect_equal(as.numeric(stats::fitted(actual)),
                 as.numeric(stats::fitted(reference)), tolerance = 1e-7)
  }
})

test_that("blank outcomes retain their elapsed intervals and fitted-row alignment", {
  data <- .treatTimeFixture()
  missing <- c(1L, 8L, 9L, 40L, 65L, 120L)
  data$symptom[missing] <- NA_real_
  prepared <- .treatTimePrepare(data[c(120:61, 60:1), ])
  actual <- .treatTimeFit(prepared)
  reference <- .treatTimeReference(data)
  observed <- which(!is.na(data$symptom))
  covarianceClock <- as.numeric(unlist(nlme::getCovariate(actual$modelStruct$corStruct)))
  expect_equal(covarianceClock, observed)
  expect_equal(stats::nobs(actual), length(observed))
  expect_equal(stats::coef(actual), stats::coef(reference), tolerance = 1e-7)
  expect_equal(stats::vcov(actual), stats::vcov(reference), tolerance = 1e-7)
  expect_equal(.treatTimePhi(actual), .treatTimePhi(reference), tolerance = 1e-7)
  fitted <- as.numeric(stats::fitted(actual))
  expect_length(fitted, nrow(data))
  expect_equal(which(is.na(fitted)), missing)
  expect_equal(fitted, as.numeric(stats::fitted(reference)), tolerance = 1e-7)

  correlation <- nlme::corMatrix(actual$modelStruct$corStruct)
  phi <- .treatTimePhi(actual)
  # Occasions 39 and 41 are separated by the blank outcome at occasion 40.
  expect_equal(correlation[match(39L, observed), match(41L, observed)], phi^2,
               tolerance = 1e-12)
  # Two consecutive blanks at 8 and 9 leave three elapsed intervals.
  expect_equal(correlation[match(7L, observed), match(10L, observed)], phi^3,
               tolerance = 1e-12)
  expect_equal(correlation[match(41L, observed), match(42L, observed)], phi,
               tolerance = 1e-12)
})

test_that("changing clock units preserves AR1 and fitted values and rescales slopes", {
  data <- .treatTimeFixture()
  original <- .treatTimeFit(.treatTimePrepare(data))
  shifted <- data
  shifted$clock <- 100 + 7 * shifted$clock
  transformed <- .treatTimeFit(.treatTimePrepare(shifted))
  expect_equal(.treatTimePhi(transformed), .treatTimePhi(original), tolerance = 1e-6)
  expect_equal(as.numeric(stats::fitted(transformed)),
               as.numeric(stats::fitted(original)), tolerance = 1e-6)
  slope <- grepl("^time($|:)", names(stats::coef(original)))
  expect_equal(stats::coef(transformed)[slope], stats::coef(original)[slope] / 7,
               tolerance = 1e-6)
  expect_equal(sqrt(diag(stats::vcov(transformed)))[slope],
               sqrt(diag(stats::vcov(original)))[slope] / 7, tolerance = 1e-6)
})

test_that("simulated phase-local regression time has continuous AR1 chronology", {
  options <- .treatTimeOptions()
  options$inputType <- "simulateData"
  options$seed <- 447L
  options$simTimeEffectAutocorrelation <- .6
  options$simPhaseEffects <- list(
    list(simPhaseName = "baseline", simPhaseEffectSimple = 0,
         simPhaseEffectInteraction = 0, simPhaseEffectN = 40L),
    list(simPhaseName = "treatment", simPhaseEffectSimple = 2,
         simPhaseEffectInteraction = -.02, simPhaseEffectN = 40L),
    list(simPhaseName = "followup", simPhaseEffectSimple = 1,
         simPhaseEffectInteraction = .01, simPhaseEffectN = 40L))
  data <- .treatTimeFunction(".ln1TreatSimulateData")(options)
  prepared <- .treatTimePrepare(data[120:1, ], options)
  timing <- attr(prepared, "ln1TreatTime")
  expect_equal(prepared$time, rep(seq_len(40L), 3L))
  expect_equal(prepared$t, seq_len(120L))
  expect_equal(prepared[[timing$occasion]], seq_len(120L))
  actual <- .treatTimeFit(prepared, options)
  referenceData <- data
  referenceData$phase <- factor(referenceData$phase, levels = unique(referenceData$phase))
  reference <- nlme::gls(y ~ time * phase, data = referenceData, method = "REML",
                         correlation = nlme::corAR1(form = ~ t),
                         na.action = stats::na.exclude)
  expect_equal(stats::coef(actual), stats::coef(reference), tolerance = 1e-7)
  expect_equal(stats::vcov(actual), stats::vcov(reference), tolerance = 1e-7)
  expect_equal(.treatTimePhi(actual), .treatTimePhi(reference), tolerance = 1e-7)
  correlation <- nlme::corMatrix(actual$modelStruct$corStruct)
  expect_equal(correlation[40L, 41L], .treatTimePhi(actual), tolerance = 1e-12)
  expect_equal(correlation[80L, 81L], .treatTimePhi(actual), tolerance = 1e-12)
})

test_that("decimal time grids are accepted but ambiguous and incomplete grids fail", {
  data <- .treatTimeFixture()
  decimal <- data
  decimal$clock <- .1 + .1 * (decimal$clock - 1L)
  prepared <- .treatTimePrepare(decimal)
  expect_equal(attr(prepared, "ln1TreatTime")$step, .1, tolerance = 1e-12)
  expect_equal(prepared$clock, decimal$clock)
  for (badTime in c(data$clock[1], NA_real_, Inf, NaN, data$clock[2] + .25)) {
    invalid <- data
    invalid$clock[2] <- badTime
    expect_error(.treatTimePrepare(invalid), "time|clock|interval|spac|finite|unique",
                 ignore.case = TRUE)
  }
  # Omitted occasions require explicit rows with blank outcomes.
  expect_error(.treatTimePrepare(data[-40L, ]), "time|clock|interval|spac",
               ignore.case = TRUE)
  invalid <- data
  invalid$clock <- rep(seq_len(40L), 3L)
  expect_error(.treatTimePrepare(invalid), "time|clock|unique|duplicat", ignore.case = TRUE)
  invalid$clock <- as.character(data$clock)
  expect_error(.treatTimePrepare(invalid), "time|clock|numeric", ignore.case = TRUE)
})

test_that("Treatment rejects invalid columns, phase labels and insufficient observations", {
  data <- .treatTimeFixture()
  options <- .treatTimeOptions()
  for (column in c("symptom", "clock", "stage")) {
    invalid <- data
    invalid[[column]] <- NULL
    expect_error(.treatTimePrepare(invalid, options), "column|variable|select|missing",
                 ignore.case = TRUE)
  }
  options$phase <- options$time
  expect_error(.treatTimePrepare(data, options), "different|distinct|same|unique",
               ignore.case = TRUE)
  options <- .treatTimeOptions()
  for (badPhase in c(NA_character_, "")) {
    invalid <- data
    invalid$stage <- as.character(invalid$stage)
    invalid$stage[20L] <- badPhase
    expect_error(.treatTimePrepare(invalid), "phase|label|missing|empty", ignore.case = TRUE)
  }
  for (badOutcome in c(Inf, -Inf)) {
    invalid <- data
    invalid$symptom[20L] <- badOutcome
    expect_error(.treatTimePrepare(invalid), "outcome|dependent|finite", ignore.case = TRUE)
  }
  invalid <- data
  invalid$symptom <- as.character(invalid$symptom)
  expect_error(.treatTimePrepare(invalid), "outcome|dependent|numeric", ignore.case = TRUE)
  invalid <- data
  invalid$stage <- "baseline"
  expect_error(.treatTimePrepare(invalid), "phase|two|2", ignore.case = TRUE)
  invalid <- data
  invalid$symptom[41:79] <- NA_real_
  expect_error(.treatTimePrepare(invalid), "phase|observ|two|2", ignore.case = TRUE)
  invalid$symptom[80L] <- NA_real_
  expect_error(.treatTimePrepare(invalid), "phase|observ|two|2", ignore.case = TRUE)
  invalid <- data
  invalid$symptom[-c(1L, 2L, 41L, 42L, 81L, 82L)] <- NA_real_
  expect_error(.treatTimePrepare(invalid), "observ|residual|enough|phase", ignore.case = TRUE)
})

test_that("internal chronology columns never overwrite selected data", {
  data <- .treatTimeFixture()
  first <- .treatTimePrepare(data)
  timing <- attr(first, "ln1TreatTime")
  options <- .treatTimeOptions()
  renamed <- data
  names(renamed) <- c(timing$occasion, "series", "g")
  options$dependent <- timing$occasion
  options$time <- "series"
  options$phase <- "g"
  prepared <- .treatTimePrepare(renamed, options)
  newTiming <- attr(prepared, "ln1TreatTime")
  expect_false(newTiming$occasion %in% names(renamed))
  expect_equal(prepared[[options$dependent]], data$symptom)
  expect_equal(prepared[[options$time]], data$clock)
  expect_equal(as.character(prepared[[options$phase]]), as.character(data$stage))
  fit <- .treatTimeFit(prepared, options)
  reference <- .treatTimeReference(data)
  expect_equal(unname(stats::coef(fit)), unname(stats::coef(reference)), tolerance = 1e-7)
  expect_equal(.treatTimePhi(fit), .treatTimePhi(reference), tolerance = 1e-7)
})

test_that("sorting preserves assigned phase level order and contrasts", {
  data <- .treatTimeFixture()
  data$stage <- factor(data$stage, levels = c("treatment", "followup", "baseline"))
  stats::contrasts(data$stage) <- stats::contr.sum(3L)
  prepared <- .treatTimePrepare(data[120:1, ])
  expect_identical(levels(prepared$stage), levels(data$stage))
  expect_equal(stats::contrasts(prepared$stage), stats::contrasts(data$stage))
  actual <- .treatTimeFit(prepared)
  reference <- .treatTimeReference(data)
  expect_equal(stats::coef(actual), stats::coef(reference), tolerance = 1e-7)
  expect_equal(stats::vcov(actual), stats::vcov(reference), tolerance = 1e-7)
})

test_that("Treatment integration reports identical results after input rows are reordered", {
  data <- .treatTimeFixture()
  options <- .treatTimeOptions()
  original <- jaspTools::runAnalysis("Treatment", data, options, view = FALSE)
  shuffled <- jaspTools::runAnalysis("Treatment", data[120:1, ], options, view = FALSE)
  expect_identical(original$status, "complete")
  expect_identical(shuffled$status, "complete")
  originalRows <- .treatTimeRows(original$results$coefTable)
  shuffledRows <- .treatTimeRows(shuffled$results$coefTable)
  expect_equal(shuffledRows, originalRows, tolerance = 1e-7)
  reference <- .treatTimeReference(data)
  expect_equal(originalRows$coef, unname(stats::coef(reference)), tolerance = 1e-7)
  referenceSE <- unname(sqrt(diag(stats::vcov(reference))))
  expect_equal(originalRows$SE, referenceSE, tolerance = 1e-7)
  expect_equal(.treatTimeRows(original$results$autoCorTable)$coef,
               .treatTimePhi(reference), tolerance = 1e-7)
})

test_that("selected column names with spaces are retained in Treatment output", {
  data <- .treatTimeFixture()
  renamed <- data
  names(renamed) <- c("Symptom score", "Measurement clock", "Treatment stage")
  options <- .treatTimeOptions()
  options$dependent <- names(renamed)[1L]
  options$time <- names(renamed)[2L]
  options$phase <- names(renamed)[3L]
  fit <- .treatTimeFit(.treatTimePrepare(renamed, options), options)
  reference <- .treatTimeReference(data)
  expect_equal(stats::coef(fit), stats::coef(reference), tolerance = 1e-7)
  expect_equal(stats::vcov(fit), stats::vcov(reference), tolerance = 1e-7)
  result <- jaspTools::runAnalysis("Treatment", renamed, options, view = FALSE)
  expect_identical(result$status, "complete")
  rows <- .treatTimeRows(result$results$coefTable)
  expect_equal(rows$coef, unname(stats::coef(reference)), tolerance = 1e-7)
  expect_true(any(grepl("Measurement clock", rows$name, fixed = TRUE)))
  expect_true(any(grepl("Treatment stage", rows$name, fixed = TRUE)))
})

test_that("a literal dot column name cannot expand Treatment's regression design", {
  data <- .treatTimeFixture()
  reference <- .treatTimeReference(data)
  for (column in c("dependent", "time", "phase")) {
    options <- .treatTimeOptions()
    renamed <- data
    names(renamed)[names(renamed) == options[[column]]] <- "."
    options[[column]] <- "."
    prepared <- .treatTimePrepare(renamed, options)
    fit <- .treatTimeFit(prepared, options)
    expect_equal(stats::coef(fit), stats::coef(reference), tolerance = 1e-7)
    result <- jaspTools::runAnalysis("Treatment", renamed, options, view = FALSE)
    expect_identical(result$status, "complete")
    rows <- .treatTimeRows(result$results$coefTable)
    expect_equal(nrow(rows), length(stats::coef(reference)))
    expect_equal(rows$coef, unname(stats::coef(reference)), tolerance = 1e-7)
  }
})

test_that("Treatment integration explains invalid timing instead of estimating a model", {
  data <- .treatTimeFixture()
  data$clock[41L] <- data$clock[40L]
  result <- jaspTools::runAnalysis("Treatment", data, .treatTimeOptions(), view = FALSE)
  expect_identical(result$status, "validationError")
  expect_true(result$results$error)
  expect_match(result$results$errorMessage, "[Tt]ime.*unique")
  expect_match(result$results$errorMessage, "continuous time")
  expect_null(result$results$coefTable)
  expect_null(result$results$autoCorTable)
})

# treatment-validation ----
.treatValidFunction <- function(name) getFromNamespace(name, "jaspLearnN1")

.treatValidOptions <- function() {
  options <- jaspTools::analysisOptions("Treatment")
  options$enableIntroText <- FALSE
  options$comparisonPhase <- options$referencePhase <- ""
  options$inputType <- "simulateData"
  options$simTimeEffectAutocorrelation <- .3
  options$simDependentMean <- 10
  options$simDependentSd <- .4
  options$simTimeEffect <- -.2
  options$simPhaseEffects <- list(
    list(value = "1", simPhaseName = "Zulu baseline", simPhaseEffectSimple = 0, simPhaseEffectInteraction = 0, simPhaseEffectN = 20),
    list(value = "2", simPhaseName = "Active treatment", simPhaseEffectSimple = 2, simPhaseEffectInteraction = -.1, simPhaseEffectN = 25))
  options$plotData <- options$plotAnalysis <- TRUE
  options$coefficientsTable <- options$autocorrelationTable <- TRUE
  options$phaseComparisons <- options$phaseSummary <- TRUE
  options
}

test_that("phase coding follows chronology only when no explicit factor coding exists", {
  options <- .treatValidOptions()
  simulate <- .treatValidFunction(".ln1TreatSimulateData")
  prepare <- .treatValidFunction(".ln1TreatPrepareData")
  fit <- .treatValidFunction(".ln1TreatEstimateModelHelper")
  data <- simulate(options)
  prepared <- prepare(data[45:1, ], options)
  expect_identical(levels(prepared$phase), c("Zulu baseline", "Active treatment"))
  expect_equal(rownames(fit(prepared, options)$contrasts$phase)[
    rowSums(fit(prepared, options)$contrasts$phase) == 0], "Zulu baseline")

  loaded <- options
  loaded$inputType <- "loadData"
  loaded$dependent <- "y"; loaded$time <- "t"; loaded$phase <- "phase"
  characterData <- prepare(data[45:1, ], loaded)
  expect_identical(levels(characterData$phase), c("Zulu baseline", "Active treatment"))
  data$phase <- factor(data$phase, levels = c("Active treatment", "Zulu baseline"))
  contrasts(data$phase) <- stats::contr.sum(2)
  explicit <- prepare(data[45:1, ], loaded)
  expect_identical(levels(explicit$phase), levels(data$phase))
  expect_identical(contrasts(explicit$phase), contrasts(data$phase))
})

test_that("simulation retains its seeded phase-local meaning and saved phase names", {
  options <- .treatValidOptions()
  simulate <- .treatValidFunction(".ln1TreatSimulateData")
  set.seed(options$seed)
  noise <- as.numeric(stats::arima.sim(list(ar = .3), n = 45, sd = .4))
  time <- c(seq_len(20), seq_len(25))
  expected <- 10 - .2 * time + rep(c(0, 2), c(20, 25)) +
    time * rep(c(0, -.1), c(20, 25)) + noise
  expect_equal(as.numeric(simulate(options)$y), expected, tolerance = 0)
  options$simPhaseEffects[[1]]$simPhaseName <- "Pre-treament"
  options$referencePhase <- "Pre-treament"
  options$comparisonPhase <- "Active treatment"
  result <- jaspTools::runAnalysis("Treatment", NULL, options, view = FALSE)
  expect_identical(result$status, "complete")
  expect_equal(result$results$phaseComparisons$data[[1]]$referencePhase, "Pre-treament")
})

test_that("invalid simulation settings fail with actionable messages before generation", {
  simulate <- .treatValidFunction(".ln1TreatSimulateData")
  base <- .treatValidOptions()
  for (value in list(-1, 1, NA_real_, Inf, "0.5", c(.2, .3))) {
    options <- base; options$simTimeEffectAutocorrelation <- value
    expect_error(simulate(options), "autocorrelation")
  }
  for (value in list(-1, Inf, NaN, "1")) {
    options <- base; options$simDependentSd <- value
    expect_error(simulate(options), "standard deviation")
  }
  for (name in c("simDependentMean", "simTimeEffect")) {
    options <- base; options[[name]] <- Inf
    expect_error(simulate(options), "finite")
  }
  for (value in list(-1, .5, Inf, NA_real_)) {
    options <- base; options$seed <- value
    expect_error(simulate(options), "seed")
  }
  for (value in list(0, 1, 2.5, NA_real_, Inf)) {
    options <- base; options$simPhaseEffects[[1]]$simPhaseEffectN <- value
    expect_error(simulate(options), "time points")
  }
  for (name in c("simPhaseEffectSimple", "simPhaseEffectInteraction")) {
    options <- base; options$simPhaseEffects[[1]][[name]] <- Inf
    expect_error(simulate(options), "finite")
  }
  options <- base; options$simPhaseEffects <- options$simPhaseEffects[1]
  expect_error(simulate(options), "at least two")
  options <- base; options$simPhaseEffects[[2]]$simPhaseName <- options$simPhaseEffects[[1]]$simPhaseName
  expect_error(simulate(options), "distinct name")
  options <- base; options$simPhaseEffects[[1]]$simPhaseName <- " "
  expect_error(simulate(options), "nonblank")
  options <- base; options$simPhaseEffects[[1]] <- 1
  expect_error(simulate(options), "Complete the settings")
  options <- base; options$simTimeEffectAutocorrelation <- 1
  expect_error(jaspTools::runAnalysis("Treatment", NULL, options, view = FALSE),
               "simTimeEffectAutocorrelation: The value must be &gt; -1 and &lt; 1", fixed = TRUE)
})

test_that("simulation size is limited across phases before generating observations", {
  options <- .treatValidOptions()
  simulate <- .treatValidFunction(".ln1TreatSimulateData")
  options$simDependentSd <- 0
  options$simPhaseEffects[[1L]]$simPhaseEffectN <- 400
  options$simPhaseEffects[[2L]]$simPhaseEffectN <- 600
  expect_equal(nrow(simulate(options)), 1000L)

  # Neither individual phase exceeds the cap: the combined size must be checked.
  options$simPhaseEffects[[2L]]$simPhaseEffectN <- 601
  set.seed(582)
  initialSeed <- .Random.seed
  expect_error(simulate(options), "1,000 time points across all phases", fixed = TRUE)
  expect_identical(.Random.seed, initialSeed)
  result <- jaspTools::runAnalysis("Treatment", NULL, options, view = FALSE)
  expect_identical(result$status, "validationError")
  expect_match(result$results$errorMessage, "Reduce the time points", fixed = TRUE)

  # Reject an extreme request before creating its vectors or running a model.
  options$simPhaseEffects[[1L]]$simPhaseEffectN <- 1e8
  expect_error(simulate(options), "1,000 time points across all phases", fixed = TRUE)

  # The restriction applies to simulation, not preparation of loaded observations.
  options$inputType <- "loadData"
  options$dependent <- "y"; options$time <- "t"; options$phase <- "phase"
  data <- data.frame(y = sin(seq_len(1002)), t = seq_len(1002),
                     phase = rep(c("A", "B"), each = 501))
  expect_equal(nrow(.treatValidFunction(".ln1TreatPrepareData")(data, options)), 1002L)
})

test_that("zero-noise demonstrations and real fit failures retain the data plot", {
  for (simulation in c(TRUE, FALSE)) {
    options <- .treatValidOptions()
    options$simDependentSd <- 0
    data <- NULL
    if (!simulation) {
      options$inputType <- "loadData"
      options$dependent <- "y"; options$time <- "clock"; options$phase <- "phase"
      data <- data.frame(y = rep(0, 12), clock = 1:12,
                         phase = factor(rep(c("A", "B"), each = 6)))
    }
    result <- jaspTools::runAnalysis("Treatment", data, options, view = FALSE)
    expect_identical(result$status, "complete")
    expect_identical(result$results$dataPlot$status, "complete")
    for (key in c("analysisPlot", "coefTable", "autoCorTable", "phaseComparisons", "phaseSummary")) {
      expect_identical(result$results[[key]]$status, "error")
      expect_match(result$results[[key]]$error$errorMessage,
                   if (simulation) "zero-noise|no residual variation" else "could not be estimated reliably")
    }
    plot <- result$state$figures[[result$results$dataPlot$data]]$obj
    expect_true(all(is.finite(plot$data$y)))
    if (simulation)
      expect_equal(plot$data$y, 10 - .2 * plot$data$time + rep(c(0, 2), c(20, 25)) +
        plot$data$time * rep(c(0, -.1), c(20, 25)))
  }
})

test_that("fractional confidence levels are preserved in every Treatment table heading", {
  options <- .treatValidOptions()
  options$plotData <- options$plotAnalysis <- FALSE
  for (level in c(.975, .995)) {
    options$coefficientCiLevel <- level
    result <- jaspTools::runAnalysis("Treatment", NULL, options, view = FALSE)
    expect_identical(result$status, "complete")
    for (key in c("coefTable", "autoCorTable", "phaseComparisons", "phaseSummary")) {
      fields <- result$results[[key]]$schema$fields
      intervals <- fields[vapply(fields, function(field) field$name %in% c("lower", "upper"), logical(1))]
      expect_equal(vapply(intervals, `[[`, character(1), "overTitle"), rep(paste0(100 * level, "% CI"), 2))
    }
  }
  validate <- .treatValidFunction(".ln1TreatValidateConfidenceLevel")
  for (level in list(0, 1, -.1, Inf, NA_real_, "95")) {
    options$coefficientCiLevel <- level
    expect_error(validate(options), "confidence level")
  }
})

test_that("timing output shows observed phase counts and qualifies very short series", {
  options <- .treatValidOptions()
  options$inputType <- "loadData"
  options$dependent <- "y"; options$time <- "clock"; options$phase <- "phase"
  options$plotData <- options$plotAnalysis <- FALSE
  data <- data.frame(y = c(1, 3, 2, NA, 5, 2, 6, 3, 7, 2), clock = 1:10,
                     phase = rep(c("A <one>", "B & two"), each = 5))
  result <- jaspTools::runAnalysis("Treatment", data, options, view = FALSE)
  expect_identical(result$status, "complete")
  text <- result$results$timeInfo$rawtext
  expect_match(text, "A &lt;one&gt;: 4", fixed = TRUE)
  expect_match(text, "B &amp; two: 5", fixed = TRUE)
  expect_match(text, "fewer than five", fixed = TRUE)
  expect_match(text, "larger counts do not guarantee", fixed = TRUE)
})

# treatment ----
# Tests for analysis "Does the Treatment Work?"

test_that("Simulated data input works", {
  options <- analysisOptions("Treatment")
  # jaspTools does not resolve dynamic dropdown defaults.
  options$comparisonPhase <- options$referencePhase <- ""
  options$enableIntroText <- FALSE
  options$inputType <- "simulateData"
  options$coefficientsTable <- TRUE
  options$autocorrelationTable <- TRUE
  options$plotData <- options$plotAnalysis <- TRUE
  options$simPhaseEffects <- list(list(value = "1", simPhaseName = "pre", simPhaseEffectSimple = 0, simPhaseEffectInteraction = 0,
      simPhaseEffectN = 20), list(value = "2", simPhaseName = "treat", simPhaseEffectSimple = 5,
      simPhaseEffectInteraction = 0, simPhaseEffectN = 20), list(
      value = "3", simPhaseName = "post", simPhaseEffectSimple = 5, simPhaseEffectInteraction = -0.1,
      simPhaseEffectN = 20))
  set.seed(1)
  results <- runAnalysis("Treatment", NULL, options)
  expect_identical(results$status, "complete")

  plotName <- results[["results"]][["dataPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "data-plot")

  # Both observed points and lines must retain phase colours and separate
  # groups; a fixed geom colour would silently connect phase boundaries.
  for (key in c("dataPlot", "analysisPlot")) {
    plot <- results$state$figures[[results$results[[key]]$data]]$obj
    layers <- ggplot2::ggplot_build(plot)$data[1:2]
    for (layer in layers) {
      expect_length(unique(layer$colour), 3L)
      expect_length(unique(layer$group), 3L)
      expect_equal(unname(vapply(split(layer$x, layer$group),
                                 function(x) diff(range(x)), numeric(1))), rep(19, 3L))
    }
    ordered <- lapply(layers, function(layer) layer[order(layer$x), ])
    expect_equal(ordered[[1L]]$colour, ordered[[2L]]$colour)
  }

  # The generated observations remain unchanged; independently estimate the
  # single-series GLS model using phase-local mean time and continuous AR time.
  reference <- nlme::gls(y ~ time * phase, data = testPlot$data,
                         correlation = nlme::corAR1(form = ~ t),
                         method = "REML", na.action = stats::na.exclude)
  referenceTable <- summary(reference)$tTable
  coefficientCI <- nlme::intervals(reference, level = options$coefficientCiLevel,
                                    which = "coef")$coef
  rows <- function(table) do.call(rbind, lapply(table$data, as.data.frame))
  coefficients <- rows(results$results$coefTable)
  expect_equal(coefficients$name, rownames(referenceTable))
  expect_equal(coefficients$coef, unname(referenceTable[, "Value"]), tolerance = 1e-7)
  expect_equal(coefficients$SE, unname(referenceTable[, "Std.Error"]), tolerance = 1e-7)
  expect_equal(coefficients$t, unname(referenceTable[, "t-value"]), tolerance = 1e-7)
  expect_equal(coefficients$p, unname(referenceTable[, "p-value"]), tolerance = 1e-7)
  expect_equal(coefficients$lower, unname(coefficientCI[, "lower"]), tolerance = 1e-7)
  expect_equal(coefficients$upper, unname(coefficientCI[, "upper"]), tolerance = 1e-7)

  autocorrelation <- rows(results$results$autoCorTable)
  correlationCI <- nlme::intervals(reference, level = options$coefficientCiLevel,
                                    which = "var-cov")$corStruct
  expect_equal(autocorrelation$name, "AR(1)")
  expect_equal(autocorrelation$coef,
               unname(stats::coef(reference$modelStruct$corStruct, unconstrained = FALSE)),
               tolerance = 1e-7)
  expect_equal(autocorrelation$lower, unname(correlationCI[, "lower"]), tolerance = 1e-7)
  expect_equal(autocorrelation$upper, unname(correlationCI[, "upper"]), tolerance = 1e-7)
})
