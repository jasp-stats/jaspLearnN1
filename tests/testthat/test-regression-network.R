# network-cache-scales ----
.netCacheScaleFunction <- function(name) getFromNamespace(name, "jaspLearnN1")

.netCacheScaleOptions <- function(path) {
  options <- jaspTools::analysisOptions("Network")
  options$enableIntroText <- FALSE
  options$networkSavePath <- path
  options$networkExportRequest <- FALSE
  options$networkExportSession <- "native-cache-scale-test"
  options$networkSeverityMaximum <- 1
  options$networkConnectionMaximum <- 1
  options$networkConnectionCounts <- FALSE
  options$problems <- list(
    list(value = "1", problemName = "A", problemSeverity = .8, problemSeverityRated = TRUE),
    list(value = "2", problemName = "B", problemSeverity = 0, problemSeverityRated = FALSE),
    list(value = "3", problemName = "C", problemSeverity = 0, problemSeverityRated = TRUE))
  options$connectionList <- list(list(name = "Assessment", allConnections = FALSE,
    allConnectionStrengths = list(), centrality = TRUE, plotNetwork = FALSE,
    edgeWeightTable = TRUE, connections = list(
      list(value = "1", connectionFrom = "A", connectionTo = "B", connectionStrength = -.7),
      list(value = "2", connectionFrom = "B", connectionTo = "C", connectionStrength = 0))))
  options
}

.netCacheScaleRun <- function(options, afterSave) {
  save <- .netCacheScaleFunction(".ln1NetSaveNetwork")
  write <- .netCacheScaleFunction(".ln1NetWriteCsv")
  recorded <- new.env(parent = emptyenv())
  recorded$writes <- 0L
  result <- testthat::with_mocked_bindings({
    jaspTools::runAnalysis("Network", NULL, options, view = FALSE)
  }, .ln1NetSaveNetwork = function(jaspResults, options) {
    # Construct and reuse the actual native journal within the initialized run.
    save(jaspResults, options)
    recorded$initialWrites <- recorded$writes
    options$networkExportRequest <- TRUE
    save(jaspResults, options)
    recorded$first <- jaspResults[["networkSavePath"]]$object
    afterSave(jaspResults, options, save, recorded)
  }, .ln1NetWriteCsv = function(data, path) {
    recorded$writes <- recorded$writes + 1L
    write(data, path)
  }, .package = "jaspLearnN1")
  list(result = result, recorded = as.list(recorded))
}

test_that("display scale edits stay pending until an explicit CSV export updates metadata", {
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  output <- .netCacheScaleRun(.netCacheScaleOptions(path),
    function(jaspResults, options, save, recorded) {
      original <- readLines(path)
      options$networkSeverityMaximum <- 100
      options$networkConnectionMaximum <- 10
      save(jaspResults, options)
      recorded$edited <- jaspResults[["networkSavePath"]]$object
      recorded$editedText <- jaspResults[["networkExport"]]$text
      recorded$editedWrites <- recorded$writes
      recorded$editedFileUnchanged <- identical(readLines(path), original)
      save(jaspResults, options)
      recorded$repeatWrites <- recorded$writes

      # The opposite token transition is also an explicit button click.
      options$networkExportRequest <- FALSE
      save(jaspResults, options)
      recorded$clicked <- jaspResults[["networkSavePath"]]$object
      recorded$csv <- utils::read.csv(path, colClasses = "character",
                                      na.strings = character(), stringsAsFactors = FALSE)
    })
  expect_identical(output$result$status, "complete")
  observed <- output$recorded
  expect_identical(observed$initialWrites, 0L)
  expect_identical(observed$first$status, "success")
  expect_identical(observed$edited$status, "pending")
  expect_null(observed$edited$lastAttempt)
  expect_match(observed$editedText, "Changes have not been exported.", fixed = TRUE)
  expect_false(grepl("Exported Assessment", observed$editedText, fixed = TRUE))
  expect_identical(observed$editedWrites, 1L)
  expect_identical(observed$repeatWrites, 1L)
  expect_true(observed$editedFileUnchanged)
  expect_identical(observed$writes, 2L)
  expect_identical(observed$clicked$status, "success")
  csv <- observed$csv
  expect_equal(unique(csv$schemaVersion), "2")
  expect_equal(unique(csv$severityMaximum), "100")
  expect_equal(unique(csv$connectionMaximum), "10")
  expect_equal(csv$severity[csv$type == "node"], c("0.8", "", "0"))
  expect_equal(csv$severityRated[csv$type == "node"], c("true", "false", "true"))
  expect_equal(as.numeric(csv$weight[csv$type == "edge"]), c(-.7, 0))
})

test_that("optional connection count edits never dirty or rewrite an unchanged CSV export", {
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  output <- .netCacheScaleRun(.netCacheScaleOptions(path),
    function(jaspResults, options, save, recorded) {
      original <- readLines(path)
      originalRequest <- jaspResults[["networkSavePath"]]$object$request
      for (enabled in c(TRUE, FALSE, TRUE)) {
        options$networkConnectionCounts <- enabled
        save(jaspResults, options)
        current <- jaspResults[["networkSavePath"]]$object
        expect_identical(current$status, "success")
        expect_identical(current$request, originalRequest)
        expect_identical(recorded$writes, 1L)
        expect_identical(readLines(path), original)
      }
      recorded$final <- jaspResults[["networkSavePath"]]$object
    })
  expect_identical(output$result$status, "complete")
  expect_identical(output$recorded$initialWrites, 0L)
  expect_identical(output$recorded$writes, 1L)
  expect_identical(output$recorded$final$status, "success")
})

test_that("native dependency invalidation refreshes Network outputs without replaying exports", {
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  writeLines("existing export", path)
  options <- .netCacheScaleOptions(path)
  options$connectionList[[1L]]$plotNetwork <- TRUE
  run <- .netCacheScaleFunction("Network")
  save <- .netCacheScaleFunction(".ln1NetSaveNetwork")
  plot <- .netCacheScaleFunction(".ln1NetCreateNetworkPlotFill")
  summary <- .netCacheScaleFunction(".ln1NetCentralitySingle")
  write <- .netCacheScaleFunction(".ln1NetWriteCsv")
  load <- getFromNamespace("loadJaspResults", "jaspBase")
  native <- NULL
  recorded <- new.env(parent = emptyenv())
  recorded$entered <- FALSE
  recorded$plots <- recorded$summaries <- recorded$writes <- 0L
  # Capture the context-created native object without reading R6 private slots.
  # changeOptions is the exposed C++ method documented specifically for tests;
  # it performs real dependency invalidation. This is not a Desktop UI test.
  testthat::local_mocked_bindings(loadJaspResults = function(name) {
    native <<- load(name)
    native
  }, .package = "jaspBase")
  result <- testthat::with_mocked_bindings({
    jaspTools::runAnalysis("Network", NULL, options, view = FALSE)
  }, .ln1NetCreateNetworkPlotFill = function(...) {
    recorded$plots <- recorded$plots + 1L
    plot(...)
  }, .ln1NetCentralitySingle = function(...) {
    recorded$summaries <- recorded$summaries + 1L
    summary(...)
  }, .ln1NetWriteCsv = function(data, path) {
    recorded$writes <- recorded$writes + 1L
    write(data, path)
  }, .ln1NetSaveNetwork = function(jaspResults, options) {
    save(jaspResults, options)
    if (recorded$entered) return(invisible(NULL))
    recorded$entered <- TRUE
    change <- function(options) {
      native$changeOptions(nativeOptionsJson(options))
    }
    run(jaspResults, NULL, options)
    recorded$reused <- c(recorded$plots, recorded$summaries)

    options$colorPalette <- "viridis"
    change(options)
    recorded$appearanceRetainsData <- !is.null(jaspResults[["nodeAttributesState"]]) &&
      !is.null(jaspResults[["edgelistContainer"]]) && !is.null(jaspResults[["centralityContainer"]])
    recorded$appearanceClearsPlot <- is.null(jaspResults[["networkPlotContainer"]][["Assessment"]])
    run(jaspResults, NULL, options)
    recorded$appearanceCounts <- c(recorded$plots, recorded$summaries)

    options$connectionList[[1L]]$connections[[1L]]$connectionStrength <- -.25
    change(options)
    recorded$ratingClears <- vapply(c("edgelistContainer", "centralityContainer", "networkPlotContainer"),
      function(key) is.null(jaspResults[[key]]), logical(1))
    run(jaspResults, NULL, options)
    recorded$weight <- jaspResults[["edgelistContainer"]][["Assessment"]]$object$weight

    options$problems[[1L]]$problemSeverity <- .4
    change(options)
    recorded$severityClearsNode <- is.null(jaspResults[["nodeAttributesState"]])
    run(jaspResults, NULL, options)
    recorded$severity <- jaspResults[["nodeAttributesState"]]$object$strength

    options$networkSeverityMaximum <- 100
    options$networkConnectionMaximum <- 10
    change(options)
    run(jaspResults, NULL, options)
    options$networkConnectionCounts <- TRUE
    change(options)
    run(jaspResults, NULL, options)
    recorded$beforeClick <- recorded$writes
    recorded$preserved <- identical(readLines(path), "existing export")
    recorded$beforeClickCounts <- c(recorded$plots, recorded$summaries)

    options$networkExportRequest <- TRUE
    change(options)
    run(jaspResults, NULL, options)
    recorded$afterClickCounts <- c(recorded$plots, recorded$summaries)
  }, .package = "jaspLearnN1")
  expect_identical(result$status, "complete")
  expect_identical(recorded$reused, c(1L, 1L))
  expect_true(recorded$appearanceRetainsData)
  expect_true(recorded$appearanceClearsPlot)
  expect_identical(recorded$appearanceCounts, c(2L, 1L))
  expect_true(all(recorded$ratingClears))
  expect_equal(recorded$weight, c(-.25, 0))
  expect_true(recorded$severityClearsNode)
  expect_equal(recorded$severity, c(.4, NA, 0))
  expect_identical(recorded$beforeClick, 0L)
  expect_true(recorded$preserved)
  expect_identical(recorded$writes, 1L)
  expect_identical(recorded$afterClickCounts, recorded$beforeClickCounts)
  table <- result$results$centralityTableContainer$collection$centralityTableContainer_Assessment
  rows <- do.call(rbind, lapply(table$data, as.data.frame))
  expect_equal(as.numeric(rows$severity[c(1, 3)]), c(40, 0))
  expect_equal(as.numeric(rows$strengthOut), c(2.5, 0, 0))
  expect_equal(as.numeric(rows$countOut), c(1, 0, 0))
})

# network-counts ----
.netCountsFunction <- function() getFromNamespace(".ln1NetConnectionCounts", "jaspLearnN1")

.netCountsNodes <- function() {
  data.frame(name = c("A", "B", "C", "D"), strength = c(.8, 0, NA_real_, 1))
}

.netCountsEdges <- function() {
  data.frame(from = c("A", "A", "B", "C"), to = c("B", "C", "C", "B"),
             weight = c(.6, -.6, -.4, -.6), stringsAsFactors = FALSE)
}

test_that("connection counts distinguish breadth from signed cancellation and weight magnitude", {
  nodes <- .netCountsNodes()
  edges <- .netCountsEdges()
  expected <- data.frame(name = nodes$name, countIn = c(0L, 2L, 2L, 0L),
                         countOut = c(2L, 1L, 1L, 0L))
  original <- edges
  actual <- .netCountsFunction()(edges, nodes)
  expect_identical(actual, expected)
  expect_identical(edges, original)
  edges$weight <- c(.Machine$double.eps, -.Machine$double.eps, -1, 1)
  expect_identical(.netCountsFunction()(edges, nodes), expected)
  nodes$strength <- c(0, .7, 1, NA_real_)
  expect_identical(.netCountsFunction()(edges, nodes), expected)
})

test_that("zero and empty networks retain all problems with zero counts", {
  nodes <- .netCountsNodes()
  edges <- .netCountsEdges()
  expected <- data.frame(name = nodes$name, countIn = integer(4L), countOut = integer(4L))
  expect_identical(.netCountsFunction()(NULL, nodes), expected)
  expect_identical(.netCountsFunction()(edges[FALSE, ], nodes), expected)
  edges$weight <- c(0, -0, 0, -0)
  expect_identical(.netCountsFunction()(edges, nodes), expected)
  expect_identical(.netCountsFunction()(edges, nodes[FALSE, ]),
                    data.frame(name = character(), countIn = integer(), countOut = integer()))
})

test_that("counts use unique valid directed pairs and preserve selected node order", {
  nodes <- .netCountsNodes()[c(4, 2, 1, 3), ]
  edges <- .netCountsEdges()
  duplicate <- edges[c(1, 2, 2), ]
  duplicate$weight <- c(-.5, .3, 0)
  invalid <- data.frame(from = c("A", "unknown", "A", "A", "A", "A", NA, "A"),
                        to = c("A", "D", "D", "D", "D", "D", "D", NA),
                        weight = c(.5, .5, Inf, NA, 2, -2, .5, .5))
  expected <- data.frame(name = nodes$name, countIn = c(0L, 2L, 0L, 2L),
                         countOut = c(0L, 1L, 2L, 1L))
  expect_identical(.netCountsFunction()(rbind(edges, duplicate, invalid), nodes), expected)
  expect_identical(.netCountsFunction()(edges[nrow(edges):1, ], nodes), expected)
  edges$weight <- as.character(edges$weight)
  expect_equal(.netCountsFunction()(edges, nodes)$countOut, integer(4L))
})

test_that("all-mode zero cells and manual omissions give the same nonzero connection counts", {
  nodes <- .netCountsNodes()
  manual <- .netCountsEdges()
  allMode <- expand.grid(from = nodes$name, to = nodes$name, stringsAsFactors = FALSE)
  allMode <- allMode[allMode$from != allMode$to, ]
  allMode$weight <- 0
  for (i in seq_len(nrow(manual))) {
    match <- allMode$from == manual$from[i] & allMode$to == manual$to[i]
    allMode$weight[match] <- manual$weight[i]
  }
  expect_identical(.netCountsFunction()(allMode, nodes), .netCountsFunction()(manual, nodes))
  # Direction is independent: A -> B and B -> A each count once.
  pair <- data.frame(from = c("A", "B"), to = c("B", "A"), weight = c(.5, -.5))
  expect_identical(.netCountsFunction()(pair, nodes),
                    data.frame(name = nodes$name, countIn = c(1L, 1L, 0L, 0L),
                               countOut = c(1L, 1L, 0L, 0L)))
})

test_that("native optional counts stay unscaled while connection sums use display units", {
  nodes <- .netCountsNodes()
  edges <- rbind(.netCountsEdges(), data.frame(from = "D", to = "A", weight = 0))
  for (enabled in c(FALSE, TRUE)) {
    for (maximum in c(1, 100)) {
      options <- jaspTools::analysisOptions("Network")
      options$enableIntroText <- FALSE
      options$networkSavePath <- ""
      options$networkExportSession <- "native-network-counts"
      options$networkSeverityMaximum <- maximum
      options$networkConnectionMaximum <- maximum
      options$networkConnectionCounts <- enabled
      options$problems <- lapply(seq_len(nrow(nodes)), function(i)
        list(value = as.character(i), problemName = nodes$name[i],
             problemSeverity = if (is.na(nodes$strength[i])) 0 else nodes$strength[i],
             problemSeverityRated = !is.na(nodes$strength[i])))
      connections <- lapply(seq_len(nrow(edges)), function(i)
        list(value = as.character(i), connectionFrom = edges$from[i], connectionTo = edges$to[i],
             connectionStrength = edges$weight[i]))
      options$connectionList <- list(list(name = "Baseline", connections = connections,
        allConnections = FALSE, allConnectionStrengths = list(),
        centrality = TRUE, plotNetwork = FALSE, edgeWeightTable = FALSE))
      result <- jaspTools::runAnalysis("Network", NULL, options, view = FALSE)
      expect_identical(result$status, "complete")
      table <- result$results$centralityTableContainer$collection[["centralityTableContainer_Baseline"]]
      expect_identical(table$status, "complete")
      rows <- do.call(rbind, lapply(table$data, as.data.frame))
      expect_equal(rows$name, nodes$name)
      expect_equal(rows$degreeOut, c(0, -.4, -.6, 0) * maximum)
      fields <- vapply(table$schema$fields, `[[`, character(1), "name")
      expect_identical(all(c("countOut", "countIn") %in% fields), enabled)
      if (enabled) {
        expect_equal(rows$countOut, c(2L, 1L, 1L, 0L))
        expect_equal(rows$countIn, c(0L, 2L, 2L, 0L))
      }
    }
  }
})

# network-export-validation ----
.netBlockedFunction <- function(name) getFromNamespace(name, "jaspLearnN1")

.netBlockedOptions <- function(path) {
  options <- jaspTools::analysisOptions("Network")
  options$enableIntroText <- FALSE
  options$networkSavePath <- path
  options$networkExportRequest <- FALSE
  options$networkExportSession <- "native-blocked-export"
  options$networkSeverityMaximum <- 1
  options$networkConnectionMaximum <- 1
  options$problems <- list(
    list(value = "1", problemName = "A", problemSeverity = .8, problemSeverityRated = TRUE),
    list(value = "2", problemName = "B", problemSeverity = .2, problemSeverityRated = TRUE))
  options$connectionList <- list(list(name = "Assessment", allConnections = FALSE,
    allConnectionStrengths = list(), centrality = TRUE, plotNetwork = FALSE,
    edgeWeightTable = TRUE, connections = list(
      list(value = "1", connectionFrom = "A", connectionTo = "B", connectionStrength = -.7))))
  options
}

.netBlockedRun <- function(options, scenario, failure = "validation") {
  run <- .netBlockedFunction("Network")
  save <- .netBlockedFunction(".ln1NetSaveNetwork")
  write <- .netBlockedFunction(".ln1NetWriteCsv")
  plots <- .netBlockedFunction(".ln1NetCreateNetworkPlots")
  observed <- new.env(parent = emptyenv())
  observed$entered <- FALSE
  observed$writes <- 0L
  result <- testthat::with_mocked_bindings({
    jaspTools::runAnalysis("Network", NULL, options, view = FALSE)
  }, .ln1NetSaveNetwork = function(jaspResults, options) {
    if (observed$entered)
      return(save(jaspResults, options))
    observed$entered <- TRUE
    save(jaspResults, options)
    if (scenario$previous %in% c("saved", "reopened")) {
      options$networkExportRequest <- TRUE
      save(jaspResults, options)
    }
    if (scenario$previous == "missing") {
      jaspResults[["networkSavePath"]] <- NULL
    } else if (scenario$previous == "legacy") {
      jaspResults[["networkSavePath"]] <- jaspBase::createJaspState(object = list(saved = TRUE))
    } else if (scenario$previous == "reopened") {
      old <- jaspResults[["networkSavePath"]]$object
      old$session <- "previous-form-session"
      jaspResults[["networkSavePath"]] <- jaspBase::createJaspState(object = old)
    }
    observed$beforeWrites <- observed$writes
    observed$beforeLines <- readLines(options$networkSavePath)

    invalid <- options
    invalid$networkExportRequest <- scenario$token
    if (failure == "output") {
      invalid$blockedOutputProbe <- TRUE
    } else if (scenario$invalid == "scale") {
      invalid$networkSeverityMaximum <- 0
    } else if (scenario$invalid == "severity") {
      invalid$problems[[1L]]$problemSeverity <- 2
    } else {
      invalid$problems[[2L]]$problemName <- "A"
    }
    # Invoke the actual analysis entry point on the same native object. The
    # error handler must consume the event before validation/output errors exit.
    observed$error <- tryCatch({ run(jaspResults, NULL, invalid); NULL },
                               error = function(e) conditionMessage(e))
    observed$blocked <- jaspResults[["networkSavePath"]]$object
    observed$blockedStatusHidden <- is.null(jaspResults[["networkExport"]])
    observed$blockedWrites <- observed$writes
    observed$blockedFileUnchanged <- identical(readLines(options$networkSavePath), observed$beforeLines)

    repaired <- options
    repaired$networkExportRequest <- scenario$token
    run(jaspResults, NULL, repaired)
    observed$repaired <- jaspResults[["networkSavePath"]]$object
    observed$repairedText <- jaspResults[["networkExport"]]$text
    observed$repairedWrites <- observed$writes
    observed$repairedFileUnchanged <- identical(readLines(options$networkSavePath), observed$beforeLines)

    repaired$networkExportRequest <- !scenario$token
    run(jaspResults, NULL, repaired)
    observed$clicked <- jaspResults[["networkSavePath"]]$object
    observed$clickedWrites <- observed$writes
  }, .ln1NetWriteCsv = function(data, path) {
    observed$writes <- observed$writes + 1L
    write(data, path)
  }, .ln1NetCreateNetworkPlots = function(jaspResults, dataset, options, dependencies) {
    if (isTRUE(options$blockedOutputProbe))
      stop("A plot preparation failure", call. = FALSE)
    plots(jaspResults, dataset, options, dependencies)
  }, .package = "jaspLearnN1")
  list(result = result, observed = as.list(observed))
}

.netBlockedExpectConsumed <- function(output, scenario) {
  observed <- output$observed
  expect_identical(output$result$status, "complete")
  expect_type(observed$error, "character")
  expect_identical(observed$blocked$version, 3L)
  expect_identical(observed$blocked$session, "native-blocked-export")
  expect_identical(observed$blocked$observedRequest, scenario$token)
  expect_identical(observed$blocked$status, "pending")
  expect_null(observed$blocked$request)
  expect_true(observed$blockedStatusHidden)
  expect_identical(observed$blockedWrites, observed$beforeWrites)
  expect_true(observed$blockedFileUnchanged)
  expect_identical(observed$repaired$status, "pending")
  expect_identical(observed$repairedWrites, observed$beforeWrites)
  expect_true(observed$repairedFileUnchanged)
  expect_match(observed$repairedText, "Changes have not been exported.", fixed = TRUE)
  expect_identical(observed$clicked$status, "success")
  expect_identical(observed$clickedWrites, observed$beforeWrites + 1L)
  if (scenario$previous %in% c("saved", "reopened")) {
    expect_null(observed$blocked$lastAttempt)
    expect_identical(observed$repaired$lastAttempt, observed$blocked$lastAttempt)
  }
}

test_that("validation failures consume export clicks before a later input repair", {
  scenarios <- list(
    list(previous = "baseline", token = TRUE, invalid = "name"),
    list(previous = "saved", token = FALSE, invalid = "scale"),
    list(previous = "missing", token = TRUE, invalid = "severity"),
    # Reopening has a fresh session and the QML-normalized FALSE token.
    list(previous = "reopened", token = FALSE, invalid = "name"),
    list(previous = "legacy", token = TRUE, invalid = "name"),
    list(previous = "baseline", token = FALSE, invalid = "name"))
  for (scenario in scenarios) {
    path <- tempfile(fileext = ".csv")
    on.exit(unlink(path), add = TRUE)
    writeLines("an existing file must survive failed export preparation", path)
    output <- .netBlockedRun(.netBlockedOptions(path), scenario)
    .netBlockedExpectConsumed(output, scenario)
  }
})

test_that("an output preparation failure cannot defer a CSV write until an ordinary rerun", {
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  writeLines("an existing file must survive failed plot preparation", path)
  scenario <- list(previous = "saved", token = FALSE)
  output <- .netBlockedRun(.netBlockedOptions(path), scenario, failure = "output")
  .netBlockedExpectConsumed(output, scenario)
  expect_match(output$observed$error, "A plot preparation failure", fixed = TRUE)
})

# network-export ----
# Export errors are local output results, and retry must work with the same
# native JASP result object and unchanged destination path.
.netExportFunction <- function(name) getFromNamespace(name, "jaspLearnN1")

.netExportAssessment <- function(name = "Rated assessment", connections = NULL) {
  if (is.null(connections)) connections <- list(
    list(connectionFrom = "A", connectionTo = "B", connectionStrength = .5),
    list(connectionFrom = "B", connectionTo = "C", connectionStrength = 0))
  for (i in seq_along(connections))
    connections[[i]]$value <- as.character(i)
  list(name = name, connections = connections, allConnections = FALSE,
       allConnectionStrengths = list(), plotNetwork = TRUE,
       centrality = TRUE, edgeWeightTable = TRUE)
}

.netExportOptions <- function(path) {
  options <- jaspTools::analysisOptions("Network")
  options$enableIntroText <- FALSE
  options$networkSavePath <- path
  options$networkExportRequest <- FALSE
  options$networkExportSession <- "native-export-test"
  options$plotLayout <- "linear"
  options$problems <- list(
    list(value = "1", problemName = "A", problemSeverity = .8, problemSeverityRated = TRUE),
    list(value = "2", problemName = "B", problemSeverity = .2, problemSeverityRated = TRUE),
    list(value = "3", problemName = "C", problemSeverity = .5, problemSeverityRated = TRUE))
  options$connectionList <- list(.netExportAssessment())
  options
}

.netExportRun <- function(options, afterFirstSave = NULL, click = TRUE) {
  originalSave <- .netExportFunction(".ln1NetSaveNetwork")
  recorded <- new.env(parent = emptyenv())
  result <- testthat::with_mocked_bindings({
    jaspTools::runAnalysis("Network", NULL, options, view = FALSE)
  }, .ln1NetSaveNetwork = function(jaspResults, options) {
    originalSave(jaspResults, options)
    recorded$initialState <- jaspResults[["networkSavePath"]]$object
    recorded$initialText <- if (!is.null(jaspResults[["networkExport"]]))
      jaspResults[["networkExport"]]$text else NULL
    if (click) {
      # Selecting a destination initializes the journal. Only a subsequent
      # button-token transition represents the user's explicit export request.
      options$networkExportRequest <- !isTRUE(options$networkExportRequest)
      originalSave(jaspResults, options)
    }
    recorded$firstState <- jaspResults[["networkSavePath"]]$object
    recorded$firstText <- if (!is.null(jaspResults[["networkExport"]]))
      jaspResults[["networkExport"]]$text else NULL
    if (!is.null(afterFirstSave))
      afterFirstSave(jaspResults, options, originalSave, recorded)
    recorded$finalState <- jaspResults[["networkSavePath"]]$object
  }, .package = "jaspLearnN1")
  list(result = result, recorded = as.list(recorded))
}

.netExportOutput <- function(result, container, assessment = "Rated assessment") {
  result$results[[container]]$collection[[paste0(container, "_", assessment)]]
}

.netExportExpectAnalysisOutputs <- function(result, assessment = "Rated assessment") {
  expect_identical(result$status, "complete")
  plot <- .netExportOutput(result, "networkPlotContainer", assessment)
  expect_identical(plot$status, "complete")
  expect_false(is.null(result$state$figures[[plot$data]]$obj))
  for (container in c("centralityTableContainer", "edgeWeightTableContainer"))
    expect_identical(.netExportOutput(result, container, assessment)$status, "complete")
  expect_equal(result$results$networkExport$title, "Network export")
}

.netExportRead <- function(path) {
  utils::read.csv(path, colClasses = "character", na.strings = character(),
                 stringsAsFactors = FALSE)
}

test_that("selecting a destination with the form's initialized false token never exports", {
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  options <- .netExportOptions(path)
  # The QML initialization handler resets saved button values to FALSE before
  # the analysis receives options. R tests exercise this normalized contract.
  options$networkExportRequest <- FALSE
  output <- .netExportRun(options, click = FALSE)
  .netExportExpectAnalysisOutputs(output$result)
  expect_identical(output$recorded$firstState$status, "pending")
  expect_identical(output$recorded$firstState$version, 3L)
  expect_identical(output$recorded$firstState$observedRequest, FALSE)
  expect_false(file.exists(path))

  sentinel <- "an existing destination must not be rewritten on opening"
  writeLines(sentinel, path)
  output <- .netExportRun(options, click = FALSE)
  expect_identical(output$recorded$firstState$status, "pending")
  expect_identical(readLines(path), sentinel)
  expect_match(output$recorded$firstText, "Changes have not been exported.", fixed = TRUE)
})

test_that("the first explicit click can export before an initial R baseline run", {
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  options <- .netExportOptions(path)
  # A fresh session's checkbox starts FALSE in QML, so TRUE means the user
  # clicked even when the backend has not yet received its initial options.
  options$networkExportRequest <- TRUE
  output <- .netExportRun(options, click = FALSE)
  .netExportExpectAnalysisOutputs(output$result)
  expect_identical(output$recorded$firstState$status, "success")
  expect_true(file.exists(path))
  rows <- .netExportRead(path)
  expect_equal(as.numeric(rows$weight[rows$type == "edge"]), c(.5, 0))
})

test_that("button transitions without an initialized form session cannot export", {
  for (session in list(NULL, "")) {
    for (token in c(FALSE, TRUE)) {
      path <- tempfile(fileext = ".csv")
      on.exit(unlink(path), add = TRUE)
      sentinel <- "no form session means no permission to export"
      writeLines(sentinel, path)
      options <- .netExportOptions(path)
      options$networkExportSession <- session
      options$networkExportRequest <- token
      output <- withNetworkInput(.netExportRun(options), function(bound) {
        bound$networkExportSession <- session
        bound
      })
      .netExportExpectAnalysisOutputs(output$result)
      expect_identical(output$recorded$firstState$session, session)
      expect_identical(output$recorded$firstState$status, "pending")
      expect_identical(readLines(path), sentinel)
    }
  }
})

test_that("invalid export destinations leave network plots and tables complete", {
  directory <- tempfile("network-export-errors-")
  dir.create(directory)
  on.exit(unlink(directory, recursive = TRUE), add = TRUE)
  directoryTarget <- file.path(directory, "directory.csv")
  dir.create(directoryTarget)
  invalidParent <- file.path(directory, "parent-is-a-file")
  writeLines("ordinary file", invalidParent)
  paths <- c(file.path(directory, "missing-parent", "network.csv"),
             directoryTarget, file.path(invalidParent, "network.csv"))
  for (path in paths) {
    output <- .netExportRun(.netExportOptions(path))
    .netExportExpectAnalysisOutputs(output$result)
    expect_identical(output$recorded$firstState$status, "failed")
    expect_true(nzchar(output$recorded$firstState$error))
    expect_match(output$result$results$networkExport$rawtext,
                  "[Ff]ail|[Cc]ould not|[Uu]nable|[Nn]ot saved")
    if (!dir.exists(path)) expect_false(file.exists(path))
  }
  expect_identical(readLines(invalidParent), "ordinary file")
})

test_that("partial export names completed and omitted assessments and preserves the raw CSV schema", {
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  options <- .netExportOptions(path)
  omittedName <- "Unfinished <C & D>"
  options$connectionList <- list(
    .netExportAssessment("Rated assessment"),
    .netExportAssessment("Empty assessment", connections = list()),
    .netExportAssessment(omittedName, connections = list(
      list(connectionFrom = "A", connectionTo = "", connectionStrength = .7))))
  output <- .netExportRun(options)
  .netExportExpectAnalysisOutputs(output$result)
  .netExportExpectAnalysisOutputs(output$result, "Empty assessment")
  state <- output$recorded$firstState
  expect_identical(state$status, "success")
  expect_equal(state$completed, c("Rated assessment", "Empty assessment"))
  expect_equal(state$omitted, omittedName)
  text <- output$result$results$networkExport$rawtext
  expect_match(text, "Rated assessment", fixed = TRUE)
  expect_match(text, "Empty assessment", fixed = TRUE)
  expect_match(text, "Unfinished &lt;C &amp; D&gt;", fixed = TRUE)
  expect_false(grepl("Unfinished <C & D>", text, fixed = TRUE))
  expect_match(text, "[Oo]mitt|[Ss]kip|[Ii]ncomplete")
  exported <- .netExportRead(path)
  expect_equal(names(exported), c("type", "time", "name", "severity", "from", "to", "weight",
                                   "schemaVersion", "severityMaximum", "connectionMaximum", "severityRated"))
  nodes <- exported[exported$type == "node", , drop = FALSE]
  expect_equal(nodes$name, c("A", "B", "C"))
  expect_equal(as.numeric(nodes$severity), c(.8, .2, .5))
  edges <- exported[exported$type == "edge", , drop = FALSE]
  expect_equal(edges$time, rep("Rated assessment", 2L))
  expect_equal(edges$from, c("A", "B"))
  expect_equal(edges$to, c("B", "C"))
  expect_equal(as.numeric(edges$weight), c(.5, 0))
  empty <- exported[exported$type == "network", , drop = FALSE]
  expect_equal(empty$time, "Empty assessment")
  expect_true(all(empty[c("name", "severity", "from", "to", "weight")] == ""))
  expect_false(omittedName %in% exported$time)
  expect_equal(nrow(exported), 6L)
})

test_that("all-unfinished assessments leave an existing destination untouched", {
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  sentinel <- c("existing export", "must survive an incomplete request")
  writeLines(sentinel, path)
  options <- .netExportOptions(path)
  incompleteMatrix <- .netExportAssessment("Unfinished matrix")
  incompleteMatrix$allConnections <- TRUE
  options$connectionList <- list(
    .netExportAssessment("Unfinished row", connections = list(
      list(connectionFrom = "", connectionTo = "B", connectionStrength = .5))),
    incompleteMatrix)
  output <- withNetworkInput(.netExportRun(options), function(bound) {
    bound$connectionList[[2L]]$allConnectionStrengths <- list()
    bound
  })
  expect_identical(output$result$status, "complete")
  expect_identical(output$recorded$firstState$status, "incomplete")
  expect_length(output$recorded$firstState$completed, 0L)
  expect_equal(output$recorded$firstState$omitted, c("Unfinished row", "Unfinished matrix"))
  expect_identical(readLines(path), sentinel)
  expect_match(output$result$results$networkExport$rawtext, "No CSV was written", fixed = TRUE)
})

test_that("same-path retries use both request-toggle transitions and cosmetic reruns preserve files", {
  directory <- tempfile("network-export-retry-")
  dir.create(directory)
  on.exit(unlink(directory, recursive = TRUE), add = TRUE)
  parent <- file.path(directory, "initially-missing")
  path <- file.path(parent, "network.csv")
  options <- .netExportOptions(path)
  output <- .netExportRun(options, afterFirstSave = function(jaspResults, options, save, recorded) {
    # All calls use the same initialized native result object and destination.
    recorded$absentBeforeRecovery <- !file.exists(path)
    dir.create(parent)
    save(jaspResults, options)
    recorded$withoutRequestStillAbsent <- !file.exists(path)
    recorded$withoutRequestState <- jaspResults[["networkSavePath"]]$object
    requested <- options
    requested$networkExportRequest <- !isTRUE(requested$networkExportRequest)
    save(jaspResults, requested)
    recorded$retryState <- jaspResults[["networkSavePath"]]$object
    recorded$savedLines <- readLines(path)

    sentinel <- c(recorded$savedLines, "external edit must survive cosmetic rerun")
    writeLines(sentinel, path)
    cosmetic <- requested
    cosmetic$plotStrengthAlpha <- !isTRUE(options$plotStrengthAlpha)
    cosmetic$colorPalette <- "viridis"
    cosmetic$connectionList[[1L]]$centrality <- FALSE
    cosmetic$connectionList[[1L]]$plotNetwork <- FALSE
    cosmetic$connectionList[[1L]]$edgeWeightTable <- FALSE
    # Inactive matrix entries must not change a manual assessment's export.
    cosmetic$connectionList[[1L]]$allConnectionStrengths <- list(
      list(targets = list(list(connectionStrength = -.8))))
    save(jaspResults, cosmetic)
    recorded$cosmeticPreserved <- identical(readLines(path), sentinel)

    requested <- cosmetic
    requested$networkExportRequest <- TRUE
    save(jaspResults, requested)
    recorded$trueRequestState <- jaspResults[["networkSavePath"]]$object
    recorded$trueRequestWrote <- identical(readLines(path), recorded$savedLines)
    writeLines(c(recorded$savedLines, "another external edit"), path)
    requested$networkExportRequest <- FALSE
    save(jaspResults, requested)
    recorded$falseRequestState <- jaspResults[["networkSavePath"]]$object
    recorded$falseRequestWrote <- identical(readLines(path), recorded$savedLines)

    requested$connectionList[[1L]]$connections[[1L]]$connectionStrength <- -.7
    # Direct helper calls do not dispatch engine option invalidation.
    jaspResults[["edgelistContainer"]] <- NULL
    .netExportFunction(".ln1NetData")(jaspResults, NULL, requested)
    save(jaspResults, requested)
    recorded$editedDataState <- jaspResults[["networkSavePath"]]$object
    recorded$editedDataText <- jaspResults[["networkExport"]]$text
    recorded$editedDataPreserved <- identical(readLines(path), recorded$savedLines)
    reverted <- requested
    reverted$connectionList[[1L]]$connections[[1L]]$connectionStrength <- .5
    jaspResults[["edgelistContainer"]] <- NULL
    .netExportFunction(".ln1NetData")(jaspResults, NULL, reverted)
    save(jaspResults, reverted)
    recorded$undoneDataState <- jaspResults[["networkSavePath"]]$object
    recorded$undoneDataPreserved <- identical(readLines(path), recorded$savedLines)
    # Direct helper calls do not dispatch engine option invalidation.
    jaspResults[["edgelistContainer"]] <- NULL
    .netExportFunction(".ln1NetData")(jaspResults, NULL, requested)
    save(jaspResults, requested)
    requested$networkExportRequest <- TRUE
    save(jaspResults, requested)
    recorded$changedRatings <- .netExportRead(path)
    requested$networkSavePath <- file.path(parent, "another.csv")
    save(jaspResults, requested)
    recorded$editedPathState <- jaspResults[["networkSavePath"]]$object
    recorded$editedPathAbsent <- !file.exists(requested$networkSavePath)
    requested$networkExportRequest <- FALSE
    save(jaspResults, requested)
    recorded$changedPathWritten <- file.exists(requested$networkSavePath)
    recorded$changedPathLines <- readLines(requested$networkSavePath)
  })
  .netExportExpectAnalysisOutputs(output$result)
  expect_identical(output$recorded$firstState$status, "failed")
  expect_true(output$recorded$absentBeforeRecovery)
  expect_true(output$recorded$withoutRequestStillAbsent)
  expect_identical(output$recorded$withoutRequestState$status, "failed")
  expect_identical(output$recorded$retryState$status, "success")
  expect_true(output$recorded$cosmeticPreserved)
  expect_identical(output$recorded$trueRequestState$status, "success")
  expect_true(output$recorded$trueRequestWrote)
  expect_identical(output$recorded$falseRequestState$status, "success")
  expect_true(output$recorded$falseRequestWrote)
  expect_identical(output$recorded$editedDataState$status, "pending")
  expect_true(output$recorded$editedDataPreserved)
  expect_match(output$recorded$editedDataText, "Changes have not been exported.", fixed = TRUE)
  expect_false(grepl("Exported Rated assessment", output$recorded$editedDataText, fixed = TRUE))
  expect_null(output$recorded$editedDataState$lastAttempt)
  expect_identical(output$recorded$undoneDataState$status, "pending")
  expect_true(output$recorded$undoneDataPreserved)
  changedRatings <- output$recorded$changedRatings
  expect_equal(as.numeric(changedRatings$weight[changedRatings$type == "edge"]), c(-.7, 0))
  expect_identical(output$recorded$editedPathState$status, "pending")
  expect_true(output$recorded$editedPathAbsent)
  expect_true(output$recorded$changedPathWritten)
  expect_identical(output$recorded$changedPathLines, readLines(path))
  expect_true("networkExportRequest" %in% .netExportFunction(".ln1NetExportDependencies")(options))
  oldOptions <- options
  oldOptions$networkExportRequest <- NULL
  request <- .netExportFunction(".ln1NetExportRequest")
  expect_identical(request(oldOptions), request(options))
})

test_that("clearing and reselecting a destination never queues or triggers an export", {
  directory <- tempfile("network-export-clear-")
  dir.create(directory)
  on.exit(unlink(directory, recursive = TRUE), add = TRUE)
  firstPath <- file.path(directory, "first.csv")
  secondPath <- file.path(directory, "second.csv")
  sentinel <- "existing file must survive path selection"
  writeLines(sentinel, firstPath)
  writeLines(sentinel, secondPath)
  options <- .netExportOptions("")
  output <- .netExportRun(options, click = FALSE,
    afterFirstSave = function(jaspResults, options, save, recorded) {
      recorded$initialStatusAbsent <- is.null(jaspResults[["networkExport"]])
      selected <- options
      selected$networkSavePath <- firstPath
      save(jaspResults, selected)
      recorded$selectedPreserved <- identical(readLines(firstPath), sentinel)
      selected$networkExportRequest <- TRUE
      save(jaspResults, selected)
      recorded$clickedData <- .netExportRead(firstPath)
      savedLines <- readLines(firstPath)
      writeLines(c(savedLines, "external change"), firstPath)

      selected$networkSavePath <- ""
      save(jaspResults, selected)
      recorded$clearedStatusAbsent <- is.null(jaspResults[["networkExport"]])
      recorded$journalRetained <- !is.null(jaspResults[["networkSavePath"]])
      selected$networkSavePath <- firstPath
      save(jaspResults, selected)
      recorded$reselectedPreserved <- identical(readLines(firstPath),
                                                c(savedLines, "external change"))

      # A token transition with no destination must be consumed, not queued for
      # the next file selection (the UI normally disables the button here).
      selected$networkSavePath <- ""
      save(jaspResults, selected)
      selected$networkExportRequest <- FALSE
      save(jaspResults, selected)
      selected$networkSavePath <- secondPath
      save(jaspResults, selected)
      recorded$emptyClickNotQueued <- identical(readLines(secondPath), sentinel)
      recorded$secondPathState <- jaspResults[["networkSavePath"]]$object
      selected$networkExportRequest <- TRUE
      save(jaspResults, selected)
      recorded$explicitSecondData <- .netExportRead(secondPath)
    })
  .netExportExpectAnalysisOutputs(output$result)
  expect_true(output$recorded$initialStatusAbsent)
  expect_true(output$recorded$selectedPreserved)
  expect_equal(output$recorded$clickedData$type, c(rep("node", 3L), rep("edge", 2L)))
  expect_true(output$recorded$clearedStatusAbsent)
  expect_true(output$recorded$journalRetained)
  expect_true(output$recorded$reselectedPreserved)
  expect_true(output$recorded$emptyClickNotQueued)
  expect_identical(output$recorded$secondPathState$status, "pending")
  expect_identical(output$recorded$explicitSecondData, output$recorded$clickedData)
})

test_that("a write failure cannot replace an existing export with partial CSV content", {
  directory <- tempfile("network-export-partial-write-")
  dir.create(directory)
  on.exit(unlink(directory, recursive = TRUE), add = TRUE)
  path <- file.path(directory, "network.csv")
  sentinel <- c("existing complete export", "preserve these bytes")
  writeLines(sentinel, path)
  output <- testthat::with_mocked_bindings({
    .netExportRun(.netExportOptions(path))
  }, write.csv = function(x, file, ...) {
    writeLines("incomplete CSV bytes", file)
    stop("Injected disk-write failure", call. = FALSE)
  }, .package = "utils")
  .netExportExpectAnalysisOutputs(output$result)
  expect_identical(output$recorded$firstState$status, "failed")
  expect_match(output$recorded$firstState$error, "Injected disk-write failure", fixed = TRUE)
  expect_identical(readLines(path), sentinel)
  expect_equal(list.files(directory, all.files = TRUE, no.. = TRUE), "network.csv")
})

test_that("a failed final rename preserves the destination and removes its staging file", {
  directory <- tempfile("network-export-rename-")
  dir.create(directory)
  on.exit(unlink(directory, recursive = TRUE), add = TRUE)
  path <- file.path(directory, "network.csv")
  sentinel <- c("existing complete export", "preserve these bytes")
  writeLines(sentinel, path)
  writer <- .netExportFunction(".ln1NetWriteCsv")
  testthat::with_mocked_bindings({
    expect_error(writer(data.frame(type = "node", name = "A"), path),
                 "could not replace", fixed = TRUE)
  }, file.rename = function(from, to) FALSE, .package = "base")
  expect_identical(readLines(path), sentinel)
  expect_equal(list.files(directory, all.files = TRUE, no.. = TRUE), "network.csv")
})

test_that("legacy export markers report unknown status without automatically writing again", {
  for (oldObject in list(NULL, list(saved = TRUE))) {
    path <- tempfile(fileext = ".csv")
    on.exit(unlink(path), add = TRUE)
    sentinel <- "legacy destination must not be rewritten automatically"
    writeLines(sentinel, path)
    options <- .netExportOptions(path)
    originalSave <- .netExportFunction(".ln1NetSaveNetwork")
    recorded <- new.env(parent = emptyenv())
    result <- testthat::with_mocked_bindings({
      jaspTools::runAnalysis("Network", NULL, options, view = FALSE)
    }, .ln1NetSaveNetwork = function(jaspResults, options) {
      # Seed old state only after the analysis has initialized native objects.
      jaspResults[["networkSavePath"]] <- jaspBase::createJaspState(oldObject)
      originalSave(jaspResults, options)
      recorded$legacyState <- jaspResults[["networkSavePath"]]$object
      recorded$legacyText <- jaspResults[["networkExport"]]$text
      recorded$preservedFirst <- identical(readLines(path), sentinel)
      originalSave(jaspResults, options)
      recorded$preservedSecond <- identical(readLines(path), sentinel)
      requested <- options
      requested$networkExportRequest <- TRUE
      originalSave(jaspResults, requested)
      recorded$requestedState <- jaspResults[["networkSavePath"]]$object
      recorded$requestedData <- .netExportRead(path)
    }, .package = "jaspLearnN1")
    .netExportExpectAnalysisOutputs(result)
    expect_identical(recorded$legacyState$status, "legacy")
    expect_true(recorded$preservedFirst)
    expect_true(recorded$preservedSecond)
    expect_match(recorded$legacyText, "[Uu]nknown|[Cc]annot.*confirm|[Nn]ot.*verif")
    expect_match(recorded$legacyText, "Export CSV / Save again", fixed = TRUE)
    expect_identical(recorded$requestedState$status, "success")
    expect_equal(recorded$requestedData$type, c(rep("node", 3L), rep("edge", 2L)))
    unlink(path)
  }
})

test_that("journal migration and same-session reruns never replay their saved export token", {
  for (version in c(1L, 2L, 3L)) {
    for (token in c(FALSE, TRUE)) {
      for (changed in c(FALSE, TRUE)) {
        path <- tempfile(fileext = ".csv")
        on.exit(unlink(path), add = TRUE)
        sentinel <- "restoring a journal must leave the destination untouched"
        writeLines(sentinel, path)
        options <- .netExportOptions(path)
        options$networkExportRequest <- if (version < 3L) FALSE else token
        if (changed)
          options$connectionList[[1L]]$connections[[1L]]$connectionStrength <- -.7
        originalSave <- .netExportFunction(".ln1NetSaveNetwork")
        recorded <- new.env(parent = emptyenv())
        result <- testthat::with_mocked_bindings({
          jaspTools::runAnalysis("Network", NULL, options, view = FALSE)
        }, .ln1NetSaveNetwork = function(jaspResults, options) {
          # A saved native journal contains normalized engine options: JSON
          # converts the fixture's numeric zero rating to an integer zero.
          previousOptions <- options
          if (changed)
            previousOptions$connectionList[[1L]]$connections[[1L]]$connectionStrength <- .5
          previousRequest <- .netExportFunction(".ln1NetExportRequest")(previousOptions)
          oldObject <- list(version = version, status = "success",
                            request = previousRequest, completed = "Rated assessment",
                            omitted = character(), error = NULL)
          if (version == 1L) {
            # The previous policy included the retry token in its payload. A
            # different restored token establishes a baseline, not a replay.
            oldObject$request$retry <- token
          } else {
            oldObject$observedRequest <- token
            oldObject$lastAttempt <- oldObject[c("request", "status", "completed", "omitted", "error")]
            if (version == 3L) oldObject$session <- options$networkExportSession
          }
          jaspResults[["networkSavePath"]] <- jaspBase::createJaspState(oldObject)
          originalSave(jaspResults, options)
          recorded$restoredState <- jaspResults[["networkSavePath"]]$object
          recorded$restoredPreserved <- identical(readLines(path), sentinel)
          originalSave(jaspResults, options)
          recorded$repeatedPreserved <- identical(readLines(path), sentinel)
          options$networkExportRequest <- !isTRUE(options$networkExportRequest)
          originalSave(jaspResults, options)
          recorded$clickedState <- jaspResults[["networkSavePath"]]$object
          recorded$clickedData <- .netExportRead(path)
        }, .package = "jaspLearnN1")
        .netExportExpectAnalysisOutputs(result)
        expect_identical(recorded$restoredState$version, 3L)
        expect_identical(recorded$restoredState$observedRequest, options$networkExportRequest)
        expect_identical(recorded$restoredState$status, if (version < 3L) "legacy" else if (changed) "pending" else "success")
        expect_true(recorded$restoredPreserved)
        expect_true(recorded$repeatedPreserved)
        expect_identical(recorded$clickedState$status, "success")
        rows <- recorded$clickedData
        expect_equal(as.numeric(rows$weight[rows$type == "edge"]), c(if (changed) -.7 else .5, 0))
        unlink(path)
      }
    }
  }
})

test_that("a new form session ignores saved tokens before allowing a fresh click", {
  for (savedToken in c(FALSE, TRUE)) {
    path <- tempfile(fileext = ".csv")
    on.exit(unlink(path), add = TRUE)
    sentinel <- "opening a form must not replay a persisted button transition"
    writeLines(sentinel, path)
    options <- .netExportOptions(path)
    options$networkExportRequest <- FALSE
    originalSave <- .netExportFunction(".ln1NetSaveNetwork")
    recorded <- new.env(parent = emptyenv())
    result <- testthat::with_mocked_bindings({
      jaspTools::runAnalysis("Network", NULL, options, view = FALSE)
    }, .ln1NetSaveNetwork = function(jaspResults, options) {
      previous <- list(version = 3L, session = "previous-form",
                        observedRequest = savedToken, status = "success",
                        request = .netExportFunction(".ln1NetExportRequest")(options),
                        completed = "Rated assessment", omitted = character(), error = NULL)
      previous$lastAttempt <- previous[c("request", "status", "completed", "omitted", "error")]
      jaspResults[["networkSavePath"]] <- jaspBase::createJaspState(previous)
      earlyClick <- options
      earlyClick$networkExportRequest <- TRUE
      originalSave(jaspResults, earlyClick)
      recorded$earlyClickState <- jaspResults[["networkSavePath"]]$object
      recorded$earlyClickData <- .netExportRead(path)

      # Independently replay opening without clicking from the same saved
      # journal. Only this path receives the QML-initialized FALSE value.
      writeLines(sentinel, path)
      jaspResults[["networkSavePath"]] <- jaspBase::createJaspState(previous)
      originalSave(jaspResults, options)
      recorded$baseline <- jaspResults[["networkSavePath"]]$object
      recorded$preservedOnOpening <- identical(readLines(path), sentinel)
      originalSave(jaspResults, options)
      recorded$preservedOnRerun <- identical(readLines(path), sentinel)
      options$networkExportRequest <- TRUE
      originalSave(jaspResults, options)
      recorded$clickedState <- jaspResults[["networkSavePath"]]$object
      recorded$clickedData <- .netExportRead(path)
    }, .package = "jaspLearnN1")
    .netExportExpectAnalysisOutputs(result)
    expect_identical(recorded$baseline$version, 3L)
    expect_identical(recorded$baseline$session, options$networkExportSession)
    expect_identical(recorded$baseline$observedRequest, FALSE)
    expect_identical(recorded$earlyClickState$status, "success")
    expect_equal(recorded$earlyClickData$type, c(rep("node", 3L), rep("edge", 2L)))
    expect_true(recorded$preservedOnOpening)
    expect_true(recorded$preservedOnRerun)
    expect_identical(recorded$clickedState$status, "success")
    expect_equal(recorded$clickedData$type, c(rep("node", 3L), rep("edge", 2L)))
    unlink(path)
  }
})

# network-keyed-presets ----
.netKeyFunction <- function(name) getFromNamespace(name, "jaspLearnN1")

.netKeyRows <- function(selfStrength = Inf) {
  list(list(value = "B", targets = list(list(value = "A", connectionStrength = -.3),
                                       list(value = "B", connectionStrength = selfStrength))),
       list(value = "A", targets = list(list(value = "B", connectionStrength = .7),
                                       list(value = "A", connectionStrength = selfStrength))))
}

.netKeyOptions <- function(rows = .netKeyRows()) {
  options <- jaspTools::analysisOptions("Network")
  options$enableIntroText <- FALSE
  options$networkSavePath <- ""
  options$problems <- list(
    list(value = "1", problemName = "A", problemSeverity = .8, problemSeverityRated = TRUE),
    list(value = "2", problemName = "B", problemSeverity = .2, problemSeverityRated = TRUE))
  options$connectionList <- list(list(name = "Assessment", allConnections = TRUE,
    allConnectionStrengths = rows, connections = list(), plotNetwork = FALSE,
    centrality = TRUE, edgeWeightTable = TRUE))
  options
}

test_that("native-shaped keyed matrices follow identities despite independent row order", {
  options <- .netKeyOptions()
  expect_true(.netKeyFunction(".ln1NetEdgelistReady")(options$connectionList[[1]], c("A", "B")))
  expect_null(.netKeyFunction(".ln1NetValidateOptions")(options))
  # The form range-checks every rating, including the hidden self-connections.
  options$connectionList[[1]]$allConnectionStrengths <- .netKeyRows(selfStrength = 0)
  result <- jaspTools::runAnalysis("Network", NULL, options, view = FALSE)
  expect_identical(result$status, "complete")
  table <- result$results$edgeWeightTableContainer$collection$edgeWeightTableContainer_Assessment
  rows <- do.call(rbind, lapply(table$data, as.data.frame))
  expect_equal(rows$from, c("A", "B"))
  expect_equal(rows$to, c("B", "A"))
  expect_equal(as.numeric(rows$weight), c(.7, -.3))
})

test_that("all-pairs identity rejects partial, invalid, duplicate and unknown keys", {
  changes <- list(
    function(x) { x[[1]]$value <- NULL; x },
    function(x) { x[[1]]$targets[[1]]$value <- NULL; x },
    function(x) { x[[1]]$value <- "A"; x },
    function(x) { x[[1]]$targets[[1]]$value <- "B"; x },
    function(x) { x[[1]]$value <- "Unknown"; x },
    function(x) { x[[1]]$targets[[1]]$value <- "Unknown"; x },
    function(x) { x[[1]]$value <- 1; x },
    function(x) { x[[1]]$targets[[1]]$value <- NA_character_; x })
  for (change in changes) {
    options <- .netKeyOptions(change(.netKeyRows()))
    expect_false(.netKeyFunction(".ln1NetEdgelistReady")(options$connectionList[[1]], c("A", "B")))
    expect_error(.netKeyFunction(".ln1NetValidateOptions")(options), "problem keys", fixed = TRUE)
  }
})

test_that("wholly unkeyed legacy matrices retain positional meaning and incomplete lists wait", {
  normalize <- .netKeyFunction(".ln1NetAllConnectionMatrix")
  keyed <- normalize(.netKeyRows(), c("A", "B"))$rows
  unkeyed <- lapply(keyed, function(row) {
    row$value <- NULL
    row$targets <- lapply(row$targets, function(target) { target$value <- NULL; target })
    row
  })
  expect_identical(normalize(unkeyed, c("A", "B"))$rows, unkeyed)
  for (rows in list(.netKeyRows()[1], list(), NULL)) {
    matrix <- normalize(rows, c("A", "B"))
    expect_false(matrix$invalidKeys)
    expect_null(matrix$rows)
  }
})

test_that("preset Unicode normalization follows the same fixtures as the QML validator", {
  fixtures <- jsonlite::fromJSON(test_path("..", "fixtures", "network-preset-normalization.json"),
                                 simplifyVector = FALSE)
  validate <- .netKeyFunction(".ln1NetValidatePreset")
  for (fixture in fixtures) {
    if (fixture$valid)
      expect_equal(validate(fixture$input), fixture$expected, info = fixture$description)
    else
      expect_error(validate(fixture$input), info = fixture$description)
  }
})

# network-nodes ----
# Networks retain every defined problem, including problems without edges.
.netNodesFunction <- function(name) getFromNamespace(name, "jaspLearnN1")

.netNodesEdge <- function(from = "A", to = "B", strength = .5) {
  list(connectionFrom = from, connectionTo = to, connectionStrength = strength)
}

.netNodesOccasion <- function(name = "Time 1", connections = list(.netNodesEdge())) {
  for (i in seq_along(connections))
    connections[[i]]$value <- as.character(i)
  list(name = name, connections = connections, allConnections = FALSE,
       allConnectionStrengths = list(), plotNetwork = TRUE,
       centrality = TRUE, edgeWeightTable = TRUE)
}

.netNodesOptions <- function(connections = list(.netNodesEdge()), layout = "linear") {
  options <- jaspTools::analysisOptions("Network")
  options$enableIntroText <- FALSE
  options$networkSavePath <- ""
  options$networkExportSession <- "native-network-nodes"
  options$problems <- list(
    list(value = "1", problemName = "A", problemSeverity = .8, problemSeverityRated = TRUE),
    list(value = "2", problemName = "B", problemSeverity = .2, problemSeverityRated = TRUE),
    list(value = "3", problemName = "C", problemSeverity = .5, problemSeverityRated = TRUE))
  options$connectionList <- list(.netNodesOccasion(connections = connections))
  options$plotLayout <- layout
  options$plotSeverityFill <- options$plotSeveritySize <- TRUE
  options$plotSeverityAlpha <- FALSE
  options$plotStrengthColor <- options$plotStrengthWidth <- TRUE
  options$plotStrengthAlpha <- FALSE
  options
}

.netNodesAttributes <- function(options) {
  data.frame(name = vapply(options$problems, `[[`, character(1), "problemName"),
             strength = vapply(options$problems, `[[`, numeric(1), "problemSeverity"))
}

.netNodesEdges <- function(connections) {
  data.frame(from = vapply(connections, `[[`, character(1), "connectionFrom"),
             to = vapply(connections, `[[`, character(1), "connectionTo"),
             weight = vapply(connections, `[[`, numeric(1), "connectionStrength"),
             absWeight = abs(vapply(connections, `[[`, numeric(1), "connectionStrength")))
}

.netNodesRows <- function(table) {
  if (!length(table$data)) return(data.frame())
  do.call(rbind, lapply(table$data, as.data.frame))
}

.netNodesOutput <- function(result, container, occasion = "Time 1") {
  result$results[[container]]$collection[[paste0(container, "_", occasion)]]
}

.netNodesRun <- function(options) {
  jaspTools::runAnalysis("Network", NULL, options, view = FALSE)
}

.netNodesRunExport <- function(options) {
  save <- .netNodesFunction(".ln1NetSaveNetwork")
  testthat::with_mocked_bindings({
    .netNodesRun(options)
  }, .ln1NetSaveNetwork = function(jaspResults, options) {
    save(jaspResults, options)
    options$networkExportRequest <- !isTRUE(options$networkExportRequest)
    save(jaspResults, options)
  }, .package = "jaspLearnN1")
}

.netNodesExpectPlot <- function(result, options, occasion = "Time 1") {
  output <- .netNodesOutput(result, "networkPlotContainer", occasion)
  expect_identical(output$status, "complete")
  plot <- result$state$figures[[output$data]]$obj
  .netNodesExpectPlotData(plot, options)
}

.netNodesExpectPlotData <- function(plot, options) {
  nodes <- .netNodesAttributes(options)
  expect_setequal(plot$data$name, nodes$name)
  expect_equal(plot$data$strength[match(nodes$name, plot$data$name)], nodes$strength)
  expect_true(all(is.finite(plot$data$x) & is.finite(plot$data$y)))
  graph <- attr(plot$data, "graph")
  expect_equal(igraph::vcount(graph), nrow(nodes))
  expect_setequal(igraph::V(graph)$name, nodes$name)
  built <- ggplot2::ggplot_build(plot)
  labelLayers <- Filter(function(layer)
    "label" %in% names(layer) && any(!is.na(layer$label)), built$data)
  expect_length(labelLayers, 1L)
  expect_setequal(labelLayers[[1L]]$label, nodes$name)
  graph
}

test_that("network centrality retains isolates and uses only specified directed weights", {
  options <- .netNodesOptions()
  nodes <- .netNodesAttributes(options)
  for (connections in list(list(.netNodesEdge()), list(),
                           list(.netNodesEdge(strength = -.4), .netNodesEdge("B", "A", .7)))) {
    edges <- .netNodesEdges(connections)
    centrality <- .netNodesFunction(".ln1NetCentralitySingle")(edges, nodes, options)
    expectedIn <- vapply(nodes$name, function(name) sum(edges$weight[edges$to == name]), numeric(1))
    expectedOut <- vapply(nodes$name, function(name) sum(edges$weight[edges$from == name]), numeric(1))
    expect_equal(centrality$name, nodes$name)
    expect_equal(centrality$degreeIn, unname(expectedIn))
    expect_equal(centrality$degreeOut, unname(expectedOut))
    expect_equal(centrality$degreeIn[centrality$name == "C"], 0)
    expect_equal(centrality$degreeOut[centrality$name == "C"], 0)
  }
})

test_that("native networks keep an unconnected problem in plots and centrality", {
  for (layout in c("linear", "sugiyama")) {
    options <- .netNodesOptions(layout = layout)
    result <- .netNodesRun(options)
    expect_identical(result$status, "complete")
    graph <- .netNodesExpectPlot(result, options)
    expect_equal(igraph::ecount(graph), 1L)
    expect_equal(as.vector(igraph::ends(graph, igraph::E(graph), names = TRUE)), c("A", "B"))
    centrality <- .netNodesRows(.netNodesOutput(result, "centralityTableContainer"))
    expect_equal(centrality$name, c("A", "B", "C"))
    expect_equal(centrality$degreeIn, c(0, .5, 0))
    expect_equal(centrality$degreeOut, c(.5, 0, 0))
    edges <- .netNodesRows(.netNodesOutput(result, "edgeWeightTableContainer"))
    expect_equal(edges$from, "A")
    expect_equal(edges$to, "B")
    expect_equal(edges$weight, .5)
  }
})

test_that("an explicitly empty edge list produces a valid all-isolate network", {
  for (layout in c("linear", "sugiyama")) {
    options <- .netNodesOptions(connections = list(), layout = layout)
    result <- .netNodesRun(options)
    expect_identical(result$status, "complete")
    graph <- .netNodesExpectPlot(result, options)
    expect_equal(igraph::ecount(graph), 0L)
    centrality <- .netNodesRows(.netNodesOutput(result, "centralityTableContainer"))
    expect_equal(centrality$name, c("A", "B", "C"))
    expect_equal(centrality$degreeIn, rep(0, 3L))
    expect_equal(centrality$degreeOut, rep(0, 3L))
    edges <- .netNodesOutput(result, "edgeWeightTableContainer")
    expect_identical(edges$status, "complete")
    expect_length(edges$data, 0L)
    expect_setequal(vapply(edges$schema$fields, `[[`, character(1), "name"),
                     c("from", "to", "weight"))
  }
})

test_that("the legacy Fruchterman-Reingold plot retains unconnected problems", {
  for (connections in list(list(.netNodesEdge()), list())) {
    options <- .netNodesOptions(connections, layout = "fr")
    edges <- .netNodesEdges(connections)
    plot <- .netNodesFunction(".ln1NetCreateNetworkPlotFill")(edges, .netNodesAttributes(options), options)
    graph <- .netNodesExpectPlotData(plot, options)
    expect_equal(igraph::ecount(graph), length(connections))
    if (length(connections))
      expect_equal(as.vector(igraph::ends(graph, igraph::E(graph), names = TRUE)), c("A", "B"))
  }
})

test_that("a fully connected two-node network keeps its original numerical results", {
  options <- .netNodesOptions(connections = list(.netNodesEdge(strength = -.4),
                                                .netNodesEdge("B", "A", .7)))
  options$problems <- options$problems[1:2]
  result <- .netNodesRun(options)
  expect_identical(result$status, "complete")
  graph <- .netNodesExpectPlot(result, options)
  expect_equal(igraph::ecount(graph), 2L)
  centrality <- .netNodesRows(.netNodesOutput(result, "centralityTableContainer"))
  expect_equal(centrality$name, c("A", "B"))
  expect_equal(centrality$degreeIn, c(.7, -.4))
  expect_equal(centrality$degreeOut, c(-.4, .7))
  edges <- .netNodesRows(.netNodesOutput(result, "edgeWeightTableContainer"))
  expect_equal(edges$from, c("A", "B"))
  expect_equal(edges$to, c("B", "A"))
  expect_equal(edges$weight, c(-.4, .7))
})

test_that("all-connections mode retains zero ratings without plotting arrows", {
  options <- .netNodesOptions(connections = list())
  options$connectionList[[1L]]$allConnections <- TRUE
  nodes <- .netNodesAttributes(options)$name
  options$connectionList[[1L]]$allConnectionStrengths <- lapply(nodes, function(from)
    list(value = from, targets = lapply(nodes, function(to) list(value = to, connectionStrength = 0))))
  expect_true(.netNodesFunction(".ln1NetEdgelistReady")(options$connectionList[[1L]], c("A", "B", "C")))
  result <- .netNodesRun(options)
  expect_identical(result$status, "complete")
  graph <- .netNodesExpectPlot(result, options)
  expect_equal(igraph::vcount(graph), 3L)
  expect_equal(igraph::ecount(graph), 0L)
  edges <- .netNodesRows(.netNodesOutput(result, "edgeWeightTableContainer"))
  expect_equal(nrow(edges), 6L)
  expect_equal(edges$weight, rep(0, 6L))
  expect_true(all(edges$from != edges$to))
  expect_setequal(paste(edges$from, edges$to), c("A B", "A C", "B A", "B C", "C A", "C B"))
  centrality <- .netNodesRows(.netNodesOutput(result, "centralityTableContainer"))
  expect_equal(centrality$name, c("A", "B", "C"))
  expect_equal(centrality$degreeIn, rep(0, 3L))
  expect_equal(centrality$degreeOut, rep(0, 3L))
})

test_that("missing and unfinished edge inputs are distinct from an explicit empty list", {
  nodes <- c("A", "B", "C")
  check <- .netNodesFunction(".ln1NetCheckEdgelist")
  expect_true(check(.netNodesOccasion(connections = list()), nodes))
  missing <- .netNodesOccasion()
  missing$connections <- NULL
  expect_false(check(missing, nodes))
  for (connection in list(.netNodesEdge(from = ""), .netNodesEdge(to = ""),
                          .netNodesEdge(from = "unknown"), .netNodesEdge(to = "A"))) {
    expect_false(check(.netNodesOccasion(connections = list(connection)), nodes))
  }
  allMode <- .netNodesOccasion(connections = list())
  allMode$allConnections <- TRUE
  ready <- .netNodesFunction(".ln1NetEdgelistReady")
  expect_false(ready(allMode, nodes))
  allMode$allConnectionStrengths <- NULL
  expect_false(ready(allMode, nodes))
})

test_that("network CSV preserves every node and explicitly records empty occasions", {
  for (onlyEmpty in c(FALSE, TRUE)) {
    options <- .netNodesOptions()
    empty <- .netNodesOccasion("No connections", connections = list())
    incomplete <- .netNodesOccasion("Unfinished", connections = list(.netNodesEdge(to = "")))
    options$connectionList <- if (onlyEmpty) list(empty, incomplete) else
      list(.netNodesOccasion(), empty, incomplete)
    options$networkSavePath <- tempfile(fileext = ".csv")
    on.exit(unlink(options$networkSavePath), add = TRUE)
    result <- .netNodesRunExport(options)
    expect_identical(result$status, "complete")
    expect_true(file.exists(options$networkSavePath))
    exported <- utils::read.csv(options$networkSavePath, stringsAsFactors = FALSE,
                                na.strings = character(), colClasses = "character")
    expect_equal(names(exported), c("type", "time", "name", "severity", "from", "to", "weight",
                                     "schemaVersion", "severityMaximum", "connectionMaximum", "severityRated"))
    nodes <- exported[exported$type == "node", , drop = FALSE]
    expect_equal(nodes$name, c("A", "B", "C"))
    expect_equal(as.numeric(nodes$severity), c(.8, .2, .5))
    expect_true(all(nodes$time == "" & nodes$from == "" & nodes$to == "" & nodes$weight == ""))
    occasions <- exported[exported$type == "network", , drop = FALSE]
    expect_equal(occasions$time, "No connections")
    expect_true(all(occasions[c("name", "severity", "from", "to", "weight")] == ""))
    edges <- exported[exported$type == "edge", , drop = FALSE]
    if (onlyEmpty) {
      expect_equal(nrow(edges), 0L)
      expect_equal(nrow(exported), 4L)
    } else {
      expect_equal(edges$time, "Time 1")
      expect_equal(edges$from, "A")
      expect_equal(edges$to, "B")
      expect_equal(as.numeric(edges$weight), .5)
      expect_equal(nrow(exported), 5L)
    }
    expect_false("Unfinished" %in% exported$time)
    unlink(options$networkSavePath)
  }
})

test_that("unfinished network input is not presented as a completed empty network", {
  options <- .netNodesOptions(connections = list())
  unfinished <- .netNodesOccasion("Unfinished", connections = list(.netNodesEdge(to = "")))
  missing <- .netNodesOccasion("Missing")
  missing$connections <- NULL
  options$connectionList <- list(options$connectionList[[1L]], unfinished, missing)
  result <- withNetworkInput(.netNodesRun(options), function(bound) {
    bound$connectionList[[3L]]$connections <- NULL
    bound
  })
  expect_identical(result$status, "complete")
  expect_identical(.netNodesOutput(result, "networkPlotContainer")$status, "complete")
  for (occasion in c("Unfinished", "Missing")) {
    expect_null(.netNodesOutput(result, "centralityTableContainer", occasion))
    expect_null(.netNodesOutput(result, "edgeWeightTableContainer", occasion))
    output <- .netNodesOutput(result, "networkPlotContainer", occasion)
    if (!is.null(output)) {
      hasFigure <- is.character(output$data) && length(output$data) == 1L &&
        nzchar(output$data) && output$data %in% names(result$state$figures)
      expect_false(hasFigure)
    }
  }
})

test_that("legacy network caches are rebuilt with previously hidden isolated nodes", {
  options <- .netNodesOptions()
  options$networkSavePath <- tempfile(fileext = ".csv")
  on.exit(unlink(options$networkSavePath), add = TRUE)
  savedContents <- "existing export must not be rewritten by an analysis upgrade"
  writeLines(savedContents, options$networkSavePath)
  nodes <- .netNodesAttributes(options)
  edges <- .netNodesEdges(options$connectionList[[1L]]$connections)
  oldCentrality <- data.frame(name = c("A", "B"), degreeIn = c(0, .5), degreeOut = c(.5, 0))
  originalUpgrade <- .netNodesFunction(".ln1NetUpgradeState")
  recorded <- new.env(parent = emptyenv())
  recorded$called <- FALSE
  result <- testthat::with_mocked_bindings({
    .netNodesRun(options)
  }, .ln1NetUpgradeState = function(jaspResults) {
    # Native constructors are valid here because runAnalysis initialized JASP.
    recorded$called <- TRUE
    jaspResults[["introText"]] <- jaspBase::createJaspHtml("Old interpretation")
    jaspResults[["nodeAttributesState"]] <- jaspBase::createJaspState(nodes)
    edgelists <- jaspBase::createJaspContainer()
    edgelists[["Time 1"]] <- jaspBase::createJaspState(edges)
    jaspResults[["edgelistContainer"]] <- edgelists
    centralities <- jaspBase::createJaspContainer()
    centralities[["Time 1"]] <- jaspBase::createJaspState(oldCentrality)
    jaspResults[["centralityContainer"]] <- centralities
    oldTable <- jaspBase::createJaspTable("Time 1")
    oldTable$addColumnInfo(name = "name", type = "string")
    oldTable$addColumnInfo(name = "degreeIn", type = "number")
    oldTable$addColumnInfo(name = "degreeOut", type = "number")
    oldTable$addRows(oldCentrality)
    tables <- jaspBase::createJaspContainer()
    tables[["Time 1"]] <- oldTable
    jaspResults[["centralityTableContainer"]] <- tables
    oldEdges <- jaspBase::createJaspTable("Time 1")
    oldEdges$addColumnInfo(name = "weight", type = "number")
    oldEdges$addRows(data.frame(weight = 999))
    edgeTables <- jaspBase::createJaspContainer()
    edgeTables[["Time 1"]] <- oldEdges
    jaspResults[["edgeWeightTableContainer"]] <- edgeTables
    oldPlot <- .netNodesFunction(".ln1NetCreateNetworkPlotFill")(edges, nodes[1:2, ], options)
    plots <- jaspBase::createJaspContainer()
    plots[["Time 1"]] <- jaspBase::createJaspPlot(plot = oldPlot, title = "Time 1")
    jaspResults[["networkPlotContainer"]] <- plots
    jaspResults[["networkSavePath"]] <- jaspBase::createJaspState(list(saved = TRUE))
    jaspResults[["networkNodesVersion"]] <- NULL

    originalUpgrade(jaspResults)
    keys <- c("introText", "nodeAttributesState", "edgelistContainer", "centralityContainer",
              "centralityTableContainer", "edgeWeightTableContainer", "networkPlotContainer")
    recorded$cleared <- vapply(keys, function(key) is.null(jaspResults[[key]]), logical(1))
    recorded$exportPreserved <- !is.null(jaspResults[["networkSavePath"]])
    recorded$version <- jaspResults[["networkNodesVersion"]]$object
    sentinel <- list(marker = "current cache")
    jaspResults[["nodeAttributesState"]] <- jaspBase::createJaspState(sentinel)
    originalUpgrade(jaspResults)
    recorded$idempotent <- identical(jaspResults[["nodeAttributesState"]]$object, sentinel)
    jaspResults[["nodeAttributesState"]] <- NULL
  }, .package = "jaspLearnN1")
  expect_true(recorded$called)
  expect_true(all(recorded$cleared))
  expect_true(recorded$exportPreserved)
  expect_identical(recorded$version, 5L)
  expect_true(recorded$idempotent)
  expect_identical(result$status, "complete")
  graph <- .netNodesExpectPlot(result, options)
  expect_equal(igraph::vcount(graph), 3L)
  centrality <- .netNodesRows(.netNodesOutput(result, "centralityTableContainer"))
  expect_equal(centrality$name, c("A", "B", "C"))
  expect_equal(centrality$degreeIn, c(0, .5, 0))
  expect_equal(centrality$degreeOut, c(.5, 0, 0))
  expect_equal(.netNodesRows(.netNodesOutput(result, "edgeWeightTableContainer"))$weight, .5)
  expect_true(file.exists(options$networkSavePath))
  expect_identical(readLines(options$networkSavePath), savedContents)
})

test_that("version-two caches rebuild for scales without rewriting existing exports", {
  options <- .netNodesOptions(connections = list(.netNodesEdge(strength = 0)))
  options$networkSavePath <- tempfile(fileext = ".csv")
  on.exit(unlink(options$networkSavePath), add = TRUE)
  savedContents <- "existing export must not be rewritten by a result upgrade"
  writeLines(savedContents, options$networkSavePath)
  originalUpgrade <- .netNodesFunction(".ln1NetUpgradeState")
  recorded <- new.env(parent = emptyenv())
  result <- testthat::with_mocked_bindings({
    .netNodesRun(options)
  }, .ln1NetUpgradeState = function(jaspResults) {
    # Seed native version-2 caches inside the initialized analysis context.
    .netNodesFunction(".ln1NetData")(jaspResults, NULL, options)
    .netNodesFunction(".ln1NetCentrality")(jaspResults, options)
    .netNodesFunction(".ln1NetEdgeWeightTables")(jaspResults, options)
    oldPlot <- .netNodesFunction(".ln1NetCreateNetworkPlotFill")(
      .netNodesEdges(list(.netNodesEdge())), .netNodesAttributes(options), options)
    plots <- jaspBase::createJaspContainer()
    plots[["Time 1"]] <- jaspBase::createJaspPlot(plot = oldPlot, title = "Time 1")
    jaspResults[["networkPlotContainer"]] <- plots
    savedState <- list(saved = TRUE)
    jaspResults[["networkSavePath"]] <- jaspBase::createJaspState(savedState)
    jaspResults[["networkNodesVersion"]] <- jaspBase::createJaspState(2L)

    originalUpgrade(jaspResults)
    recorded$plotCleared <- is.null(jaspResults[["networkPlotContainer"]])
    preservedKeys <- c("nodeAttributesState", "edgelistContainer", "centralityContainer",
                       "centralityTableContainer", "edgeWeightTableContainer", "networkSavePath")
    recorded$preserved <- vapply(preservedKeys, function(key)
      !is.null(jaspResults[[key]]), logical(1))
    recorded$savedState <- jaspResults[["networkSavePath"]]$object
    recorded$version <- jaspResults[["networkNodesVersion"]]$object
    .netNodesFunction(".ln1NetData")(jaspResults, NULL, options)
    .netNodesFunction(".ln1NetCreateNetworkPlots")(
      jaspResults, NULL, options, .netNodesFunction(".ln1NetGetDataDependencies"))
    originalUpgrade(jaspResults)
    recorded$currentPlotPreserved <- !is.null(jaspResults[["networkPlotContainer"]])
  }, .package = "jaspLearnN1")
  expect_true(recorded$plotCleared)
  expect_true(recorded$preserved[["networkSavePath"]])
  expect_false(any(recorded$preserved[setdiff(names(recorded$preserved), "networkSavePath")]))
  expect_identical(recorded$savedState, list(saved = TRUE))
  expect_identical(recorded$version, 5L)
  expect_true(recorded$currentPlotPreserved)
  expect_identical(result$status, "complete")
  graph <- .netNodesExpectPlot(result, options)
  expect_equal(igraph::ecount(graph), 0L)
  expect_equal(.netNodesRows(.netNodesOutput(result, "edgeWeightTableContainer"))$weight, 0)
  expect_equal(.netNodesRows(.netNodesOutput(result, "centralityTableContainer"))$degreeOut,
               rep(0, 3L))
  expect_identical(readLines(options$networkSavePath), savedContents)
})

# network-presets ----
# File side effects are exercised through the public initialized analysis runner.
# These tests do not simulate Desktop rendering or the frontend Apply operation.
.netPresetFunction <- function(name) getFromNamespace(name, "jaspLearnN1")

.netPresetDefinition <- function() {
  list(schemaVersion = 1L, name = "Reusable <example>",
       problems = list(list(problemName = "Z problem", problemDescription = "Repeated description"),
                       list(problemName = "A problem", problemDescription = "Repeated description"),
                       list(problemName = "Énergie", problemDescription = "")),
       scales = list(severityMax = 10L, connectionMax = 100L, connectionInput = "magnitude"))
}

.netPresetOptions <- function() {
  options <- jaspTools::analysisOptions("Network")
  options$enableIntroText <- FALSE
  options$networkExportSession <- "native-preset-test"
  options$networkPresetLoadPath <- ""
  options$networkPresetLoadRequest <- FALSE
  options$networkPresetSavePath <- ""
  options$networkPresetSaveRequest <- FALSE
  options$networkPresetSaveName <- "Reusable definitions"
  options$networkSavePath <- ""
  options$networkExportRequest <- FALSE
  options$networkSeverityMaximum <- 10L
  options$networkConnectionMaximum <- 100L
  options$networkConnectionInput <- "magnitude"
  options$problems <- list(
    list(value = "1", problemName = "A", problemDescription = "First definition", problemSeverity = .8,
         problemSeverityRated = TRUE),
    list(value = "2", problemName = "B", problemDescription = "", problemSeverity = .2,
         problemSeverityRated = TRUE),
    list(value = "3", problemName = "C", problemDescription = "Third definition", problemSeverity = .5,
         problemSeverityRated = TRUE))
  options$connectionList <- list(list(name = "Assessment", connections = list(
    list(value = "1", connectionFrom = "A", connectionTo = "B", connectionStrength = .5)),
    allConnections = FALSE, allConnectionStrengths = list(),
    plotNetwork = FALSE, centrality = TRUE, edgeWeightTable = TRUE))
  options
}

.netPresetSourceValues <- function(jaspResults) {
  # Native jaspQmlSource$value is serialized JSON. Decode precisely the object
  # that Desktop receives rather than interpreting the getter as an R vector.
  jsonlite::fromJSON(jaspResults[["networkPresetPreview"]]$value, simplifyVector = FALSE)
}

.netPresetRun <- function(options, callback = NULL) {
  original <- .netPresetFunction(".ln1NetPresetFiles")
  recorded <- new.env(parent = emptyenv())
  result <- testthat::with_mocked_bindings({
    jaspTools::runAnalysis("Network", NULL, options, view = FALSE)
  }, .ln1NetPresetFiles = function(jaspResults, options) {
    original(jaspResults, options)
    recorded$initialSave <- jaspResults[["networkPresetSaveState"]]$object
    recorded$initialLoad <- jaspResults[["networkPresetLoadState"]]$object
    recorded$initialSources <- .netPresetSourceValues(jaspResults)
    recorded$initialSourceJson <- jaspResults[["networkPresetPreview"]]$value
    if (!is.null(callback)) callback(jaspResults, options, original, recorded)
    recorded$finalSave <- jaspResults[["networkPresetSaveState"]]$object
    recorded$finalLoad <- jaspResults[["networkPresetLoadState"]]$object
    recorded$finalSources <- .netPresetSourceValues(jaspResults)
  }, .package = "jaspLearnN1")
  list(result = result, recorded = as.list(recorded))
}

test_that("preset JSON preserves definitions, scales, order, Unicode and optional descriptions", {
  path <- tempfile(fileext = ".json")
  on.exit(unlink(path), add = TRUE)
  preset <- .netPresetDefinition()
  preset$problems[[1]]$problemName <- "  Z problem  "
  preset$problems[[2]]$problemDescription <- NULL
  preset$problems[[3]]$problemDescription <- "  Text with \"quotes\" & a\nsecond line  "
  preset$scales$connectionInput <- NULL
  .netPresetFunction(".ln1NetWritePreset")(preset, path)
  result <- .netPresetFunction(".ln1NetReadPreset")(path)
  expect_identical(result$name, preset$name)
  expect_identical(vapply(result$problems, `[[`, character(1), "problemName"), c("Z problem", "A problem", "Énergie"))
  expect_null(result$problems[[2]]$problemDescription)
  expect_identical(result$problems[[3]]$problemDescription, "Text with \"quotes\" & a\nsecond line")
  expect_identical(result$scales, list(severityMax = 10L, connectionMax = 100L))
  expect_identical(result$schemaVersion, 1L)
})

test_that("preset validation rejects unsupported, ambiguous and patient-specific data", {
  validate <- .netPresetFunction(".ln1NetValidatePreset")
  changes <- list(
    function(p) { p$schemaVersion <- 2L; p },
    function(p) { p$name <- " "; p },
    function(p) { p$name <- "Two\nlines"; p },
    function(p) { p$connectionList <- list(); p },
    function(p) { p$problems <- p$problems[1]; p },
    function(p) { p$problems <- rep(p$problems, 4); p },
    function(p) { p$problems[[1]]$problemName <- " "; p },
    function(p) { p$problems[[2]]$problemName <- " Z problem "; p },
    function(p) { p$problems[[1]]$problemSeverity <- 0; p },
    function(p) { p$problems[[1]]$problemDescription <- NULL; p$problems[[1]]["problemDescription"] <- list(NULL); p },
    function(p) { p$scales$severityMax <- 0; p },
    function(p) { p$scales$connectionMax <- 1001; p },
    function(p) { p$scales$connectionMax <- 2.5; p },
    function(p) { p$scales$connectionMax <- 2 + 1i; p },
    function(p) { p$scales$severityMax <- "10"; p },
    function(p) { p$scales$connectionInput <- "unknown"; p },
    function(p) { p$scales$weight <- .5; p })
  for (change in changes) expect_error(validate(change(.netPresetDefinition())))
  expect_error(validate(list()))
  duplicateKeys <- .netPresetDefinition()
  duplicateKeys <- c(duplicateKeys, list(name = "Duplicate key"))
  expect_error(validate(duplicateKeys))
  for (maximum in c(1L, 1000L)) {
    preset <- .netPresetDefinition()
    preset$scales$severityMax <- maximum
    preset$scales$connectionMax <- maximum
    expect_equal(validate(preset)$scales$severityMax, maximum)
  }
})

test_that("malformed or oversized imports do not reach the preset preview", {
  path <- tempfile(fileext = ".json")
  on.exit(unlink(path), add = TRUE)
  reader <- .netPresetFunction(".ln1NetReadPreset")
  expect_error(reader(path), "existing")
  expect_error(reader(tempdir()), "existing")
  writeLines("{not JSON}", path)
  expect_error(reader(path), "valid preset JSON")
  writeLines(paste(rep("x", 1024^2 + 1L), collapse = ""), path)
  expect_error(reader(path), "too large")
})

test_that("the saved definition allowlist excludes ratings, tabs and export paths", {
  options <- .netPresetOptions()
  options$problems[[1]]$severityRated <- TRUE
  options$networkSavePath <- "/private/patient/results.csv"
  request <- .netPresetFunction(".ln1NetPresetRequest")(options)
  expect_identical(names(request$preset), c("schemaVersion", "name", "problems", "scales"))
  for (problem in request$preset$problems)
    expect_identical(names(problem), c("problemName", "problemDescription"))
  serialized <- jsonlite::toJSON(request$preset, auto_unbox = TRUE)
  expect_false(grepl("problemSeverity|severityRated|connectionStrength|patient/results|Assessment", serialized))
  changed <- options
  changed$problems[[1]]$problemSeverity <- .1
  changed$connectionList[[1]]$connections[[1]]$connectionStrength <- -.5
  changed$connectionList[[1]]$name <- "Different assessment"
  expect_identical(.netPresetFunction(".ln1NetPresetRequest")(changed), request)
})

test_that("native preset sources preserve order and repeated or empty descriptions", {
  path <- tempfile(fileext = ".json")
  on.exit(unlink(path), add = TRUE)
  .netPresetFunction(".ln1NetWritePreset")(.netPresetDefinition(), path)
  options <- .netPresetOptions()
  options$networkPresetLoadPath <- path
  output <- .netPresetRun(options)
  expect_identical(output$result$status, "complete")
  sources <- output$recorded$initialSources
  expect_true(jsonlite::validate(output$recorded$initialSourceJson))
  expect_type(sources, "list")
  expect_setequal(names(sources), c("names", "descriptions", "name", "severityMaximum",
                                   "connectionMaximum", "connectionInput", "loadedToken"))
  expect_type(sources$names, "list")
  expect_type(sources$descriptions, "list")
  expect_type(sources$name, "character")
  expect_equal(unlist(sources$names), c("Z problem", "A problem", "Énergie"))
  expect_equal(unlist(sources$descriptions), c("Repeated description", "Repeated description", ""))
  expect_equal(unlist(sources$name), "Reusable <example>")
  expect_equal(unlist(sources$severityMaximum), "10")
  expect_equal(unlist(sources$connectionMaximum), "100")
  expect_equal(unlist(sources$connectionInput), "magnitude")
  expect_equal(unlist(sources$loadedToken), paste(options$networkExportSession, path, "false", sep = "\n"))
  expect_match(output$result$results$networkPresetLoadStatus$rawtext, "Reusable &lt;example&gt;", fixed = TRUE)
  expect_identical(output$recorded$initialSave$status, "pending")
})

test_that("preview reload is explicit at the same path and failure clears every source", {
  path <- tempfile(fileext = ".json")
  on.exit(unlink(path), add = TRUE)
  writer <- .netPresetFunction(".ln1NetWritePreset")
  writer(.netPresetDefinition(), path)
  options <- .netPresetOptions()
  options$networkPresetLoadPath <- path
  output <- .netPresetRun(options, function(results, opts, original, recorded) {
    writeLines("malformed", path)
    original(results, opts)
    recorded$cached <- .netPresetSourceValues(results)
    opts$networkPresetLoadRequest <- TRUE
    original(results, opts)
    recorded$failed <- .netPresetSourceValues(results)
    recorded$error <- results[["networkPresetLoadStatus"]]$text
    writer(.netPresetDefinition(), path)
    original(results, opts)
    recorded$stillFailed <- .netPresetSourceValues(results)
    opts$networkPresetLoadRequest <- FALSE
    original(results, opts)
    recorded$reloaded <- .netPresetSourceValues(results)
    opts$networkPresetLoadPath <- ""
    original(results, opts)
  })
  expect_identical(output$result$status, "complete")
  expect_equal(unlist(output$recorded$cached$names), c("Z problem", "A problem", "Énergie"))
  # The native getter must contain empty JSON arrays, not empty-string terms.
  # Empty names remove the preview rows; the empty token also blocks Apply.
  for (values in output$recorded$failed) expect_identical(values, list())
  for (values in output$recorded$stillFailed) expect_identical(values, list())
  for (values in output$recorded$finalSources) expect_identical(values, list())
  expect_match(output$recorded$error, "could not be loaded", fixed = TRUE)
  expect_equal(unlist(output$recorded$reloaded$names), c("Z problem", "A problem", "Énergie"))
})

test_that("omitted preset input mode preserves current display settings", {
  preset <- .netPresetDefinition()
  preset$scales$connectionInput <- NULL
  path <- tempfile(fileext = ".json")
  on.exit(unlink(path), add = TRUE)
  .netPresetFunction(".ln1NetWritePreset")(preset, path)
  options <- .netPresetOptions()
  options$networkPresetLoadPath <- path
  output <- .netPresetRun(options, function(results, opts, original, recorded) {
    opts$networkConnectionInput <- "signed"
    original(results, opts)
  })
  expect_equal(unlist(output$recorded$initialSources$connectionInput), "magnitude")
  expect_equal(unlist(output$recorded$finalSources$connectionInput), "signed")
})

test_that("a valid preset preview remains available to repair invalid current problem names", {
  path <- tempfile(fileext = ".json")
  on.exit(unlink(path), add = TRUE)
  .netPresetFunction(".ln1NetWritePreset")(.netPresetDefinition(), path)
  options <- .netPresetOptions()
  options$networkPresetLoadPath <- path
  options$problems[[2]]$problemName <- options$problems[[1]]$problemName
  # Keep endpoints valid so the test reaches the duplicate-name check.
  options$connectionList[[1L]]$connections[[1L]]$connectionTo <- "C"
  output <- .netPresetRun(options)
  expect_false(identical(output$result$status, "complete"))
  expect_equal(unlist(output$recorded$initialSources$names), c("Z problem", "A problem", "Énergie"))
  expect_equal(unlist(output$recorded$initialSources$loadedToken),
               paste(options$networkExportSession, path, "false", sep = "\n"))
})

test_that("preset saving requires each click and consumes both button transitions", {
  path <- tempfile(fileext = ".json")
  other <- tempfile(fileext = ".json")
  on.exit(unlink(c(path, other)), add = TRUE)
  sentinel <- "existing file"
  writeLines(sentinel, path)
  options <- .netPresetOptions()
  options$networkPresetSavePath <- path
  output <- .netPresetRun(options, function(results, opts, original, recorded) {
    recorded$notSavedInitially <- identical(readLines(path), sentinel)
    opts$networkPresetSaveRequest <- TRUE
    original(results, opts)
    recorded$first <- .netPresetFunction(".ln1NetReadPreset")(path)
    opts$networkPresetSaveName <- "Edited name"
    original(results, opts)
    recorded$pending <- results[["networkPresetSaveState"]]$object$status
    recorded$unchanged <- .netPresetFunction(".ln1NetReadPreset")(path)
    opts$networkPresetSavePath <- other
    original(results, opts)
    recorded$noWriteOnPath <- !file.exists(other)
    opts$networkPresetSaveRequest <- FALSE
    original(results, opts)
    recorded$second <- .netPresetFunction(".ln1NetReadPreset")(other)
    writeLines(sentinel, other)
    opts$connectionList[[1]]$centrality <- FALSE
    original(results, opts)
    recorded$noRepeat <- identical(readLines(other), sentinel)
  })
  expect_identical(output$result$status, "complete")
  expect_true(output$recorded$notSavedInitially)
  expect_identical(output$recorded$first$name, "Reusable definitions")
  expect_identical(output$recorded$pending, "pending")
  expect_identical(output$recorded$unchanged$name, "Reusable definitions")
  expect_true(output$recorded$noWriteOnPath)
  expect_identical(output$recorded$second$name, "Edited name")
  expect_true(output$recorded$noRepeat)
  expect_identical(output$recorded$finalSave$status, "success")
})

test_that("fresh-session saves require the QML-normalized click protocol", {
  for (session in list(NULL, "", "fresh-form")) {
    path <- tempfile(fileext = ".json")
    on.exit(unlink(path), add = TRUE)
    options <- .netPresetOptions()
    options$networkPresetSavePath <- path
    options$networkPresetSaveRequest <- TRUE
    options$networkExportSession <- session
    output <- withNetworkInput(.netPresetRun(options), function(bound) {
      bound$networkExportSession <- session
      bound
    })
    expect_identical(output$result$status, "complete")
    expect_identical(file.exists(path), identical(session, "fresh-form"))
  }
  path <- tempfile(fileext = ".json")
  on.exit(unlink(path), add = TRUE)
  options <- .netPresetOptions()
  options$networkPresetSavePath <- path
  output <- .netPresetRun(options, function(results, opts, original, recorded) {
    opts$networkPresetSaveRequest <- TRUE
    original(results, opts)
    writeLines("preserve on reopening", path)
    opts$networkExportSession <- "reopened-form"
    opts$networkPresetSaveRequest <- FALSE
    original(results, opts)
    recorded$preserved <- identical(readLines(path), "preserve on reopening")
    opts$networkPresetSaveRequest <- TRUE
    original(results, opts)
  })
  expect_true(output$recorded$preserved)
  expect_identical(output$recorded$finalSave$status, "success")
})

test_that("pathless or failed preset saves are consumed without later automatic writes", {
  directory <- tempfile("network-preset-test-")
  path <- file.path(directory, "preset.json")
  on.exit(unlink(directory, recursive = TRUE), add = TRUE)
  options <- .netPresetOptions()
  output <- .netPresetRun(options, function(results, opts, original, recorded) {
    opts$networkPresetSaveRequest <- TRUE
    original(results, opts)
    opts$networkPresetSavePath <- path
    original(results, opts)
    recorded$pathlessConsumed <- results[["networkPresetSaveState"]]$object$status == "pending"
    opts$networkPresetSaveRequest <- FALSE
    original(results, opts)
    recorded$failed <- results[["networkPresetSaveState"]]$object$status
    dir.create(directory)
    original(results, opts)
    recorded$notRetried <- !file.exists(path)
    opts$networkPresetSaveRequest <- TRUE
    original(results, opts)
  })
  expect_identical(output$result$status, "complete")
  expect_true(output$recorded$pathlessConsumed)
  expect_identical(output$recorded$failed, "failed")
  expect_true(output$recorded$notRetried)
  expect_identical(output$recorded$finalSave$status, "success")
  expect_true(file.exists(path))
})

test_that("a failed preset replacement preserves existing bytes and cleans its temporary file", {
  directory <- tempfile("network-preset-rename-")
  dir.create(directory)
  on.exit(unlink(directory, recursive = TRUE), add = TRUE)
  path <- file.path(directory, "preset.json")
  writeLines("existing complete preset", path)
  testthat::with_mocked_bindings({
    expect_error(.netPresetFunction(".ln1NetWritePreset")(.netPresetDefinition(), path), "could not replace")
  }, file.rename = function(from, to) FALSE, .package = "base")
  expect_identical(readLines(path), "existing complete preset")
  expect_identical(list.files(directory, all.files = TRUE, no.. = TRUE), "preset.json")
})

# network-scales ----
.netScaleFunction <- function(name) getFromNamespace(name, "jaspLearnN1")

.netScaleOptions <- function(maximum = 1) {
  options <- jaspTools::analysisOptions("Network")
  options$enableIntroText <- FALSE
  options$networkSavePath <- ""
  options$networkSeverityMaximum <- maximum
  options$networkConnectionMaximum <- maximum
  options$problems <- list(
    list(value = "A", problemName = "A", problemSeverity = .25, problemSeverityRated = TRUE),
    list(value = "B", problemName = "B", problemSeverity = 0, problemSeverityRated = FALSE),
    list(value = "C", problemName = "C", problemSeverity = 0, problemSeverityRated = TRUE))
  options$connectionList <- list(list(name = "Assessment", allConnections = FALSE,
    connections = list(list(value = "1", connectionFrom = "A", connectionTo = "B", connectionStrength = -.7),
      list(value = "2", connectionFrom = "B", connectionTo = "C", connectionStrength = 0)),
    allConnectionStrengths = list(), plotNetwork = TRUE, centrality = TRUE, edgeWeightTable = TRUE))
  options
}

.netScaleTable <- function(result, key) {
  table <- result$results[[key]]$collection[[paste0(key, "_Assessment")]]
  do.call(rbind, lapply(table$data, as.data.frame))
}

test_that("display scales rescale tables while unknown severity remains distinct from zero", {
  for (maximum in c(1, 10, 100, 1000)) {
    options <- .netScaleOptions(maximum)
    result <- jaspTools::runAnalysis("Network", NULL, options, view = FALSE)
    expect_identical(result$status, "complete")
    summaries <- .netScaleTable(result, "centralityTableContainer")
    expect_equal(as.numeric(summaries$severity[c(1, 3)]), c(.25 * maximum, 0))
    expect_identical(summaries$severity[2], "")
    expect_equal(summaries$degreeOut, c(-.7, 0, 0) * maximum)
    expect_equal(summaries$strengthIn, c(0, .7, 0) * maximum)
    edges <- .netScaleTable(result, "edgeWeightTableContainer")
    expect_equal(edges$weight, c(-.7, 0) * maximum)
  }
})

test_that("unrated severity retains all plotted nodes and the nonzero arrow", {
  options <- .netScaleOptions(100)
  nodes <- data.frame(name = c("A", "B", "C"), strength = c(.25, NA_real_, 0))
  edges <- data.frame(from = c("A", "B"), to = c("B", "C"), weight = c(-.7, 0), absWeight = c(.7, 0))
  for (layout in c("linear", "sugiyama")) {
    options$plotLayout <- layout
    options$plotSeverityFill <- TRUE
    options$plotSeveritySize <- TRUE
    options$plotSeverityAlpha <- TRUE
    plot <- .netScaleFunction(".ln1NetCreateNetworkPlotFill")(edges, nodes, options)
    graph <- attr(plot$data, "graph")
    expect_equal(igraph::vcount(graph), 3)
    expect_equal(igraph::ecount(graph), 1)
    expect_equal(plot$data$plotLabel, c("A", "B (not rated)", "C"))
    built <- ggplot2::ggplot_build(plot)
    # Every node has a point; the unknown node has a separate neutral overlay.
    expect_equal(nrow(built$data[[2L]]), 3)
    expect_equal(nrow(built$data[[3L]]), 1)
    expect_true(all(is.finite(built$data[[2L]]$size)))
    expect_equal(plot$scales$get_scales("fill")$labels, c(0, 50, 100))
  }
})

test_that("CSV scale metadata preserves canonical values and explicit unrated severity", {
  options <- .netScaleOptions(100)
  captured <- new.env(parent = emptyenv())
  result <- testthat::with_mocked_bindings({
    jaspTools::runAnalysis("Network", NULL, options, view = FALSE)
  }, .ln1NetSaveNetwork = function(jaspResults, options) {
    captured$data <- .netScaleFunction(".ln1NetExportData")(jaspResults, options)
  }, .package = "jaspLearnN1")
  expect_identical(result$status, "complete")
  data <- captured$data
  expect_equal(unique(data$schemaVersion), 2L)
  expect_equal(unique(data$severityMaximum), 100)
  expect_equal(unique(data$connectionMaximum), 100)
  expect_equal(as.numeric(data$severity[data$type == "node"]), c(.25, NA_real_, 0))
  expect_equal(data$severityRated[data$type == "node"], c("true", "false", "true"))
  expect_equal(as.numeric(data$weight[data$type == "edge"]), c(-.7, 0))
})

# network-summaries ----
# Independent arithmetic checks for absolute and signed connection summaries.
.netSummaryFunction <- function(name) getFromNamespace(name, "jaspLearnN1")

.netSummaryEdges <- function() {
  data.frame(from = c("A", "A", "B", "C"), to = c("B", "C", "C", "B"),
             weight = c(.6, -.6, -.4, -.6), absWeight = c(.6, .6, .4, .6))
}

.netSummaryNodes <- function() {
  data.frame(name = c("A", "B", "C", "D"), strength = c(.8, .2, .5, 1))
}

.netSummaryOptions <- function(edges = .netSummaryEdges()) {
  options <- jaspTools::analysisOptions("Network")
  options$enableIntroText <- FALSE
  options$networkSavePath <- ""
  nodes <- .netSummaryNodes()
  options$problems <- lapply(seq_len(nrow(nodes)), function(i)
    list(value = as.character(i), problemName = nodes$name[i], problemSeverity = nodes$strength[i],
         problemSeverityRated = TRUE))
  connections <- lapply(seq_len(nrow(edges)), function(i)
    list(value = as.character(i), connectionFrom = edges$from[i], connectionTo = edges$to[i],
         connectionStrength = edges$weight[i]))
  # Keep the legacy option key: saved analyses use centrality, not the new label.
  options$connectionList <- list(list(name = "Time 1", connections = connections,
    allConnections = FALSE, allConnectionStrengths = list(),
    centrality = TRUE, plotNetwork = FALSE, edgeWeightTable = TRUE))
  options
}

.netSummaryOracle <- function(edges, nodes = .netSummaryNodes()) {
  incoming <- vapply(nodes$name, function(name) sum(edges$weight[edges$to == name]), numeric(1))
  outgoing <- vapply(nodes$name, function(name) sum(edges$weight[edges$from == name]), numeric(1))
  strengthIn <- vapply(nodes$name, function(name) sum(abs(edges$weight[edges$to == name])), numeric(1))
  strengthOut <- vapply(nodes$name, function(name) sum(abs(edges$weight[edges$from == name])), numeric(1))
  data.frame(name = nodes$name, severity = nodes$strength,
             strengthOut = unname(strengthOut), degreeOut = unname(outgoing),
             strengthIn = unname(strengthIn), degreeIn = unname(incoming))
}

.netSummaryRun <- function(options) {
  jaspTools::runAnalysis("Network", NULL, options, view = FALSE)
}

.netSummaryTable <- function(result, container = "centralityTableContainer") {
  result$results[[container]]$collection[[paste0(container, "_Time 1")]]
}

.netSummaryRows <- function(table) {
  do.call(rbind, lapply(table$data, as.data.frame))
}

.netSummaryExpectRows <- function(actual, expected) {
  expect_equal(nrow(actual), nrow(expected))
  for (column in names(expected))
    expect_equal(actual[[column]], expected[[column]], tolerance = 1e-12, info = column)
}

test_that("connection strengths distinguish cancellation from absent or negative-only links", {
  nodes <- .netSummaryNodes()
  mixed <- .netSummaryEdges()
  positive <- data.frame(from = c("A", "B"), to = c("B", "C"),
                          weight = c(.3, .7), absWeight = c(.3, .7))
  empty <- mixed[FALSE, , drop = FALSE]
  for (edges in list(mixed, positive, empty)) {
    actual <- .netSummaryFunction(".ln1NetCentralitySingle")(edges, nodes, .netSummaryOptions(edges))
    expected <- .netSummaryOracle(edges, nodes)
    expect_equal(names(actual), names(expected))
    .netSummaryExpectRows(actual, expected)
  }
  cancellation <- .netSummaryFunction(".ln1NetCentralitySingle")(mixed, nodes, .netSummaryOptions())
  expect_equal(cancellation$strengthOut[1L], 1.2)
  expect_equal(cancellation$degreeOut[1L], 0)
  expect_equal(cancellation$strengthIn[2L], 1.2)
  expect_equal(cancellation$degreeIn[2L], 0)
  expect_equal(cancellation$strengthOut[2L], .4)
  expect_equal(cancellation$degreeOut[2L], -.4)
  expect_equal(cancellation$strengthIn[3L], 1)
  expect_equal(cancellation$degreeIn[3L], -1)
  expect_equal(unlist(cancellation[4L, c("strengthOut", "degreeOut", "strengthIn", "degreeIn")],
                       use.names = FALSE), rep(0, 4L))
})

test_that("native connection summaries expose severity and clearly grouped metrics", {
  options <- .netSummaryOptions()
  result <- .netSummaryRun(options)
  expect_identical(result$status, "complete")
  expect_equal(result$results$centralityTableContainer$title, "Connection Summaries")
  table <- .netSummaryTable(result)
  expect_identical(table$status, "complete")
  expect_equal(table$title, "Time 1")
  .netSummaryExpectRows(.netSummaryRows(table), .netSummaryOracle(.netSummaryEdges()))
  fields <- table$schema$fields
  expect_equal(vapply(fields, `[[`, character(1), "name"),
               c("name", "severity", "strengthOut", "degreeOut", "strengthIn", "degreeIn"))
  expect_equal(vapply(fields, `[[`, character(1), "title"),
               c("Problem", "Severity", "Absolute strength", "Signed sum", "Absolute strength", "Signed sum"))
  expect_equal(vapply(fields[3:6], `[[`, character(1), "overTitle"),
               c("Outgoing", "Outgoing", "Incoming", "Incoming"))
  footnotes <- paste(vapply(table$footnotes, `[[`, character(1), "text"), collapse = " ")
  expect_match(footnotes, "[Aa]bsolute")
  expect_match(footnotes, "cancel")
  expect_match(footnotes, "[Ss]everity")
  expect_match(footnotes, "perceiv|perception")
  expect_match(footnotes, "benefit")
})

test_that("severity changes are displayed without changing connection metrics", {
  options <- .netSummaryOptions()
  first <- .netSummaryRun(options)
  changedSeverity <- c(0, 1, .4, .7)
  for (i in seq_along(options$problems))
    options$problems[[i]]$problemSeverity <- changedSeverity[i]
  second <- .netSummaryRun(options)
  expect_identical(first$status, "complete")
  expect_identical(second$status, "complete")
  firstRows <- .netSummaryRows(.netSummaryTable(first))
  secondRows <- .netSummaryRows(.netSummaryTable(second))
  expect_equal(secondRows$severity, changedSeverity)
  expect_equal(firstRows$severity, .netSummaryNodes()$strength)
  for (column in c("name", "strengthOut", "degreeOut", "strengthIn", "degreeIn"))
    expect_equal(secondRows[[column]], firstRows[[column]], info = column)
})

test_that("the existing centrality checkbox still controls connection-summary output", {
  options <- .netSummaryOptions()
  enabled <- .netSummaryRun(options)
  expect_false(is.null(.netSummaryTable(enabled)))
  for (flag in list(FALSE, NULL)) {
    options$connectionList[[1L]]$centrality <- flag
    result <- .netSummaryRun(options)
    expect_identical(result$status, "complete")
    expect_null(.netSummaryTable(result))
    edges <- .netSummaryTable(result, "edgeWeightTableContainer")
    expect_identical(edges$status, "complete")
    expect_equal(.netSummaryRows(edges)$weight, .netSummaryEdges()$weight)
  }
})

test_that("manual and all-connections inputs give the same connection summaries", {
  edges <- .netSummaryEdges()
  options <- .netSummaryOptions(edges)
  manual <- .netSummaryRun(options)
  nodes <- .netSummaryNodes()$name
  options$connectionList[[1L]]$allConnections <- TRUE
  options$connectionList[[1L]]$allConnectionStrengths <- lapply(nodes, function(from)
    list(value = from, targets = lapply(nodes, function(to) {
      selected <- edges$from == from & edges$to == to
      list(value = to, connectionStrength = sum(edges$weight[selected]))
    })))
  allMode <- .netSummaryRun(options)
  expect_identical(allMode$status, "complete")
  expect_equal(.netSummaryRows(.netSummaryTable(allMode)),
               .netSummaryRows(.netSummaryTable(manual)), tolerance = 1e-12)
  expect_length(.netSummaryTable(allMode, "edgeWeightTableContainer")$data, 12L)

  options$connectionList[[1L]]$allConnectionStrengths <- lapply(nodes, function(from)
    list(value = from, targets = lapply(nodes, function(to) list(value = to, connectionStrength = 0))))
  allZero <- .netSummaryRun(options)
  expect_identical(allZero$status, "complete")
  .netSummaryExpectRows(.netSummaryRows(.netSummaryTable(allZero)),
                        .netSummaryOracle(edges[FALSE, , drop = FALSE]))
  expect_length(.netSummaryTable(allZero, "edgeWeightTableContainer")$data, 12L)
  empty <- .netSummaryRun(.netSummaryOptions(edges[FALSE, , drop = FALSE]))
  expect_identical(empty$status, "complete")
  expect_equal(.netSummaryRows(.netSummaryTable(empty)), .netSummaryRows(.netSummaryTable(allZero)))
  expect_length(.netSummaryTable(empty, "edgeWeightTableContainer")$data, 0L)
})

test_that("unmarked and version-one caches rebuild the new connection-summary schema", {
  options <- .netSummaryOptions()
  expected <- .netSummaryOracle(.netSummaryEdges())
  originalUpgrade <- .netSummaryFunction(".ln1NetUpgradeState")
  for (oldVersion in list(NULL, 1L)) {
    recorded <- new.env(parent = emptyenv())
    result <- testthat::with_mocked_bindings({
      .netSummaryRun(options)
    }, .ln1NetUpgradeState = function(jaspResults) {
      # This callback runs inside the initialized native runAnalysis context.
      oldSummary <- expected[, c("name", "degreeIn", "degreeOut")]
      states <- jaspBase::createJaspContainer()
      states[["Time 1"]] <- jaspBase::createJaspState(oldSummary)
      jaspResults[["centralityContainer"]] <- states
      oldTable <- jaspBase::createJaspTable("Time 1")
      oldTable$addColumnInfo(name = "name", type = "string")
      oldTable$addColumnInfo(name = "degreeIn", type = "number")
      oldTable$addColumnInfo(name = "degreeOut", type = "number")
      oldTable$addRows(oldSummary)
      tables <- jaspBase::createJaspContainer(title = "Centrality")
      tables[["Time 1"]] <- oldTable
      jaspResults[["centralityTableContainer"]] <- tables
      if (is.null(oldVersion)) {
        jaspResults[["networkNodesVersion"]] <- NULL
      } else {
        jaspResults[["networkNodesVersion"]] <- jaspBase::createJaspState(oldVersion)
      }
      originalUpgrade(jaspResults)
      recorded$cleared <- is.null(jaspResults[["centralityContainer"]]) &&
        is.null(jaspResults[["centralityTableContainer"]])
      recorded$version <- jaspResults[["networkNodesVersion"]]$object
    }, .package = "jaspLearnN1")
    expect_true(recorded$cleared)
    expect_identical(recorded$version, 5L)
    expect_identical(result$status, "complete")
    expect_equal(result$results$centralityTableContainer$title, "Connection Summaries")
    .netSummaryExpectRows(.netSummaryRows(.netSummaryTable(result)), expected)
    expect_equal(vapply(.netSummaryTable(result)$schema$fields, `[[`, character(1), "name"), names(expected))
  }
})

# network-validation ----
.netValidationFunction <- function(name) getFromNamespace(name, "jaspLearnN1")

.netValidationEdge <- function(from = "A", to = "B", weight = .5) {
  list(connectionFrom = from, connectionTo = to, connectionStrength = weight)
}

.netValidationOptions <- function() {
  list(problems = list(list(problemName = "A", problemSeverity = .8),
                        list(problemName = "B", problemSeverity = 0),
                        list(problemName = "C", problemSeverity = 1)),
       connectionList = list(list(name = "Baseline", allConnections = FALSE,
         connections = list(.netValidationEdge()), allConnectionStrengths = list())))
}

.netValidate <- function(options) .netValidationFunction(".ln1NetValidateOptions")(options)

test_that("legacy Network ratings validate without changing names or canonical values", {
  options <- .netValidationOptions()
  options$problems[[1L]]$problemName <- " A & <B> "
  options$connectionList[[1L]]$connections[[1L]]$connectionFrom <- " A & <B> "
  original <- options
  expect_null(.netValidate(options))
  expect_identical(options, original)
  rated <- .netValidationFunction(".ln1NetSeverityRated")
  severity <- .netValidationFunction(".ln1NetSeverityValue")
  expect_true(all(vapply(options$problems, rated, logical(1))))
  expect_equal(vapply(options$problems, severity, numeric(1)), c(.8, 0, 1))
})

test_that("display scale maxima are whole numbers and never rescale stored ratings", {
  maximum <- .netValidationFunction(".ln1NetScaleMaximum")
  for (optionName in c("networkSeverityMaximum", "networkConnectionMaximum")) {
    expect_identical(maximum(list(), optionName), 1)
    for (value in c(1, 10, 100, 1000)) {
      options <- .netValidationOptions()
      options[[optionName]] <- value
      original <- options
      expect_equal(maximum(options, optionName), value)
      expect_null(.netValidate(options))
      expect_identical(options, original)
    }
    for (value in list(0, -1, .5, 1.5, 1001, Inf, -Inf, NA_real_, NaN,
                       "100", TRUE, numeric(), c(1, 2), 1 + 0i)) {
      options <- .netValidationOptions()
      options[[optionName]] <- value
      expect_error(.netValidate(options), "maximum.*whole number.*1.*1000")
    }
  }
})

test_that("problem and assessment names are nonblank and unique after trimming", {
  for (name in list(NULL, "", " \t\r\n", "\u00a0", NA_character_, 12, c("A", "B"))) {
    options <- .netValidationOptions()
    options$problems[[1L]]$problemName <- name
    expect_error(.netValidate(options), "nonblank name for problem 1", fixed = TRUE)
    options <- .netValidationOptions()
    options$connectionList[[1L]]$name <- name
    expect_error(.netValidate(options), "nonblank name for assessment 1", fixed = TRUE)
  }
  for (name in c("A", " A ", "\tA\n", "\u00a0A\u00a0")) {
    options <- .netValidationOptions()
    options$problems[[2L]]$problemName <- name
    expect_error(.netValidate(options), "Problem names must be unique", fixed = TRUE)
  }
  options <- .netValidationOptions()
  options$connectionList[[2L]] <- options$connectionList[[1L]]
  options$connectionList[[2L]]$name <- " Baseline "
  expect_error(.netValidate(options), "Assessment names must be unique", fixed = TRUE)
  options$connectionList[[2L]]$name <- "Follow-up"
  options$problems[[2L]]$problemName <- "a"
  expect_null(.netValidate(options))
})

test_that("the backend enforces the supported range of two to ten problems", {
  for (n in c(0L, 1L, 2L, 10L, 11L)) {
    options <- .netValidationOptions()
    options$problems <- lapply(seq_len(n), function(i)
      list(problemName = paste("Problem", i), problemSeverity = 0))
    if (n >= 2L && n <= 10L)
      expect_null(.netValidate(options))
    else
      expect_error(.netValidate(options), "between 2 and 10 problems", fixed = TRUE)
  }
})

test_that("unrated severity is missing rather than an entered zero", {
  rated <- .netValidationFunction(".ln1NetSeverityRated")
  severity <- .netValidationFunction(".ln1NetSeverityValue")
  options <- .netValidationOptions()
  options$problems[[1L]]$problemSeverityRated <- FALSE
  expect_false(rated(options$problems[[1L]]))
  expect_identical(severity(options$problems[[1L]]), NA_real_)
  options$problems[[1L]]$problemSeverity <- NULL
  expect_identical(severity(options$problems[[1L]]), NA_real_)
  expect_null(.netValidate(options))
  expect_identical(severity(options$problems[[2L]]), 0)
  options$problems[[1L]]$problemSeverityRated <- TRUE
  expect_error(.netValidate(options), "Enter a severity for problem 'A'", fixed = TRUE)

  for (flag in list(NA, 0, "false", logical(), c(TRUE, FALSE), NULL)) {
    options <- .netValidationOptions()
    options$problems[[1L]]["problemSeverityRated"] <- list(flag)
    expect_error(.netValidate(options), "Choose whether severity has been rated", fixed = TRUE)
  }
  for (value in list(-.1, 1.1, Inf, -Inf, NA_real_, NaN, "0.5", TRUE, c(.1, .2), .5 + 0i)) {
    for (flag in c(FALSE, TRUE)) {
      options <- .netValidationOptions()
      options$problems[[1L]]$problemSeverityRated <- flag
      options$problems[[1L]]$problemSeverity <- value
      expect_error(.netValidate(options), "Severity for problem 'A'.*finite value")
    }
  }
})

test_that("duplicate selected directed pairs are rejected even when their ratings are zero", {
  for (weight in list(.2, 0, NULL)) {
    options <- .netValidationOptions()
    options$connectionList[[1L]]$connections <- list(
      .netValidationEdge(weight = 0), .netValidationEdge(weight = weight))
    expect_error(.netValidate(options), "Baseline.*more than one connection from 'A' to 'B'")
  }
  options <- .netValidationOptions()
  options$connectionList[[1L]]$connections <- list(
    .netValidationEdge(), .netValidationEdge("B", "A", -.8))
  expect_null(.netValidate(options))
  # Duplicates are assessed independently in each assessment.
  options$connectionList[[2L]] <- options$connectionList[[1L]]
  options$connectionList[[2L]]$name <- "Follow-up"
  expect_null(.netValidate(options))
  # Existing readiness handles blank/unknown endpoints and self-links.
  for (edge in list(.netValidationEdge(to = ""), .netValidationEdge(to = "unknown"),
                    .netValidationEdge(to = "A"))) {
    options$connectionList[[1L]]$connections <- list(edge, edge)
    expect_null(.netValidate(options))
  }
})

test_that("active out-of-range ratings fail but incomplete ratings stay readiness concerns", {
  for (weight in c(-1, 0, 1)) {
    options <- .netValidationOptions()
    options$connectionList[[1L]]$connections[[1L]]$connectionStrength <- weight
    expect_null(.netValidate(options))
  }
  for (weight in c(-1.01, 1.01, 100)) {
    options <- .netValidationOptions()
    options$networkConnectionMaximum <- 100
    options$connectionList[[1L]]$connections[[1L]]$connectionStrength <- weight
    expect_error(.netValidate(options), "Baseline.*outside the selected connection scale")
  }
  for (weight in list(NULL, NA_real_, NaN, Inf, -Inf, "0.5", c(.1, .2), .5 + 0i)) {
    options <- .netValidationOptions()
    options$connectionList[[1L]]$connections[[1L]]$connectionStrength <- weight
    expect_null(.netValidate(options))
  }
  options <- .netValidationOptions()
  options$connectionList[[1L]]$allConnectionStrengths <- list(
    list(targets = list(list(connectionStrength = 0), list(connectionStrength = 9))))
  expect_null(.netValidate(options))
  options$connectionList[[1L]]$allConnections <- TRUE
  expect_error(.netValidate(options), "outside the selected connection scale", fixed = TRUE)
  options$connectionList[[1L]]$allConnectionStrengths <- lapply(1:3, function(i)
    list(targets = lapply(1:3, function(j) list(connectionStrength = if (i == j) Inf else 0))))
  options$connectionList[[1L]]$connections[[1L]]$connectionStrength <- 9
  expect_null(.netValidate(options))
  options$connectionList[[1L]]$allConnectionStrengths[[2L]]$targets[[3L]]$connectionStrength <- -1.1
  expect_error(.netValidate(options), "outside the selected connection scale", fixed = TRUE)
})

test_that("connection entry style accepts only the documented modes", {
  options <- .netValidationOptions()
  for (mode in c("signed", "magnitude")) {
    options$networkConnectionInput <- mode
    expect_null(.netValidate(options))
  }
  for (mode in list("", "absolute", "SIGNED", NA_character_, TRUE, c("signed", "magnitude"))) {
    options$networkConnectionInput <- mode
    expect_error(.netValidate(options), "Choose signed or magnitude entry", fixed = TRUE)
  }
})

test_that("native Network stops ambiguous identifiers before creating keyed results", {
  for (kind in c("problem", "assessment", "connection", "strength")) {
    options <- jaspTools::analysisOptions("Network")
    fixture <- .netValidationOptions()
    for (key in names(fixture)) options[[key]] <- fixture[[key]]
    for (i in seq_along(options$problems)) {
      options$problems[[i]]$value <- as.character(i)
      options$problems[[i]]$problemSeverityRated <- TRUE
    }
    options$enableIntroText <- FALSE
    options$networkSavePath <- ""
    options$networkExportSession <- "native-network-validation"
    options$connectionList[[1L]]$plotNetwork <- FALSE
    options$connectionList[[1L]]$centrality <- FALSE
    options$connectionList[[1L]]$edgeWeightTable <- FALSE
    options$connectionList[[1L]]$connections[[1L]]$value <- "1"
    if (kind == "problem") {
      options$problems[[2L]]$problemName <- " A "
      options$connectionList[[1L]]$connections[[1L]]$connectionTo <- "C"
      message <- "Problem names must be unique"
    } else if (kind == "assessment") {
      options$connectionList[[2L]] <- options$connectionList[[1L]]
      options$connectionList[[2L]]$name <- " Baseline "
      message <- "Assessment names must be unique"
    } else if (kind == "connection") {
      options$connectionList[[1L]]$connections[[2L]] <- .netValidationEdge(weight = 0)
      options$connectionList[[1L]]$connections[[2L]]$value <- "2"
      message <- "more than one connection"
    } else {
      options$connectionList[[1L]]$connections[[1L]]$connectionStrength <- 100
      # The form rejects this range before the backend can validate the raw options.
      expect_error(jaspTools::runAnalysis("Network", NULL, options, view = FALSE),
                   "connectionStrength: The value must be &#8805; -1 and &#8804; 1", fixed = TRUE)
      next
    }
    result <- jaspTools::runAnalysis("Network", NULL, options, view = FALSE)
    expect_identical(result$status, "validationError")
    expect_true(result$results$error)
    expect_match(result$results$errorMessage, message, fixed = TRUE)
  }
})

# network-zero-edges ----
# Zero ratings remain data, but must not become arrows in a network plot.
.netZeroFunction <- function(name) getFromNamespace(name, "jaspLearnN1")

.netZeroNodes <- function() {
  data.frame(name = c("A", "B", "C", "D"), strength = c(.8, .2, .5, .9))
}

.netZeroEdges <- function(zeroOnly = FALSE) {
  weights <- if (zeroOnly) rep(0, 4L) else c(.7, -.4, 0, -0)
  data.frame(from = c("A", "B", "C", "D"), to = c("B", "C", "A", "A"),
             weight = weights, absWeight = abs(weights))
}

.netZeroOptions <- function(edges, layout = "linear", allMode = FALSE) {
  options <- jaspTools::analysisOptions("Network")
  options$enableIntroText <- FALSE
  options$networkSavePath <- ""
  options$networkExportSession <- "native-network-zero-edges"
  options$plotLayout <- layout
  options$plotStrengthColor <- options$plotStrengthWidth <- TRUE
  options$plotStrengthAlpha <- FALSE
  options$plotSeverityFill <- options$plotSeveritySize <- TRUE
  options$plotSeverityAlpha <- FALSE
  nodes <- .netZeroNodes()
  options$problems <- lapply(seq_len(nrow(nodes)), function(i)
    list(value = as.character(i), problemName = nodes$name[i], problemSeverity = nodes$strength[i],
         problemSeverityRated = TRUE))
  connections <- lapply(seq_len(nrow(edges)), function(i)
    list(value = as.character(i), connectionFrom = edges$from[i], connectionTo = edges$to[i],
         connectionStrength = edges$weight[i]))
  strengths <- lapply(nodes$name, function(from)
    list(value = from, targets = lapply(nodes$name, function(to)
      list(value = to, connectionStrength = sum(edges$weight[edges$from == from & edges$to == to])))))
  options$connectionList <- list(list(name = "Time 1", connections = connections,
    allConnections = allMode, allConnectionStrengths = strengths,
    plotNetwork = TRUE, centrality = TRUE, edgeWeightTable = TRUE))
  options
}

.netZeroExpectedAllEdges <- function(edges) {
  names <- .netZeroNodes()$name
  do.call(rbind, lapply(names, function(from) {
    targets <- names[names != from]
    weights <- vapply(targets, function(to)
      sum(edges$weight[edges$from == from & edges$to == to]), numeric(1))
    data.frame(from = from, to = targets, weight = unname(weights), absWeight = abs(unname(weights)))
  }))
}

.netZeroOutput <- function(result, container) {
  result$results[[container]]$collection[[paste0(container, "_Time 1")]]
}

.netZeroRows <- function(table) {
  do.call(rbind, lapply(table$data, as.data.frame))
}

.netZeroRunExport <- function(options) {
  save <- .netZeroFunction(".ln1NetSaveNetwork")
  testthat::with_mocked_bindings({
    jaspTools::runAnalysis("Network", NULL, options, view = FALSE)
  }, .ln1NetSaveNetwork = function(jaspResults, options) {
    save(jaspResults, options)
    options$networkExportRequest <- !isTRUE(options$networkExportRequest)
    save(jaspResults, options)
  }, .package = "jaspLearnN1")
}

.netZeroExpectPlot <- function(plot, expectedEdges) {
  nodes <- .netZeroNodes()
  graph <- attr(plot$data, "graph")
  expect_equal(igraph::vcount(graph), nrow(nodes))
  expect_setequal(igraph::V(graph)$name, nodes$name)
  expect_equal(plot$data$strength[match(nodes$name, plot$data$name)], nodes$strength)
  expect_true(all(is.finite(plot$data$x) & is.finite(plot$data$y)))
  expect_equal(igraph::ecount(graph), nrow(expectedEdges))
  if (nrow(expectedEdges)) {
    endpoints <- igraph::ends(graph, igraph::E(graph), names = TRUE)
    actualPairs <- paste(endpoints[, 1L], endpoints[, 2L], sep = "->")
    expectedPairs <- paste(expectedEdges$from, expectedEdges$to, sep = "->")
    expect_setequal(actualPairs, expectedPairs)
    expect_identical(as.numeric(igraph::E(graph)$weight[match(expectedPairs, actualPairs)]),
                     as.numeric(expectedEdges$weight))
    expect_true(all(igraph::E(graph)$weight != 0))
  }

  built <- ggplot2::ggplot_build(plot)
  edgeLayers <- which(vapply(plot$layers, function(layer) inherits(layer$geom, "GeomEdgePath"), logical(1)))
  expect_length(edgeLayers, 1L)
  edgeData <- built$data[[edgeLayers]]
  # Checking the built geometry catches an invisible-looking but still drawn
  # zero edge. Merely checking color, width or alpha would miss that defect.
  expect_equal(length(unique(edgeData$group)), nrow(expectedEdges))
  if (!nrow(expectedEdges)) expect_equal(nrow(edgeData), 0L)
  pointLayers <- which(vapply(plot$layers, function(layer) inherits(layer$geom, "GeomPoint"), logical(1)))
  expect_length(pointLayers, 1L)
  expect_equal(nrow(built$data[[pointLayers]]), nrow(nodes))
  labelLayers <- Filter(function(layer) "label" %in% names(layer) && any(!is.na(layer$label)), built$data)
  expect_length(labelLayers, 1L)
  expect_setequal(labelLayers[[1L]]$label, nodes$name)
}

test_that("zero arrows are omitted independently of opacity, width and color settings", {
  styles <- list(c(color = TRUE, width = TRUE, alpha = FALSE),
                 c(color = FALSE, width = FALSE, alpha = FALSE),
                 c(color = TRUE, width = TRUE, alpha = TRUE),
                 c(color = FALSE, width = FALSE, alpha = TRUE))
  for (layout in c("linear", "sugiyama")) {
    for (zeroOnly in c(FALSE, TRUE)) {
      edges <- .netZeroEdges(zeroOnly)
      expected <- edges[edges$weight != 0, , drop = FALSE]
      for (style in styles) {
        options <- .netZeroOptions(edges, layout)
        options$plotStrengthColor <- unname(style[["color"]])
        options$plotStrengthWidth <- unname(style[["width"]])
        options$plotStrengthAlpha <- unname(style[["alpha"]])
        original <- edges
        plot <- .netZeroFunction(".ln1NetCreateNetworkPlotFill")(edges, .netZeroNodes(), options)
        .netZeroExpectPlot(plot, expected)
        expect_identical(edges, original)
      }
    }
  }
})

test_that("small nonzero ratings keep their arrows without an implicit threshold", {
  edges <- .netZeroEdges()
  edges$weight <- c(.Machine$double.eps, -.Machine$double.eps, 0, -0)
  edges$absWeight <- abs(edges$weight)
  expected <- edges[1:2, , drop = FALSE]
  for (layout in c("linear", "sugiyama")) {
    options <- .netZeroOptions(edges, layout)
    options$plotStrengthAlpha <- options$plotStrengthWidth <- options$plotStrengthColor <- FALSE
    plot <- .netZeroFunction(".ln1NetCreateNetworkPlotFill")(edges, .netZeroNodes(), options)
    .netZeroExpectPlot(plot, expected)
  }
})

test_that("native manual and all-mode plots omit zero arrows while retaining raw ratings and exports", {
  for (layout in c("linear", "sugiyama")) {
    for (allMode in c(FALSE, TRUE)) {
      for (zeroOnly in c(FALSE, TRUE)) {
        edges <- .netZeroEdges(zeroOnly)
        rawEdges <- if (allMode) .netZeroExpectedAllEdges(edges) else edges
        options <- .netZeroOptions(edges, layout, allMode)
        options$networkSavePath <- tempfile(fileext = ".csv")
        on.exit(unlink(options$networkSavePath), add = TRUE)
        result <- .netZeroRunExport(options)
        expect_identical(result$status, "complete")
        output <- .netZeroOutput(result, "networkPlotContainer")
        expect_identical(output$status, "complete")
        plot <- result$state$figures[[output$data]]$obj
        .netZeroExpectPlot(plot, rawEdges[rawEdges$weight != 0, , drop = FALSE])

        table <- .netZeroOutput(result, "edgeWeightTableContainer")
        expect_identical(table$status, "complete")
        rows <- .netZeroRows(table)
        expect_equal(rows$from, rawEdges$from)
        expect_equal(rows$to, rawEdges$to)
        expect_equal(rows$weight, rawEdges$weight, tolerance = 1e-14)
        expect_equal(sum(rows$weight == 0), sum(rawEdges$weight == 0))
        summaries <- .netZeroRows(.netZeroOutput(result, "centralityTableContainer"))
        expect_equal(summaries$name, .netZeroNodes()$name)
        expect_equal(summaries$severity, .netZeroNodes()$strength)
        expectedOut <- vapply(.netZeroNodes()$name,
          function(node) sum(rawEdges$weight[rawEdges$from == node]), numeric(1))
        expect_equal(summaries$degreeOut, unname(expectedOut), tolerance = 1e-14)

        expect_true(file.exists(options$networkSavePath))
        exported <- utils::read.csv(options$networkSavePath, colClasses = "character",
                                    na.strings = character())
        exportedEdges <- exported[exported$type == "edge", , drop = FALSE]
        expect_equal(exportedEdges$time, rep("Time 1", nrow(rawEdges)))
        expect_equal(exportedEdges$from, rawEdges$from)
        expect_equal(exportedEdges$to, rawEdges$to)
        expect_equal(as.numeric(exportedEdges$weight), rawEdges$weight, tolerance = 1e-14)
        expect_equal(exported$name[exported$type == "node"], .netZeroNodes()$name)
        # Explicit zero ratings are still edge records, not an unentered tab.
        expect_false(any(exported$type == "network"))
        unlink(options$networkSavePath)
      }
    }
  }
})

# network ----
# Tests for analysis "How Are Symptoms Connected?"

test_that("Network specification works", {
  options <- analysisOptions("Network")
  options$enableIntroText <- FALSE
  options$networkSavePath <- ""
  options$problems <- list(list(problemName = "A", problemSeverity = 0.8), list(problemName = "B",
      problemSeverity = 0.2), list(problemName = "C", problemSeverity = 0.5))
  options$connectionList <- list(list(connections = list(list(connectionFrom = "A", connectionTo = "B",
      connectionStrength = 0.5), list(connectionFrom = "A", connectionTo = "C",
      connectionStrength = -0.5), list(connectionFrom = "C", connectionTo = "B",
      connectionStrength = 0.5)), name = "Time 1", plotNetwork = TRUE,
      centrality = TRUE), list(connections = list(list(connectionFrom = "A",
      connectionTo = "B", connectionStrength = -0.5), list(connectionFrom = "A",
      connectionTo = "C", connectionStrength = 0.5), list(connectionFrom = "C",
      connectionTo = "B", connectionStrength = -0.5)), name = "Time 2",
      plotNetwork = TRUE, centrality = TRUE))
  # Distinct row identities preserve the problems and connections when QML binds the fixture.
  for (i in seq_along(options$problems)) {
    options$problems[[i]]$value <- as.character(i)
    options$problems[[i]]$problemSeverityRated <- TRUE
  }
  options$connectionList <- lapply(options$connectionList, function(occasion) {
    occasion$allConnections <- FALSE
    occasion$allConnectionStrengths <- list()
    occasion$edgeWeightTable <- FALSE
    for (i in seq_along(occasion$connections))
      occasion$connections[[i]]$value <- as.character(i)
    occasion
  })
  set.seed(1)
  dataset <- NULL
  results <- runAnalysis("Network", dataset, options)

  tableRows <- function(name) {
    table <- results$results$centralityTableContainer$collection[[paste0("centralityTableContainer_", name)]]
    do.call(rbind, lapply(table$data, as.data.frame))
  }
  first <- tableRows("Time 1")
  second <- tableRows("Time 2")
  # Preserve the original signed sums; the new columns make cancellation explicit.
  expect_equal(first$degreeIn, c(0, 1, -.5))
  expect_equal(first$degreeOut, c(0, 0, .5))
  expect_equal(second$degreeIn, c(0, -1, .5))
  expect_equal(second$degreeOut, c(0, 0, -.5))
  for (rows in list(first, second)) {
    expect_equal(rows$name, c("A", "B", "C"))
    expect_equal(rows$severity, c(.8, .2, .5))
    expect_equal(rows$strengthOut, c(1, 0, .5))
    expect_equal(rows$strengthIn, c(0, 1, .5))
  }

	plotName <- results[["results"]][["networkPlotContainer"]][["collection"]][["networkPlotContainer_Time 1"]][["data"]]
	testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
	jaspTools::expect_equal_plots(testPlot, "time-1")

	plotName <- results[["results"]][["networkPlotContainer"]][["collection"]][["networkPlotContainer_Time 2"]][["data"]]
	testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
	jaspTools::expect_equal_plots(testPlot, "time-2")
})
