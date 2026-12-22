test_that("readProgress returns the latest update of each progress function", {
  progressFile <- tempfile()
  on.exit(unlink(progressFile))
  expect_equal(readProgress(progressFile), list(latest = list(), offset = 0))

  sensitivity <- progressWriter(progressFile, "sensitivity")
  uncertainty <- progressWriter(progressFile, "uncertainty")
  sensitivity(value = 1)
  uncertainty(value = 0.25, detail = "\nWorking on subset 1 of 4")
  uncertainty(value = 0.5, detail = "\nWorking on subset 2 of 4")

  progress <- readProgress(progressFile)
  expect_equal(progress$latest, list(
    sensitivity = list(value = 1, detail = NULL),
    uncertainty = list(value = 0.5, detail = "Working on subset 2 of 4")
  ))
  expect_equal(progress$offset, file.size(progressFile))
})

test_that("readProgress reads only complete lines added since the previous call", {
  progressFile <- tempfile()
  on.exit(unlink(progressFile))
  update <- progressWriter(progressFile, "update")
  update(value = 0.25)
  first <- readProgress(progressFile)
  expect_equal(readProgress(progressFile, previous = first), first)

  # Lines that were already read are not read again
  writeBin(charToRaw(strrep("x", first$offset)), progressFile)
  update(value = 0.5)
  second <- readProgress(progressFile, previous = first)
  expect_equal(second$latest, list(update = list(value = 0.5, detail = NULL)))

  # A line that is still being written is left for the next call
  cat("update\t0.7", file = progressFile, append = TRUE)
  expect_equal(readProgress(progressFile, previous = second), second)
  cat("5\t\n", file = progressFile, append = TRUE)
  expect_equal(readProgress(progressFile, previous = second)$latest$update$value, 0.75)
})

startTestAnalysis <- function(numberOfSamples, parameterPath = "Aciclovir|Lipophilicity") {
  simPath <- system.file("extdata", "Aciclovir.pkml", package = "ospsuite")
  simulation <- ospsuite::loadSimulation(simPath)
  parameter <- SAParameter$new(simulation = simulation, path = "Aciclovir|Lipophilicity")
  parameter$path <- parameterPath
  output <- SAOutput$new(
    simulation = simulation,
    path = "Organism|PeripheralVenousBlood|Aciclovir|Plasma (Peripheral Venous Blood)"
  )
  output$addPKParameter(standardPKParameter = "C_max")

  startBackgroundAnalysis(
    analysis = "runMorris",
    arguments = list(parameters = list(parameter), outputs = list(output), numberOfSamples = numberOfSamples, runParallel = FALSE),
    simulationFile = simPath,
    progressArguments = "updateProgress"
  )
}

waitFor <- function(condition, timeout = 120) {
  start <- Sys.time()
  while (!condition() && difftime(Sys.time(), start, units = "secs") < timeout) {
    Sys.sleep(0.1)
  }
  condition()
}

test_that("a background analysis reports its progress and returns its results", {
  skip_if_not_installed("ospsuite")
  skip_on_ci()

  run <- startTestAnalysis(numberOfSamples = 3)
  on.exit(run$process$kill())
  expect_true(waitFor(function() !run$process$is_alive()))
  output <- capture.output(relayConsoleOutput(run$process))

  result <- backgroundResult(run$process)
  expect_null(result$error, info = paste(output, collapse = "\n"))
  expect_s3_class(result$output$Results, "data.frame")
  expect_equal(readProgress(run$progressFile)$latest$updateProgress$value, 1)
})

test_that("an error in a background analysis is returned as a message", {
  skip_if_not_installed("ospsuite")
  skip_on_ci()

  run <- startTestAnalysis(numberOfSamples = 3, parameterPath = "Not|A|Parameter")
  on.exit(run$process$kill())
  expect_true(waitFor(function() !run$process$is_alive()))
  expect_match(backgroundResult(run$process)$error, "Parameter with path Not|A|Parameter not found", fixed = TRUE)
})

test_that("runBackgroundJob returns the warnings raised by the analysis", {
  warningAnalysis <- function(simulation) {
    warning("first problem")
    warning("first problem")
    warning("second problem")
    list(Results = data.frame(x = 1))
  }
  job <- list(analysis = warningAnalysis, arguments = list(simulation = NULL), simulationFile = NULL)
  local_mocked_bindings(loadSimulation = function(...) NULL, .package = "ospsuite")

  expect_message(result <- runBackgroundJob(job), "first problem")
  expect_equal(result$warnings, c("first problem", "second problem"))
  expect_s3_class(result$output$Results, "data.frame")
})

test_that("a background analysis can be killed while it is running", {
  skip_if_not_installed("ospsuite")
  skip_on_ci()

  run <- startTestAnalysis(numberOfSamples = 100000)
  on.exit(run$process$kill())
  expect_true(waitFor(function() length(readProgress(run$progressFile)$latest) > 0))
  expect_true(run$process$is_alive())

  run$process$kill()
  expect_false(run$process$is_alive())
  expect_match(backgroundResult(run$process)$error, "ended unexpectedly")
})
