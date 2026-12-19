test_that("readProgress returns the latest update of each progress function", {
  progressFile <- tempfile()
  on.exit(unlink(progressFile))
  expect_equal(readProgress(progressFile), list())

  sensitivity <- progressWriter(progressFile, "sensitivity")
  uncertainty <- progressWriter(progressFile, "uncertainty")
  sensitivity(value = 1)
  uncertainty(value = 0.25, detail = "\nWorking on subset 1 of 4")
  uncertainty(value = 0.5, detail = "\nWorking on subset 2 of 4")

  expected <- list(
    sensitivity = list(value = 1, detail = NULL),
    uncertainty = list(value = 0.5, detail = "Working on subset 2 of 4")
  )
  expect_equal(readProgress(progressFile), expected)

  # A line that is still being written is ignored
  cat("uncertainty", file = progressFile, append = TRUE)
  expect_equal(readProgress(progressFile), expected)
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
  expect_equal(readProgress(run$progressFile)$updateProgress$value, 1)
})

test_that("an error in a background analysis is returned as a message", {
  skip_if_not_installed("ospsuite")
  skip_on_ci()

  run <- startTestAnalysis(numberOfSamples = 3, parameterPath = "Not|A|Parameter")
  on.exit(run$process$kill())
  expect_true(waitFor(function() !run$process$is_alive()))
  expect_match(backgroundResult(run$process)$error, "Parameter with path Not|A|Parameter not found", fixed = TRUE)
})

test_that("a background analysis can be killed while it is running", {
  skip_if_not_installed("ospsuite")
  skip_on_ci()

  run <- startTestAnalysis(numberOfSamples = 100000)
  on.exit(run$process$kill())
  expect_true(waitFor(function() length(readProgress(run$progressFile)) > 0))
  expect_true(run$process$is_alive())

  run$process$kill()
  expect_false(run$process$is_alive())
  expect_match(backgroundResult(run$process)$error, "ended unexpectedly")
})
