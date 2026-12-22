testConfiguration <- function() {
  list(
    simulation = list(file = "Aciclovir.pkml", ddiFile = NULL),
    parameters = list(
      list(
        path = "Aciclovir|Lipophilicity",
        displayName = "Lipo \u00b5 \"quoted\"",
        unit = "Log Units",
        distribution = list(type = "Uniform", minimum = -0.123456789012, maximum = NA_real_)
      ),
      list(
        path = "Organism|Liver|Volume",
        displayName = "",
        unit = "ml",
        distribution = list(type = "LogNormal", mean = 1500, CV = 0.3)
      )
    ),
    outputs = list(
      list(
        path = "Organism|PeripheralVenousBlood|Aciclovir|Plasma (Peripheral Venous Blood)",
        displayName = "Plasma",
        pkParameters = "AUC_tEnd"
      ),
      list(path = "Organism|VenousBlood|Plasma|Aciclovir", displayName = "Venous", pkParameters = character(0))
    ),
    analyses = list(
      localSensitivity = list(
        evaluateForAllParameters = TRUE,
        variationRange = 0.15,
        numberOfSensitivityAnalysisSteps = 3,
        sensitivityThreshold = 0,
        runUncertaintyAnalysis = FALSE,
        numberOfUncertaintyAnalysisSamples = 50,
        quantiles = "0.1, 0.9"
      ),
      sobol = list(numberOfSamples = 12),
      efast = list(numberOfResamples = NA_real_),
      morris = list(numberOfSamples = 7)
    )
  )
}

writeTestConfiguration <- function(configuration = testConfiguration(), env = parent.frame()) {
  file <- withr::local_tempfile(fileext = ".json", .local_envir = env)
  writeGuiConfiguration(configuration, file)
  return(file)
}

test_that("a configuration is unchanged after it is written and read", {
  expect_equal(readGuiConfiguration(writeTestConfiguration()), testConfiguration())
})

test_that("an empty configuration can be written and read", {
  configuration <- list(simulation = list(file = "a.pkml", ddiFile = "b.pkml"), parameters = list(), outputs = list(), analyses = list())
  expect_equal(readGuiConfiguration(writeTestConfiguration(configuration)), configuration)
})

test_that("files that are not a valid configuration are rejected", {
  file <- withr::local_tempfile(fileext = ".json")

  writeLines("<xml/>", file)
  expect_error(readGuiConfiguration(file), "not a valid JSON file")
  writeLines("[1, 2]", file)
  expect_error(readGuiConfiguration(file), "not a configuration saved by this app")

  json <- readLines(writeTestConfiguration(), encoding = "UTF-8")
  expectRejected <- function(pattern, replacement, message) {
    writeLines(sub(pattern, replacement, json), file, useBytes = TRUE)
    expect_error(readGuiConfiguration(file), message)
  }
  expectRejected("\"version\": 1", "\"version\": 1000", "newer version of the package")
  expectRejected("LogNormal", "Gamma", "'type' in parameter 'Organism|Liver|Volume'")
  expectRejected("1500", "\"many\"", "'mean' in parameter 'Organism|Liver|Volume'")
  expectRejected("AUC_tEnd", "unknown", "'pkParameters' in output")
  expectRejected("0.15", "\"wide\"", "'variationRange' in the settings of 'localSensitivity'")
})

test_that("tickSelectionTree ticks quantities and opens the nodes that contain them", {
  selectionTree <- guiSelectionTree(list(
    Organism = list(
      Liver = list(path = "Organism|Liver", Volume = list(path = "Organism|Liver|Volume")),
      Weight = list(path = "Organism|Weight")
    )
  ))
  tree <- tickSelectionTree(selectionTree, c("Organism|Liver", "Organism|Weight", "Missing"))$tree

  expect_true(attr(tree$Organism, "stopened"))
  expect_true(attr(tree$Organism$Liver, "stopened"))
  expect_true(attr(tree$Organism$Liver$Liver, "stselected"))
  expect_true(attr(tree$Organism$Weight, "stselected"))
  expect_null(attr(tree$Organism$Liver$Volume, "stselected"))
})

simulationUpload <- function() {
  list(name = "Aciclovir.pkml", datapath = system.file("extdata", "Aciclovir.pkml", package = "ospsuite"))
}

# The mock session does not contain the inputs of the analyses, which are always present in the browser
analysisInputValues <- function(analyses) {
  values <- lapply(names(guiAnalysisSettings), function(analysis) {
    stats::setNames(analyses[[analysis]][names(guiAnalysisSettings[[analysis]])], guiAnalysisSettings[[analysis]])
  })
  return(do.call(c, values))
}

test_that("the GUI saves the same settings that were loaded, before their forms are shown", {
  configuration <- testConfiguration()
  file <- writeTestConfiguration(configuration)
  suppressWarnings(shiny::testServer(guiServer, {
    session$setInputs(selectPKML = simulationUpload(), selectConfiguration = list(name = "configuration.json", datapath = file), loadPKML = 1)

    expect_equal(parameterPaths(), c("Aciclovir|Lipophilicity", "Organism|Liver|Volume"))
    expect_equal(maxStep(), 4)
    do.call(session$setInputs, analysisInputValues(configuration$analyses))
    expect_equal(readGuiConfiguration(output$saveConfiguration), configuration)

    # The restored settings are also used by an analysis
    expect_error(buildParameterList(), "all distribution values must be numbers")
    session$setInputs(parArg_k1_Uniform_maximum = 2)
    parameters <- buildParameterList()
    expect_equal(parameters[[2]]$displayName, "Organism|Liver|Volume")
    expect_equal(parameters[[2]]$unit, "ml")
    expect_equal(parameters[[2]]$distribution$CV, 0.3)
    expect_named(buildOutputList(), configuration$outputs[[1]]$path)
  }))
})

test_that("the GUI leaves out what is not in the simulation", {
  configuration <- testConfiguration()
  configuration$parameters[[1]]$path <- "Aciclovir|Missing"
  configuration$parameters[[2]]$unit <- "kg"
  configuration$outputs[[1]]$path <- "Organism|Missing"
  file <- writeTestConfiguration(configuration)
  suppressWarnings(shiny::testServer(guiServer, {
    session$setInputs(selectPKML = simulationUpload(), selectConfiguration = list(name = "configuration.json", datapath = file), loadPKML = 1)
    expect_length(parameterPaths(), 0)
    expect_equal(outputPaths(), "Organism|VenousBlood|Plasma|Aciclovir")
  }))
})

dependentParametersConfiguration <- function(dependentPath) {
  configuration <- testConfiguration()
  configuration$parameters <- lapply(
    c("Aciclovir|Fraction unbound (plasma, reference value)", dependentPath),
    function(path) {
      unit <- if (path == "Aciclovir|Molecular weight") "g/mol" else "Unitless"
      list(path = path, displayName = "", unit = unit, distribution = list(type = "LogUniform", minimum = 0.5, maximum = 0.6))
    }
  )
  configuration$analyses$morris$numberOfSamples <- 1
  return(configuration)
}

test_that("the GUI asks for confirmation before sampling parameters that depend on each other", {
  skip_if_not_installed("ospsuite")
  skip_on_ci()

  file <- writeTestConfiguration(dependentParametersConfiguration("Aciclovir|Partition coefficient (blood cells/plasma)"))
  suppressWarnings(shiny::testServer(guiServer, {
    session$setInputs(selectPKML = simulationUpload(), selectConfiguration = list(name = "configuration.json", datapath = file), loadPKML = 1)
    do.call(session$setInputs, analysisInputValues(testConfiguration()$analyses))
    session$setInputs(numberOfSamplesMorris = 1)
    # Variables of the server that are assigned after the test has started are read from the server itself
    serverValue <- function(name) get(name, envir = environment(startAnalysis))

    # Nothing is started before the user has confirmed
    session$setInputs(startMorris = 1)
    expect_null(serverValue("currentRun"))
    expect_equal(serverValue("pendingAnalysis")$method, "morris")
    expect_match(serverValue("pendingAnalysis")$acknowledgedWarnings, "'Aciclovir|Fraction unbound (plasma, reference value)' -> 'Aciclovir|Partition coefficient (blood cells/plasma)'", fixed = TRUE)

    session$setInputs(confirmPendingAnalysis = 1)
    expect_null(serverValue("pendingAnalysis"))
    expect_equal(serverValue("currentRun")$method, "morris")
    expect_equal(serverValue("currentRun")$acknowledgedWarnings, sampledParameterDependenciesMessage(data.frame(
      upstream = "Aciclovir|Fraction unbound (plasma, reference value)",
      dependent = "Aciclovir|Partition coefficient (blood cells/plasma)"
    )))

    # The analysis raises the warning that was confirmed, which is then not shown again
    while (serverValue("currentRun")$process$is_alive()) {
      Sys.sleep(0.2)
    }
    result <- backgroundResult(serverValue("currentRun")$process)
    expect_null(result$error)
    expect_length(setdiff(result$warnings, serverValue("currentRun")$acknowledgedWarnings), 0)
    expect_length(result$warnings, 1)
    cleanUp()
  }))
})

test_that("the GUI starts a sampling analysis of independent parameters without confirmation", {
  skip_if_not_installed("ospsuite")
  skip_on_ci()

  file <- writeTestConfiguration(dependentParametersConfiguration("Aciclovir|Molecular weight"))
  suppressWarnings(shiny::testServer(guiServer, {
    session$setInputs(selectPKML = simulationUpload(), selectConfiguration = list(name = "configuration.json", datapath = file), loadPKML = 1)
    do.call(session$setInputs, analysisInputValues(testConfiguration()$analyses))
    session$setInputs(numberOfSamplesMorris = 1)
    # Variables of the server that are assigned after the test has started are read from the server itself
    serverValue <- function(name) get(name, envir = environment(startAnalysis))

    session$setInputs(startMorris = 1)
    expect_null(serverValue("pendingAnalysis"))
    expect_equal(serverValue("currentRun")$method, "morris")
    cleanUp()
  }))
})

test_that("guiVariationBounds varies a value by a percentage", {
  expect_equal(guiVariationBounds("Uniform", 2, 25), list(minimum = 1.5, maximum = 2.5))
  expect_equal(guiVariationBounds("Uniform", -2, 25), list(minimum = -2.5, maximum = -1.5))
  expect_equal(guiVariationBounds("LogUniform", 2, 25), list(minimum = 1.6, maximum = 2.5))
})

test_that("a configuration keeps the variation of a distribution", {
  configuration <- testConfiguration()
  configuration$parameters[[1]]$distribution$variation <- 15
  expect_equal(readGuiConfiguration(writeTestConfiguration(configuration)), configuration)
})

test_that("a newly selected parameter gets the log-uniform distribution of the local sensitivity analysis", {
  skip_if_not_installed("ospsuite")

  suppressWarnings(shiny::testServer(guiServer, {
    session$setInputs(selectPKML = simulationUpload(), loadPKML = 1)

    volume <- parameterDefaults("Organism|Liver|Volume")$value
    expect_equal(
      parameterSettings("Organism|Liver|Volume")$distribution,
      list(type = "LogUniform", minimum = volume / (1 + guiDefaultVariationRange), maximum = volume * (1 + guiDefaultVariationRange), variation = 100 * guiDefaultVariationRange)
    )

    # A log-uniform distribution needs a positive value
    lipophilicity <- parameterDefaults("Aciclovir|Lipophilicity")$value
    expect_lt(lipophilicity, 0)
    expect_equal(
      parameterSettings("Aciclovir|Lipophilicity")$distribution,
      list(type = "Uniform", minimum = 1.2 * lipophilicity, maximum = 0.8 * lipophilicity, variation = 20)
    )
  }))
})

test_that("the bounds of a distribution are set by whichever was entered last, its variation or a bound", {
  skip_if_not_installed("ospsuite")
  # Values that the server shows in numeric inputs, named after the inputs
  shown <- list()
  local_mocked_bindings(updateNumericInput = function(session, inputId, value, ...) shown[[inputId]] <<- value)

  suppressWarnings(shiny::testServer(guiServer, {
    path <- "Organism|Liver|Volume"
    session$setInputs(selectPKML = simulationUpload(), loadPKML = 1)
    parameterPaths(path)
    session$flushReact()

    key <- pathKey(path)
    id <- function(argument, type = "LogUniform") parameterArgumentId(key, type, argument)
    setInput <- function(id, value) do.call(session$setInputs, stats::setNames(list(value), id))
    distribution <- function() parameterSettings(path)$distribution
    volume <- parameterDefaults(path)$value

    # A variation sets the bounds and shows them rounded
    setInput(id("variation"), 50)
    expect_equal(distribution(), list(type = "LogUniform", minimum = volume / 1.5, maximum = volume * 1.5, variation = 50))
    expect_identical(shown[[id("minimum")]], signif(volume / 1.5, 6))
    expect_identical(shown[[id("maximum")]], signif(volume * 1.5, 6))

    # The variation is of the nominal value in the unit of the bounds
    setInput(parameterUnitId(key), "ml")
    ml <- 1000 * volume
    expect_equal(distribution(), list(type = "LogUniform", minimum = ml / 1.5, maximum = ml * 1.5, variation = 50))
    expect_identical(shown[[id("maximum")]], signif(ml * 1.5, 6))

    # The bounds that come back from the browser keep the variation
    setInput(id("minimum"), shown[[id("minimum")]])
    setInput(id("maximum"), shown[[id("maximum")]])
    expect_null(shown[[id("variation")]])
    expect_equal(distribution(), list(type = "LogUniform", minimum = ml / 1.5, maximum = ml * 1.5, variation = 50))

    # An entered bound overrides the variation and clears it, also before the browser sends the cleared variation
    setInput(id("minimum"), 500)
    expect_equal(shown[[id("variation")]], "")
    expect_equal(distribution(), list(type = "LogUniform", minimum = 500, maximum = signif(ml * 1.5, 6)))
    setInput(id("variation"), NA)
    expect_equal(distribution(), list(type = "LogUniform", minimum = 500, maximum = signif(ml * 1.5, 6)))

    # A variation entered after the bounds overrides them
    setInput(id("variation"), 10)
    expect_equal(distribution(), list(type = "LogUniform", minimum = ml / 1.1, maximum = ml * 1.1, variation = 10))

    # A uniform distribution adds and subtracts the variation
    setInput(parameterTypeId(key), "Uniform")
    setInput(id("variation", "Uniform"), 25)
    expect_equal(distribution(), list(type = "Uniform", minimum = 0.75 * ml, maximum = 1.25 * ml, variation = 25))

    setInput(id("variation", "Uniform"), 0)
    expect_error(buildParameterList(), "the variation must be a positive percentage")
  }))
})

test_that("a variation in a loaded configuration sets the bounds", {
  skip_if_not_installed("ospsuite")
  configuration <- testConfiguration()
  configuration$parameters[[2]]$distribution <- list(type = "LogUniform", minimum = 1, maximum = 2, variation = 30)
  file <- writeTestConfiguration(configuration)

  suppressWarnings(shiny::testServer(guiServer, {
    session$setInputs(selectPKML = simulationUpload(), selectConfiguration = list(name = "configuration.json", datapath = file), loadPKML = 1)

    ml <- 1000 * parameterDefaults("Organism|Liver|Volume")$value
    expect_equal(parameterSettings("Organism|Liver|Volume")$distribution, list(type = "LogUniform", minimum = ml / 1.3, maximum = ml * 1.3, variation = 30))
    # Bounds saved without a variation were entered by the user
    expect_equal(parameterSettings("Aciclovir|Lipophilicity")$distribution, configuration$parameters[[1]]$distribution)
  }))
})
