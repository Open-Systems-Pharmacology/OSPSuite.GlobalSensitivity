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
