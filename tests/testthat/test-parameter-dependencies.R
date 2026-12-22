test_that("valuesDiffer compares with a relative tolerance and handles missing values", {
  expect_false(valuesDiffer(1, 1 + 1e-12))
  expect_true(valuesDiffer(1, 1.01))
  expect_false(valuesDiffer(0, 0))
  expect_false(valuesDiffer(NaN, NaN))
  expect_true(valuesDiffer(NaN, 1))
  expect_equal(valuesDiffer(c(1, 2), c(1, 3)), c(FALSE, TRUE))
  expect_false(valuesDiffer(1, 1 + 1e-7, tolerance = 1e-6))
})

test_that("getParameterLayers puts all parameters in one layer when there are no dependencies", {
  expect_equal(getParameterLayers(c("a", "b", "c")), list(c("a", "b", "c")))
  expect_equal(getParameterLayers(character(0)), list())
})

test_that("getParameterLayers never puts a parameter in the layer of a parameter on which it depends", {
  # a -> b -> c (with the transitive a -> c), d independent, e outside the list
  dependencies <- data.frame(
    upstream = c("a", "a", "b", "e"),
    dependent = c("b", "c", "c", "a"),
    stringsAsFactors = FALSE
  )
  layers <- getParameterLayers(c("a", "b", "c", "d"), dependencies)

  expect_equal(layers, list(c("c", "d"), "b", "a"))
})

test_that("getParameterLayers stops on circular dependencies", {
  dependencies <- data.frame(upstream = c("a", "b"), dependent = c("b", "a"), stringsAsFactors = FALSE)
  expect_error(getParameterLayers(c("a", "b"), dependencies), "circular")
})

test_that("warnOverriddenDependentParameters only warns for overridden parameters with an analyzed upstream parameter", {
  dependencies <- data.frame(upstream = "a", dependent = "b", stringsAsFactors = FALSE)
  expect_warning(warnOverriddenDependentParameters("b", dependencies), "'a'")
  expect_no_warning(warnOverriddenDependentParameters("c", dependencies))
  expect_no_warning(warnOverriddenDependentParameters(character(0), dependencies))
})

# A formula parameter and a constant parameter on which it depends
upstreamPath <- "Aciclovir|Fraction unbound (plasma, reference value)"
dependentPath <- "Aciclovir|Partition coefficient (blood cells/plasma)"
aciclovirOutputPath <- "Organism|PeripheralVenousBlood|Aciclovir|Plasma (Peripheral Venous Blood)"

loadAciclovir <- function() {
  ospsuite::loadSimulation(system.file("extdata", "Aciclovir.pkml", package = "ospsuite"), loadFromCache = FALSE)
}

test_that("findParameterDependencies finds formula dependencies and leaves the simulation unchanged", {
  skip_if_not_installed("ospsuite")
  skip_on_ci()

  simulation <- loadAciclovir()
  paths <- c(upstreamPath, dependentPath, "Aciclovir|Molecular weight")
  statesBefore <- getParameterStates(simulation, paths)
  expect_true(statesBefore[[dependentPath]]$followsFormula)
  expect_false(statesBefore[[upstreamPath]]$followsFormula)

  dependencies <- findParameterDependencies(simulation, paths)

  expect_equal(dependencies$upstream, upstreamPath)
  expect_equal(dependencies$dependent, dependentPath)
  expect_equal(getParameterStates(simulation, paths), statesBefore)
})

test_that("applyParameterMedians leaves formula parameters at their formula value on their formula", {
  skip_if_not_installed("ospsuite")
  skip_on_ci()

  simulation <- loadAciclovir()
  paths <- c(upstreamPath, dependentPath)
  parameters <- lapply(paths, function(path) SAParameter$new(simulation = simulation, path = path))
  names(parameters) <- paths
  states <- getParameterStates(simulation, paths)

  settings <- applyParameterMedians(simulation, parameters, states)
  expect_equal(settings$formulaParameterPaths, dependentPath)
  expect_equal(settings$overriddenParameterPaths, character(0))
  expect_true(followsFormula(ospsuite::getParameter(dependentPath, simulation)))

  # A median that differs from the formula value is a deliberate override
  nominalValue <- parameters[[dependentPath]]$distribution$quantilesToSample(quantiles = 0.5)
  parameters[[dependentPath]]$distribution <- distribution$LogUniform(minimum = nominalValue, maximum = 4 * nominalValue)
  settings <- applyParameterMedians(simulation, parameters, states)
  expect_equal(settings$formulaParameterPaths, character(0))
  expect_equal(settings$overriddenParameterPaths, dependentPath)
  expect_false(followsFormula(ospsuite::getParameter(dependentPath, simulation)))

  restoreParameterStates(simulation, states)
  expect_equal(getParameterStates(simulation, paths), states)
})

test_that("runSU captures the effect of a parameter through a dependent parameter that is analyzed as well", {
  skip_if_not_installed("ospsuite")
  skip_on_ci()

  runSensitivity <- function(paths) {
    simulation <- loadAciclovir()
    parameters <- lapply(paths, function(path) SAParameter$new(simulation = simulation, path = path))
    output <- SAOutput$new(simulation = simulation, path = aciclovirOutputPath)
    output$addPKParameter(standardPKParameter = "C_max")
    statesBefore <- getParameterStates(simulation, paths)
    results <- suppressWarnings(runSU(
      simulation = simulation,
      customParameters = parameters,
      outputs = list(output),
      runUncertaintyAnalysis = FALSE,
      sensitivityThreshold = 0,
      runParallel = FALSE
    ))$Results
    # The simulation is restored, with formula parameters back on their formula
    expect_equal(getParameterStates(simulation, paths), statesBefore)
    stats::setNames(results$Sensitivity, results$Parameter)
  }

  upstreamAlone <- runSensitivity(upstreamPath)
  both <- runSensitivity(c(upstreamPath, dependentPath))

  expect_equal(both[[upstreamPath]], upstreamAlone[[upstreamPath]], tolerance = 1e-3)
  # The dependent formula parameter is still analyzed itself
  expect_true(is.finite(both[[dependentPath]]))
  expect_gt(abs(both[[dependentPath]]), 0)
})

test_that("warnIndependentlySampledDependentParameters names each upstream and dependent parameter", {
  skip_if_not_installed("ospsuite")
  skip_on_ci()

  simulation <- loadAciclovir()
  paths <- c(upstreamPath, dependentPath)
  statesBefore <- getParameterStates(simulation, paths)

  expect_warning(
    dependencies <- warnIndependentlySampledDependentParameters(paths, simulation),
    paste0("'", upstreamPath, "' -> '", dependentPath, "'"),
    fixed = TRUE
  )
  expect_equal(dependencies$upstream, upstreamPath)
  expect_equal(dependencies$dependent, dependentPath)
  expect_equal(getParameterStates(simulation, paths), statesBefore)

  expect_no_warning(warnIndependentlySampledDependentParameters(c(upstreamPath, "Aciclovir|Molecular weight"), simulation))
})

test_that("runMorris warns about dependent parameters and still returns results", {
  skip_if_not_installed("ospsuite")
  skip_on_ci()

  simulation <- loadAciclovir()
  paths <- c(upstreamPath, dependentPath)
  parameters <- lapply(paths, function(path) SAParameter$new(simulation = simulation, path = path))
  output <- SAOutput$new(simulation = simulation, path = aciclovirOutputPath)
  output$addPKParameter(standardPKParameter = "C_max")

  expect_warning(
    results <- runMorris(
      simulation = simulation,
      parameters = parameters,
      outputs = list(output),
      numberOfSamples = 2,
      runParallel = FALSE
    ),
    "sampled independently"
  )
  expect_s3_class(results$Results, "data.frame")
})
