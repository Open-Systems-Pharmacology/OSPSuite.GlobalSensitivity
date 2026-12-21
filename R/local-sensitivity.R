#' @title getLocalSensitivity
#' @description Function to run local sensitivity analysis
#' @param simulation PKML simulation object.
#' @param DDIsimulation DDI PKML simulation object.
#' @param parameterPaths Paths of PKML simulation parameters to be analyzed\.
#' @param outputs List of `SAOutput` objects.
#' @param variationRange Variation range for sensitivity analysis.
#' @param numberOfSteps Number of points to evaluate model within the `variationRange`.
#' @param runParallel  Logical value.  Sensitivity analysis computation is run in parallel when `TRUE`.
#' @param updateProgress Logical value.  Updates shiny app GUI with sensitivity analysis progress when `TRUE`.
#' @param parameterLayers List of character vectors that split the `parameterPaths` into groups in which no parameter
#' depends on another, as returned by `getParameterLayers`.  One sensitivity analysis is run per group.  By default,
#' all parameters are analyzed together.
#' @param formulaParameterPaths Paths of the parameters in `parameterPaths` that are computed by a formula in the
#' `simulation`.  They are held fixed at their current value only while the group to which they belong is analyzed, so
#' that they respond to the perturbation of the parameters on which they depend.
#' @param DDIformulaParameterPaths As `formulaParameterPaths`, for the `DDIsimulation`.
#' @return description
#' @keywords internal
getLocalSensitivity <- function(simulation,
                                DDIsimulation = NULL,
                                parameterPaths,
                                outputs,
                                variationRange = 0.1,
                                numberOfSteps = 2,
                                runParallel = TRUE,
                                updateProgress = NULL,
                                parameterLayers = NULL,
                                formulaParameterPaths = NULL,
                                DDIformulaParameterPaths = NULL) {
  print("Running sensitivity analysis")

  if (is.null(parameterPaths)) {
    stop("No model parameters have been selected for local sensitivity analysis.")
  }

  if (is.null(outputs)) {
    stop("No model outputs have been selected for local sensitivity analysis.")
  }

  parameterLayers <- parameterLayers %||% list(parameterPaths)
  error(
    !setequal(unlist(parameterLayers), parameterPaths) || anyDuplicated(unlist(parameterLayers)) > 0,
    "Argument 'parameterLayers' must contain each of the 'parameterPaths' exactly once."
  )

  # One sensitivity analysis per layer.  The sensitivity analysis only varies
  # parameters with a fixed value, so the formula parameters of the layer are
  # fixed for the run and put back on their formula afterwards.
  runLayers <- function(sim, formulaPaths) {
    results <- list()
    for (layerPaths in parameterLayers) {
      layerResults <- runSensitivityAnalysisLayer(sim, layerPaths, intersect(layerPaths, formulaPaths), numberOfSteps, variationRange)
      for (parameterPath in layerPaths) {
        results[[parameterPath]] <- layerResults
      }
    }
    return(results)
  }

  saresList <- runLayers(simulation, formulaParameterPaths)

  if (!is.null(DDIsimulation)) {
    DDIsaresList <- runLayers(DDIsimulation, DDIformulaParameterPaths)
  }


  if (!is.character(names(outputs))) {
    names(outputs) <- sapply(outputs, function(op) {
      op$path
    })
  }

  sensitivityDataframe <- NULL
  for (parameterPath in parameterPaths) {
    for (outPth in names(outputs)) {
      for (pk in outputs[[outPth]]$pkParameterList) {
        sensitivityValue <- saresList[[parameterPath]]$pkParameterSensitivityValueFor(
          pkParameterName = pk,
          parameterPath = parameterPath,
          outputPath = outPth
        )
        if (!is.null(DDIsimulation)) {
          DDIsensitivityValue <- DDIsaresList[[parameterPath]]$pkParameterSensitivityValueFor(
            pkParameterName = pk,
            parameterPath = parameterPath,
            outputPath = outPth
          )
        }



        sensitivityDataframe <- rbind.data.frame(
          sensitivityDataframe,
          data.frame(
            parameterPath = parameterPath,
            outputPath = outPth,
            pkParameter = pk,
            sensitivity = sensitivityValue,
            SensitivityClass = getSensitivityClass(sensitivityValue)
          )
        )

        if (!is.null(DDIsimulation)) {
          sensitivityDataframe <- rbind.data.frame(
            sensitivityDataframe,
            data.frame(
              parameterPath = parameterPath,
              outputPath = outPth,
              pkParameter = paste0(pk, "-DDI-ratio"),
              sensitivity = DDIsensitivityValue - sensitivityValue,
              SensitivityClass = getSensitivityClass(DDIsensitivityValue - sensitivityValue)
            )
          )
        }
      }
    }
  }

  if (is.function(updateProgress)) {
    updateProgress(value = 1)
  }

  return(sensitivityDataframe)
}

#' @title runSensitivityAnalysisLayer
#' @description Run a sensitivity analysis for a group of parameters of which none depends on another.
#' @param simulation PKML simulation object.
#' @param parameterPaths Paths of the parameters to be analyzed.
#' @param formulaParameterPaths Paths of the parameters in `parameterPaths` that are computed by a formula.  They are
#' fixed at their current value for the analysis and put back on their formula afterwards.
#' @param numberOfSteps Number of points to evaluate model within the `variationRange`.
#' @param variationRange Variation range for sensitivity analysis.
#' @return An `ospsuite` `SensitivityAnalysisResults` object.
#' @keywords internal
runSensitivityAnalysisLayer <- function(simulation, parameterPaths, formulaParameterPaths, numberOfSteps, variationRange) {
  if (length(formulaParameterPaths) > 0) {
    states <- getParameterStates(simulation, formulaParameterPaths)
    on.exit(restoreParameterStates(simulation, states), add = TRUE)
    ospsuite::setParameterValuesByPath(
      simulation = simulation,
      parameterPaths = formulaParameterPaths,
      values = unname(vapply(states, function(state) state$value, numeric(1)))
    )
  }

  sa <- ospsuite::SensitivityAnalysis$new(
    simulation = simulation,
    parameterPaths = parameterPaths,
    numberOfSteps = numberOfSteps,
    variationRange = variationRange
  )

  return(ospsuite::runSensitivityAnalysis(sensitivityAnalysis = sa))
}
