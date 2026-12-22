#' @title valuesDiffer
#' @description Element-wise comparison of two numeric vectors with a relative tolerance.
#' Two missing values are equal; a missing and a non-missing value differ.
#' @param x Numeric vector.
#' @param y Numeric vector of the same length as `x`.
#' @param tolerance Relative tolerance below which two values are considered equal.
#' @return Logical vector, `TRUE` where `x` and `y` differ.
#' @keywords internal
valuesDiffer <- function(x, y, tolerance = 1e-9) {
  bothMissing <- is.na(x) & is.na(y)
  oneMissing <- xor(is.na(x), is.na(y))
  scale <- pmax(abs(x), abs(y))
  different <- abs(x - y) > tolerance * scale
  different[is.na(different)] <- FALSE
  return(!bothMissing & (oneMissing | different))
}

#' @title followsFormula
#' @description Checks whether the value of a parameter is currently computed by the simulation
#' (from an explicit formula, a table or a distribution) rather than stored as a constant.
#' Writing a value to such a parameter replaces its formula by that value, so the parameter
#' no longer responds to changes in the parameters on which it depends.
#' @param ospParameter An `ospsuite` `Parameter` object.
#' @return `TRUE` if the parameter value is computed by the simulation.
#' @keywords internal
followsFormula <- function(ospParameter) {
  !isTRUE(ospParameter$isFixedValue) && !isTRUE(ospParameter$formula$isConstant)
}

#' @title getParameterStates
#' @description Record the value of parameters of a simulation and whether each of them follows its formula,
#' so that the simulation can be restored with `restoreParameterStates`.
#' @param simulation PKML simulation object.
#' @param parameterPaths Paths of the parameters in the `simulation`.
#' @return A list, named by parameter path, of lists with elements `value`, `isFixedValue` and `followsFormula`.
#' @keywords internal
getParameterStates <- function(simulation, parameterPaths) {
  states <- lapply(parameterPaths, function(path) {
    ospParameter <- ospsuite::getParameter(path = path, container = simulation)
    list(
      value = ospParameter$value,
      isFixedValue = isTRUE(ospParameter$isFixedValue),
      followsFormula = followsFormula(ospParameter)
    )
  })
  names(states) <- parameterPaths
  return(states)
}

#' @title restoreParameterStates
#' @description Restore the parameters of a simulation to the states recorded by `getParameterStates`.
#' Parameters that followed their formula follow it again; all other parameters get their recorded value.
#' @param simulation PKML simulation object.
#' @param states Output of `getParameterStates` for the `simulation`.
#' @return `NULL`, invisibly.
#' @keywords internal
restoreParameterStates <- function(simulation, states) {
  ospParameters <- lapply(names(states), function(path) {
    ospsuite::getParameter(path = path, container = simulation)
  })
  names(ospParameters) <- names(states)

  # Re-attach all formulas first, so that the values compared below are not
  # affected by another parameter that is still to be restored.
  for (path in names(states)) {
    if (!states[[path]]$isFixedValue && isTRUE(ospParameters[[path]]$isFixedValue)) {
      ospParameters[[path]]$isFixedValue <- FALSE
    }
  }
  for (path in names(states)) {
    if (states[[path]]$followsFormula) {
      next
    }
    if (valuesDiffer(ospParameters[[path]]$value, states[[path]]$value, tolerance = 0)) {
      ospParameters[[path]]$value <- states[[path]]$value
    }
  }
  return(invisible(NULL))
}

#' @title findParameterDependencies
#' @description Find which parameters of a simulation depend, directly or through other parameters,
#' on which other parameters.  Each parameter in `parameterPaths` is perturbed in turn and the parameters
#' in `dependentPaths` whose value changes are recorded.  The simulation is left unchanged.
#' A dependency that has no effect on the value of the dependent parameter at the current parameter
#' values, for both an increase and a decrease of the upstream parameter, is not detected.
#' @param simulation PKML simulation object.
#' @param parameterPaths Paths of the candidate upstream parameters.
#' @param dependentPaths Paths of the candidate dependent parameters.
#' @param perturbationFactors Factors by which each upstream parameter is multiplied.
#' @return A data frame with the columns `upstream` and `dependent`, one row per dependency.
#' @keywords internal
findParameterDependencies <- function(simulation,
                                      parameterPaths,
                                      dependentPaths = parameterPaths,
                                      perturbationFactors = c(1.1, 0.9)) {
  dependencies <- data.frame(upstream = character(0), dependent = character(0), stringsAsFactors = FALSE)
  if (length(parameterPaths) == 0 || length(dependentPaths) == 0) {
    return(dependencies)
  }

  readDependents <- function() {
    ospsuite::getQuantityValuesByPath(quantityPaths = dependentPaths, simulation = simulation)
  }
  nominalValues <- readDependents()

  for (path in parameterPaths) {
    candidates <- dependentPaths != path
    if (!any(candidates)) {
      next
    }
    state <- getParameterStates(simulation, path)
    nominalValue <- state[[path]]$value
    if (!is.finite(nominalValue)) {
      next
    }

    changed <- rep(FALSE, length(dependentPaths))
    ospParameter <- ospsuite::getParameter(path = path, container = simulation)
    tryCatch(
      {
        for (perturbationFactor in perturbationFactors) {
          ospParameter$value <- if (nominalValue == 0) perturbationFactor - 1 else nominalValue * perturbationFactor
          changed <- changed | valuesDiffer(readDependents(), nominalValues)
        }
      },
      finally = restoreParameterStates(simulation, state)
    )

    changed <- changed & candidates
    if (any(changed)) {
      dependencies <- rbind.data.frame(
        dependencies,
        data.frame(upstream = path, dependent = dependentPaths[changed], stringsAsFactors = FALSE)
      )
    }
  }
  return(dependencies)
}

#' @title getParameterLayers
#' @description Split parameters into groups ("layers") such that no parameter of a group depends on
#' another parameter of the same group.  The parameters of one layer can then be held at fixed values
#' and perturbed one at a time without preventing any of them from responding to another.
#' @param parameterPaths Paths of the parameters to split.
#' @param dependencies Data frame with the columns `upstream` and `dependent`, as returned by `findParameterDependencies`.
#' @return A list of character vectors of parameter paths.  The first layer holds the parameters on which
#' no other parameter depends.
#' @keywords internal
getParameterLayers <- function(parameterPaths, dependencies = NULL) {
  if (length(parameterPaths) == 0) {
    return(list())
  }
  level <- stats::setNames(rep(0L, length(parameterPaths)), parameterPaths)
  if (!is.null(dependencies) && nrow(dependencies) > 0) {
    dependencies <- dependencies[dependencies$upstream %in% parameterPaths & dependencies$dependent %in% parameterPaths, ]
    # The level of a parameter is the length of the longest chain of parameters
    # that depend on it, so a parameter is always above all of its dependents.
    for (iteration in seq_along(parameterPaths)) {
      updated <- FALSE
      for (row in seq_len(nrow(dependencies))) {
        requiredLevel <- level[[dependencies$dependent[row]]] + 1L
        if (level[[dependencies$upstream[row]]] < requiredLevel) {
          level[[dependencies$upstream[row]]] <- requiredLevel
          updated <- TRUE
        }
      }
      if (!updated) {
        break
      }
    }
    error(updated, "The dependencies between the selected parameters are circular.")
  }
  return(unname(split(parameterPaths, level)))
}

#' @title applyParameterMedians
#' @description Set the parameters of a simulation to the medians of their distributions, which are the
#' values around which the local sensitivity and uncertainty analyses are run.
#' A parameter that follows a formula and whose median equals its value in the simulation is not written,
#' because writing it would replace the formula by a constant and stop the parameter from responding to
#' the parameters on which it depends.  A parameter that follows a formula and whose median differs from
#' its value in the simulation is deliberately overridden: it is held fixed at its median.
#' @param simulation PKML simulation object.
#' @param parameters List of `SAParameter` objects, named by parameter path.
#' @param states Output of `getParameterStates` for the `simulation` and the paths of the `parameters`,
#' recorded before any value was written to the `simulation`.
#' @return A list with the paths of the parameters left on their formula (`formulaParameterPaths`)
#' and of the formula parameters fixed at a different median (`overriddenParameterPaths`).
#' @keywords internal
applyParameterMedians <- function(simulation, parameters, states) {
  formulaParameterPaths <- character(0)
  overriddenParameterPaths <- character(0)
  pathsToSet <- character(0)
  valuesToSet <- numeric(0)

  for (path in names(parameters)) {
    medianValue <- ospsuite::toBaseUnit(
      quantityOrDimension = parameters[[path]]$dimension,
      values = parameters[[path]]$distribution$quantilesToSample(quantiles = 0.5),
      unit = parameters[[path]]$unit
    )
    if (states[[path]]$followsFormula) {
      if (!valuesDiffer(medianValue, states[[path]]$value, tolerance = 1e-6)) {
        formulaParameterPaths <- c(formulaParameterPaths, path)
        next
      }
      overriddenParameterPaths <- c(overriddenParameterPaths, path)
    }
    pathsToSet <- c(pathsToSet, path)
    valuesToSet <- c(valuesToSet, medianValue)
  }

  if (length(pathsToSet) > 0) {
    ospsuite::setParameterValuesByPath(
      simulation = simulation,
      parameterPaths = pathsToSet,
      values = valuesToSet
    )
  }

  return(list(
    formulaParameterPaths = formulaParameterPaths,
    overriddenParameterPaths = overriddenParameterPaths
  ))
}

#' @title warnOverriddenDependentParameters
#' @description Warn about formula parameters that are held fixed at a median that differs from their
#' formula value although a parameter on which they depend is analyzed as well.
#' @param overriddenParameterPaths Paths of the formula parameters fixed at a different median.
#' @param dependencies Data frame with the columns `upstream` and `dependent`, as returned by `findParameterDependencies`.
#' @param simulationName A descriptive name for the simulation.
#' @return `NULL`, invisibly.
#' @keywords internal
warnOverriddenDependentParameters <- function(overriddenParameterPaths, dependencies, simulationName = "simulation") {
  for (path in overriddenParameterPaths) {
    upstreamPaths <- dependencies$upstream[dependencies$dependent == path]
    if (length(upstreamPaths) == 0) {
      next
    }
    warning(paste0(
      "Parameter '", path, "' is computed by a formula in the ", simulationName,
      ", but the median of its distribution differs from the value of the formula. ",
      "It is held fixed at the median and will not respond to changes in the analyzed parameter(s) on which it depends: '",
      paste0(upstreamPaths, collapse = "', '"), "'."
    ), call. = FALSE)
  }
  return(invisible(NULL))
}

#' @title setParameterMediansInSimulation
#' @description Prepare a simulation for the local sensitivity and uncertainty analyses: find the dependencies
#' between the analyzed parameters, set the parameters to the medians of their distributions with
#' `applyParameterMedians` and warn about overridden formula parameters with `warnOverriddenDependentParameters`.
#' @param simulation PKML simulation object.
#' @param parameters List of `SAParameter` objects, named by parameter path.
#' @param states Output of `getParameterStates` for the `simulation` and the paths of the `parameters`.
#' @param allParameterPaths Paths of all parameters that are analyzed, including those of the `parameters`.
#' @param simulationName A descriptive name for the `simulation`.
#' @return A list with the paths of the parameters left on their formula (`formulaParameterPaths`) and a data
#' frame of the `dependencies` of these parameters on the analyzed parameters.
#' @keywords internal
setParameterMediansInSimulation <- function(simulation, parameters, states, allParameterPaths, simulationName = "simulation") {
  followingFormula <- vapply(states, function(state) state$followsFormula, logical(1))
  dependencies <- findParameterDependencies(
    simulation = simulation,
    parameterPaths = allParameterPaths,
    dependentPaths = names(states)[followingFormula]
  )
  medianSettings <- applyParameterMedians(simulation, parameters, states)
  warnOverriddenDependentParameters(medianSettings$overriddenParameterPaths, dependencies, simulationName)
  return(list(
    formulaParameterPaths = medianSettings$formulaParameterPaths,
    dependencies = dependencies[dependencies$dependent %in% medianSettings$formulaParameterPaths, ]
  ))
}

#' @title findSampledParameterDependencies
#' @description Find the parameters of a Sobol, EFAST or Morris analysis that are computed by a formula from other
#' parameters of the analysis.  The simulations are left unchanged.
#' @param parameterPaths Paths of the parameters of the analysis.
#' @param simulation PKML simulation object.
#' @param DDIsimulation DDI PKML simulation object, or `NULL`.
#' @return A data frame with the columns `upstream` and `dependent`, one row per dependency.
#' @keywords internal
findSampledParameterDependencies <- function(parameterPaths, simulation, DDIsimulation = NULL) {
  dependencies <- data.frame(upstream = character(0), dependent = character(0), stringsAsFactors = FALSE)
  for (sim in list(simulation, DDIsimulation)) {
    if (is.null(sim)) {
      next
    }
    states <- getParameterStates(sim, parameterPaths)
    followingFormula <- vapply(states, function(state) state$followsFormula, logical(1))
    dependencies <- rbind.data.frame(
      dependencies,
      findParameterDependencies(
        simulation = sim,
        parameterPaths = parameterPaths,
        dependentPaths = parameterPaths[followingFormula]
      )
    )
  }
  dependencies <- unique(dependencies)
  rownames(dependencies) <- NULL
  return(dependencies)
}

#' @title sampledParameterDependenciesMessage
#' @description Message explaining the consequence of sampling a parameter independently of a parameter on which it depends.
#' @param dependencies Data frame with the columns `upstream` and `dependent`, as returned by `findSampledParameterDependencies`.
#' @return A string.
#' @keywords internal
sampledParameterDependenciesMessage <- function(dependencies) {
  paste0(
    "Some of the selected parameters are computed by a formula from other selected parameters. ",
    "All selected parameters are sampled independently, which replaces these formulas by the sampled values. ",
    "The results for an upstream parameter therefore do not include its effect through the dependent parameter. ",
    "To include that effect, deselect the dependent parameter. Upstream -> dependent parameter:\n  ",
    paste0("'", dependencies$upstream, "' -> '", dependencies$dependent, "'", collapse = "\n  ")
  )
}

#' @title warnIndependentlySampledDependentParameters
#' @description Warn when the parameters of a Sobol, EFAST or Morris analysis include parameters that are computed
#' by a formula from other parameters of the analysis.  These analyses sample all parameters independently, which
#' replaces the formula of each sampled parameter by the sampled value.  The results for a parameter therefore do not
#' include its effect through a dependent parameter that is sampled as well.
#' @param parameterPaths Paths of the parameters of the analysis.
#' @param simulation PKML simulation object.
#' @param DDIsimulation DDI PKML simulation object, or `NULL`.
#' @return A data frame with the columns `upstream` and `dependent`, one row per dependency, invisibly.
#' @keywords internal
warnIndependentlySampledDependentParameters <- function(parameterPaths, simulation, DDIsimulation = NULL) {
  dependencies <- findSampledParameterDependencies(parameterPaths, simulation, DDIsimulation)
  if (nrow(dependencies) > 0) {
    warning(sampledParameterDependenciesMessage(dependencies), call. = FALSE)
  }
  return(invisible(dependencies))
}
