# The configuration of the GUI (selected parameters and outputs, and settings of the
# analyses) can be saved to a JSON file and restored from it in a later session.

guiConfigurationType <- "ospsuite.globalsensitivity configuration"
# To be increased when a change of the format makes files unreadable for earlier versions of the package
guiConfigurationVersion <- 1

# Names of the analysis settings in a configuration file, and the ids of the inputs that they are read from.
# The settings are named after the arguments of the analysis functions.
guiAnalysisSettings <- list(
  localSensitivity = c(
    evaluateForAllParameters = "runSensitivityAnalysisForAllParameters",
    variationRange = "variationRangeNumericInput",
    numberOfSensitivityAnalysisSteps = "numberOfStepsNumericInput",
    sensitivityThreshold = "sensitivityThreshold",
    runUncertaintyAnalysis = "runUncertaintyCheckbox",
    numberOfUncertaintyAnalysisSamples = "numberOfUncertaintySamples",
    quantiles = "quantilesTestInput"
  ),
  sobol = c(numberOfSamples = "numberOfSamplesGSA"),
  efast = c(numberOfResamples = "numberOfReSamplesEFAST"),
  morris = c(numberOfSamples = "numberOfSamplesMorris")
)

#' @title writeGuiConfiguration
#' @description Writes a configuration of the GUI to a JSON file.
#' Settings do not have to be valid, so that an unfinished configuration can be saved. Empty numbers are written as `null`.
#' @param configuration List with the elements returned by `readGuiConfiguration`.
#' @param file Path of the JSON file.
#' @noRd
writeGuiConfiguration <- function(configuration, file) {
  header <- list(
    type = guiConfigurationType,
    version = guiConfigurationVersion,
    packageVersion = as.character(utils::packageVersion(utils::packageName()))
  )
  configuration$outputs <- lapply(configuration$outputs, function(output) {
    # Written as an array also if there is only one PK parameter
    output$pkParameters <- as.list(output$pkParameters)
    return(output)
  })
  jsonlite::write_json(c(header, configuration), path = file, auto_unbox = TRUE, pretty = TRUE, digits = NA, na = "null", null = "null")
}

#' @title readGuiConfiguration
#' @description Reads a configuration of the GUI from a JSON file. Stops if the file is not a valid configuration.
#' @param file Path of the JSON file.
#' @return A list with the elements
#' * `simulation`: names of the simulation `file` and of the `ddiFile`, which is `NULL` without a DDI simulation.
#' * `parameters`: list of parameters with a `path`, `displayName`, `unit` and a `distribution`, which is a list with the `type` and the arguments of the distribution.
#'   A uniform or log-uniform distribution also has a `variation` in percent if the variation, rather than the user, set its bounds.
#' * `outputs`: list of outputs with a `path`, `displayName` and `pkParameters`.
#' * `analyses`: list of the settings in `guiAnalysisSettings` that are in the file.
#' @noRd
readGuiConfiguration <- function(file) {
  json <- tryCatch(
    jsonlite::read_json(file, simplifyVector = FALSE),
    error = function(e) stop("The file is not a valid JSON file: ", conditionMessage(e), call. = FALSE)
  )
  if (!is.list(json) || !identical(json[["type"]], guiConfigurationType)) {
    stop("The file is not a configuration saved by this app.", call. = FALSE)
  }

  # `[[` is used because `$` would also match the beginning of a name
  field <- function(container, name, isValid, where, default = NULL) {
    value <- if (is.list(container)) container[[name]] %||% default
    if (!isValid(value)) {
      stop("Missing or invalid value of '", name, "' in ", where, ".", call. = FALSE)
    }
    return(value)
  }
  isText <- function(x) is.character(x) && length(x) == 1
  isFlag <- function(x) is.logical(x) && length(x) == 1 && !is.na(x)
  # An empty number is saved as null
  isNumber <- function(x) length(x) == 1 && (is.numeric(x) || is.na(x))
  isOptionalText <- function(x) is.null(x) || isText(x)

  version <- field(json, "version", is.numeric, "the configuration")
  if (version > guiConfigurationVersion) {
    stop("The configuration was saved by a newer version of the package. Please update the package to load it.", call. = FALSE)
  }

  simulation <- field(json, "simulation", is.list, "the configuration")
  parameters <- lapply(field(json, "parameters", is.list, "the configuration"), function(parameter) {
    path <- field(parameter, "path", isText, "a parameter")
    where <- paste0("parameter '", path, "'")
    distribution <- field(parameter, "distribution", is.list, where)
    type <- field(distribution, "type", function(x) isText(x) && x %in% names(guiDistributionArguments), where)
    arguments <- lapply(stats::setNames(nm = names(guiDistributionArguments[[type]])), function(argument) {
      field(distribution, argument, isNumber, where, default = NA_real_)
    })
    if (type %in% names(guiDefaultVariations) && !is.null(distribution[["variation"]])) {
      arguments$variation <- field(distribution, "variation", isNumber, where)
    }
    list(
      path = path,
      displayName = field(parameter, "displayName", isText, where),
      unit = field(parameter, "unit", isText, where),
      distribution = c(list(type = type), arguments)
    )
  })
  outputs <- lapply(field(json, "outputs", is.list, "the configuration"), function(output) {
    path <- field(output, "path", isText, "an output")
    where <- paste0("output '", path, "'")
    pkParameters <- field(output, "pkParameters", function(x) is.list(x) && all(x %in% guiPKParameterChoices), where)
    list(
      path = path,
      displayName = field(output, "displayName", isText, where),
      pkParameters = as.character(unlist(pkParameters))
    )
  })

  analyses <- list()
  for (analysis in names(guiAnalysisSettings)) {
    settings <- json[["analyses"]][[analysis]]
    # Settings that are not in the file keep their value in the GUI
    for (name in intersect(names(guiAnalysisSettings[[analysis]]), names(settings))) {
      isValid <- switch(name,
        evaluateForAllParameters = ,
        runUncertaintyAnalysis = isFlag,
        quantiles = isText,
        isNumber
      )
      analyses[[analysis]][[name]] <- field(settings, name, isValid, paste0("the settings of '", analysis, "'"), default = NA_real_)
    }
  }

  return(list(
    simulation = list(
      file = field(simulation, "file", isText, "the simulation"),
      ddiFile = field(simulation, "ddiFile", isOptionalText, "the simulation")
    ),
    parameters = parameters,
    outputs = outputs,
    analyses = analyses
  ))
}

#' @title tickSelectionTree
#' @description Ticks the leaves of quantities in a tree, and opens the nodes that contain them.
#' @param selectionTree A list returned by `guiSelectionTree`.
#' @param paths Paths of the quantities to tick. Paths that are not in the tree are ignored.
#' @return `selectionTree` with the ticked leaves.
#' @noRd
tickSelectionTree <- function(selectionTree, paths) {
  quantityPaths <- unlist(as.list(selectionTree$leafPaths))
  for (treePath in names(quantityPaths)[quantityPaths %in% paths]) {
    nodes <- ospsuite::toPathArray(treePath)
    attr(selectionTree$tree[[nodes]], "stselected") <- TRUE
    for (depth in seq_len(length(nodes) - 1)) {
      attr(selectionTree$tree[[nodes[seq_len(depth)]]], "stopened") <- TRUE
    }
  }
  return(selectionTree)
}
