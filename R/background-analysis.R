# Analyses started from the GUI run in a separate R process. R itself is single
# threaded, so an analysis running in the process of the GUI would block it until
# the analysis is finished. A separate process keeps the GUI responsive, and can be
# killed at any time, also in the middle of a simulation.

#' @title startBackgroundAnalysis
#' @description Starts a sensitivity analysis in a background R process.
#' Simulations are references to .NET objects that cannot be sent to another process, so they are loaded again from file.
#' @param analysis Name of the analysis function to run: `"runSU"`, `"runSobol"`, `"runEFAST"` or `"runMorris"`.
#' @param arguments Named list of arguments of the analysis function, except for the simulations and the progress functions.
#' @param simulationFile Path of the PKML simulation file.
#' @param DDIsimulationFile Path of the DDI PKML simulation file, or `NULL`.
#' @param progressArguments Names of the arguments of the analysis function that take a progress function.
#' @return A list with the `callr` background `process` and the path of its `progressFile`.
#' @noRd
startBackgroundAnalysis <- function(analysis, arguments, simulationFile, DDIsimulationFile = NULL, progressArguments = NULL) {
  package <- utils::packageName()
  # A package loaded with devtools::load_all() has to be loaded from the same source in the background process
  sourcePath <- NULL
  if (isNamespaceLoaded("pkgload") && pkgload::is_dev_package(package)) {
    sourcePath <- getNamespaceInfo(package, "path")
  }

  progressFile <- tempfile("analysis-progress", fileext = ".txt")
  job <- list(
    analysis = analysis,
    arguments = arguments,
    simulationFile = simulationFile,
    DDIsimulationFile = DDIsimulationFile,
    progressArguments = progressArguments,
    progressFile = progressFile
  )

  process <- callr::r_bg(
    func = function(package, sourcePath, job) {
      if (!is.null(sourcePath)) {
        pkgload::load_all(sourcePath, quiet = TRUE)
      }
      # The job contains R6 objects of the package, which must be loaded before they are restored
      run <- utils::getFromNamespace("runBackgroundJob", package)
      run(unserialize(job))
    },
    args = list(package = package, sourcePath = sourcePath, job = serialize(job, connection = NULL)),
    stdout = "|",
    stderr = "2>&1"
  )
  return(list(process = process, progressFile = progressFile))
}

#' @title runBackgroundJob
#' @description Runs a sensitivity analysis. Called in the background R process.
#' @param job List describing the analysis, created by `startBackgroundAnalysis`.
#' @return A list with either the `output` of the analysis or the message of the `error` that stopped it, and the
#' messages of the `warnings` raised by the analysis.
#' @noRd
runBackgroundJob <- function(job) {
  warnings <- character(0)
  result <- tryCatch(
    withCallingHandlers({
      arguments <- job$arguments
      arguments$simulation <- ospsuite::loadSimulation(filePath = job$simulationFile)
      if (!is.null(job$DDIsimulationFile)) {
        arguments$DDIsimulation <- ospsuite::loadSimulation(filePath = job$DDIsimulationFile)
      }
      for (argument in job$progressArguments) {
        arguments[[argument]] <- progressWriter(job$progressFile, argument)
      }
      list(output = do.call(job$analysis, arguments, envir = topenv()))
    },
    # Warnings are printed when they are raised, so that they show in the console during the run, and
    # collected, so that the GUI can show them when the run has ended
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      message("Warning: ", conditionMessage(w))
      invokeRestart("muffleWarning")
    }),
    error = function(e) list(error = conditionMessage(e))
  )
  result$warnings <- unique(warnings)
  return(result)
}

#' @title progressWriter
#' @description Creates a progress function that appends each update as a line to a file.
#' @param progressFile Path of the file.
#' @param name Name identifying the progress function in the file.
#' @return A function with arguments `value` and `detail`.
#' @noRd
progressWriter <- function(progressFile, name) {
  force(progressFile)
  force(name)
  function(value, detail = NULL) {
    detail <- gsub("[[:space:]]+", " ", trimws(detail %||% ""))
    cat(paste0(paste(name, value, detail, sep = "\t"), "\n"), file = progressFile, append = TRUE)
  }
}

#' @title readProgress
#' @description Reads the latest update of each progress function from a file written by functions created by `progressWriter`.
#' Only the lines added since the previous call are read, so that the time this takes does not grow during a run.
#' @param progressFile Path of the file, which does not exist before the first update.
#' @param previous The list returned by the previous call for this file, or `NULL`.
#' @return A list with the `latest` update of each progress function, a named list of lists with a `value` and a `detail`,
#' and the `offset` in bytes up to which the file has been read.
#' @noRd
readProgress <- function(progressFile, previous = NULL) {
  progress <- previous %||% list(latest = list(), offset = 0)
  newBytes <- file.size(progressFile) - progress$offset
  if (is.na(newBytes) || newBytes <= 0) {
    return(progress)
  }

  connection <- file(progressFile, open = "rb")
  on.exit(close(connection))
  seek(connection, where = progress$offset)
  bytes <- readBin(connection, what = "raw", n = newBytes)

  # The last line may not have been completely written yet, in which case it is left for the next call
  lineEnds <- which(bytes == charToRaw("\n"))
  if (length(lineEnds) == 0) {
    return(progress)
  }
  completeBytes <- max(lineEnds)
  lines <- strsplit(rawToChar(bytes[seq_len(completeBytes)]), "\r?\n")[[1]]
  for (update in strsplit(lines, "\t", fixed = TRUE)) {
    progress$latest[[update[1]]] <- list(value = as.numeric(update[2]), detail = if (length(update) > 2) update[3])
  }
  progress$offset <- progress$offset + completeBytes
  return(progress)
}

#' @title relayConsoleOutput
#' @description Prints what a background process has printed since the last call. This also keeps the process from
#' waiting for room in its output buffer.
#' @param process A `callr` background process.
#' @noRd
relayConsoleOutput <- function(process) {
  lines <- if (process$is_alive()) process$read_output_lines() else process$read_all_output_lines()
  if (length(lines) > 0) {
    cat(lines, sep = "\n")
  }
}

#' @title backgroundResult
#' @description Result of a background analysis whose process has ended.
#' @param process A `callr` background process.
#' @return A list with either the `output` of the analysis or the message of the `error` that stopped it.
#' @noRd
backgroundResult <- function(process) {
  tryCatch(
    process$get_result(),
    error = function(e) {
      list(error = paste("The background process of the analysis ended unexpectedly:", conditionMessage(e)))
    }
  )
}
