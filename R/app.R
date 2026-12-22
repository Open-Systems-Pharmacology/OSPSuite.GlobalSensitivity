#' @title runGUI
#' @description Function to run Shiny App GUI interface to `ospsuite.globalsensitivity` package.
#' @export
runGUI <- function() {
  options(shiny.maxRequestSize = 30 * 1024^2)
  shinyApp(ui = guiUI(), server = guiServer)
}

guiSteps <- c(
  "Start" = "Simulation",
  "Parameters" = "Parameters",
  "Outputs" = "Outputs",
  "Analyses" = "Analyses"
)

guiDistributionArguments <- list(
  "Uniform" = c("minimum" = "Minimum", "maximum" = "Maximum"),
  "LogUniform" = c("minimum" = "Minimum", "maximum" = "Maximum"),
  "Normal" = c("mean" = "Mean", "stdv" = "Standard deviation"),
  "LogNormal" = c("mean" = "Mean", "CV" = "Coefficient of variation")
)

# Default variation range of the local sensitivity analysis. A newly selected parameter gets the
# log-uniform distribution with this variation range that runSU() gives the parameters it analyzes
# without a distribution.
guiDefaultVariationRange <- 0.2

# Distributions whose bounds can also be set by a variation of the nominal value in percent, with their default variation.
# Whichever the user entered last, the variation or a bound, sets the bounds.
guiDefaultVariations <- c("Uniform" = 100 * guiDefaultVariationRange, "LogUniform" = 100 * guiDefaultVariationRange)

guiVariationDescriptions <- c(
  "Uniform" = "The minimum and maximum are the nominal value minus and plus this percentage of it.",
  "LogUniform" = "The minimum and maximum are the nominal value divided and multiplied by 1 + this percentage / 100."
)

#' @title guiVariationBounds
#' @description Bounds of a uniform or log-uniform distribution that varies a value by a percentage.
#' A uniform distribution ranges from `value` minus `variation` percent of it to `value` plus that.
#' A log-uniform distribution ranges from `value` divided by `1 + variation / 100` to `value` multiplied by it, as the
#' distribution that `SAParameter` gives a parameter without a distribution.
#' @param type `"Uniform"` or `"LogUniform"`.
#' @param value The nominal value.
#' @param variation The variation in percent.
#' @return A list with the `minimum` and `maximum`.
#' @noRd
guiVariationBounds <- function(type, value, variation) {
  fraction <- variation / 100
  factors <- if (type == "LogUniform") c(1 / (1 + fraction), 1 + fraction) else c(1 - fraction, 1 + fraction)
  bounds <- range(value * factors)
  return(list(minimum = bounds[1], maximum = bounds[2]))
}

guiPKParameterChoices <- c("Cmax" = "C_max", "AUC (tEnd)" = "AUC_tEnd", "C (tEnd)" = "C_tEnd")

guiTheme <- function() {
  bslib::bs_theme(
    version = 5,
    primary = "#2f5bd3",
    secondary = "#64748b",
    success = "#15803d",
    info = "#0e7490",
    warning = "#b45309",
    danger = "#b91c1c",
    bg = "#ffffff",
    fg = "#1e293b",
    base_font = bslib::font_collection("Inter", "Segoe UI", "system-ui", "-apple-system", "Roboto", "Helvetica Neue", "Arial", "sans-serif"),
    code_font = bslib::font_collection("Cascadia Code", "Consolas", "SFMono-Regular", "Menlo", "monospace"),
    "border-radius" = "0.6rem",
    "card-border-color" = "#e2e8f0"
  )
}

guiCSS <- "
body { background: #f3f5fa; }
.app-header {
  background: linear-gradient(120deg, #1e3a8a 0%, #2f5bd3 55%, #0e7490 100%);
  color: #fff;
  padding-top: 1.1rem;
  box-shadow: 0 4px 18px rgba(30, 58, 138, .25);
}
.app-brand { display: flex; align-items: center; gap: .85rem; }
.app-brand .app-logo {
  width: 44px; height: 44px; border-radius: 12px;
  background: rgba(255, 255, 255, .16);
  display: grid; place-items: center; font-size: 1.3rem;
}
.app-brand h1 { font-size: 1.3rem; font-weight: 700; margin: 0; letter-spacing: -.01em; }
.app-brand p { margin: 0; font-size: .85rem; opacity: .8; }
.stepper { display: flex; gap: .5rem; margin-top: 1rem; overflow-x: auto; }
.stepper .step {
  flex: 1; min-width: 140px;
  display: flex; align-items: center; gap: .6rem;
  background: transparent; border: 0; border-bottom: 3px solid transparent;
  color: rgba(255, 255, 255, .72); font-weight: 600; text-align: left;
  padding: .55rem .25rem .8rem; transition: color .15s, border-color .15s;
}
.stepper .step .step-index {
  flex: none; width: 28px; height: 28px; border-radius: 50%;
  display: grid; place-items: center; font-size: .8rem;
  border: 2px solid rgba(255, 255, 255, .55);
}
.stepper .step:not(:disabled):hover { color: #fff; }
.stepper .step.complete .step-index { background: rgba(255, 255, 255, .22); border-color: transparent; }
.stepper .step.active { color: #fff; border-bottom-color: #fff; }
.stepper .step.active .step-index { background: #fff; color: #1e3a8a; border-color: #fff; }
.stepper .step:disabled { opacity: .45; cursor: not-allowed; }
.app-main { padding: 1.75rem 0 3rem; }
.page-heading { display: flex; justify-content: space-between; align-items: flex-end; flex-wrap: wrap; gap: 1rem; margin-bottom: 1.25rem; }
.page-heading h2 { font-size: 1.45rem; font-weight: 700; margin: 0; }
.page-heading p { margin: .25rem 0 0; color: #64748b; }
.card { box-shadow: 0 1px 2px rgba(15, 23, 42, .04), 0 6px 18px rgba(15, 23, 42, .05); }
.card-header { background: #fff; font-weight: 600; }
.tree-card { position: sticky; top: 1rem; }
.tree-card .card-body { max-height: 72vh; overflow: auto; }
.tree-card .jstree-proton { font-size: .9rem; }
.selection-list { display: flex; flex-direction: column; gap: 1rem; }
.selection-list > .card { margin-bottom: 0; }
.selection-card .card-header { display: flex; justify-content: space-between; align-items: center; gap: .75rem; }
.path-chip {
  font-family: var(--bs-font-monospace); font-size: .78rem; font-weight: 500;
  background: #eef2ff; color: #3730a3; padding: .2rem .55rem; border-radius: .4rem;
  word-break: break-all;
}
.meta { font-size: .8rem; color: #64748b; white-space: nowrap; }
.count-badge { background: #eef2ff; color: #3730a3; font-weight: 600; border-radius: 999px; padding: .15rem .65rem; font-size: .8rem; }
.empty-state { text-align: center; padding: 3rem 1rem; color: #64748b; }
.empty-state .empty-icon { font-size: 2.2rem; opacity: .45; margin-bottom: .75rem; }
.empty-state h5 { color: #334155; font-weight: 600; }
.wizard-footer { display: flex; justify-content: space-between; gap: 1rem; margin-top: 1.5rem; }
.btn { font-weight: 600; }
.pk-pills .shiny-options-group { display: flex; flex-wrap: wrap; gap: .5rem; }
.pk-pills .checkbox-inline { position: relative; margin: 0; padding: 0; }
.pk-pills .checkbox-inline input { position: absolute; opacity: 0; }
.pk-pills .checkbox-inline span {
  display: inline-block; padding: .35rem .9rem; border-radius: 999px; cursor: pointer;
  border: 1px solid #cbd5e1; background: #fff; transition: all .15s;
}
.pk-pills .checkbox-inline input:checked + span { background: var(--bs-primary); border-color: var(--bs-primary); color: #fff; }
.pk-pills .checkbox-inline input:focus-visible + span { outline: 2px solid var(--bs-primary); outline-offset: 2px; }
.start-card { max-width: 760px; margin: 0 auto; }
.file-slot { border: 1.5px dashed #cbd5e1; border-radius: .75rem; padding: 1rem 1.1rem .25rem; background: #f8fafc; }
.file-slot h6 { font-weight: 600; margin-bottom: .15rem; }
.file-slot p { font-size: .82rem; color: #64748b; margin-bottom: .6rem; }
.loaded-status { display: flex; align-items: center; gap: .5rem; color: #15803d; font-weight: 600; }
.analysis-sidebar .shiny-input-container { width: 100%; }
.sidebar-section { font-size: .72rem; font-weight: 700; text-transform: uppercase; letter-spacing: .06em; color: #64748b; margin: .5rem 0 .4rem; }
.export-group { display: grid; grid-template-columns: repeat(3, 1fr); gap: .4rem; }
.export-group .btn { font-size: .8rem; padding: .35rem .25rem; }
.viewer-controls { display: flex; flex-wrap: wrap; gap: 1rem; align-items: flex-end; }
.viewer-controls .shiny-input-container { margin-bottom: .5rem; }
.method-intro { color: #475569; font-size: .9rem; }
.bslib-value-box .value-box-title { font-size: .8rem; text-transform: uppercase; letter-spacing: .05em; }
.bslib-value-box .value-box-value { font-size: 1.2rem; overflow-wrap: anywhere; }
"

#' @title guiSelectionTree
#' @description Converts a tree returned by `ospsuite::getSimulationTree` into a `shinyTree` list whose leaves are the quantities themselves.
#' A quantity that also contains other quantities, such as a molecule with observers, is represented by a leaf with its own name inside its node.
#' @param simulationTree A list returned by `ospsuite::getSimulationTree`.
#' @return A list with the `shinyTree` list `tree` and an environment `leafPaths` mapping the path of each leaf in the tree to the path of its quantity.
#' @noRd
guiSelectionTree <- function(simulationTree) {
  leafPaths <- new.env(hash = TRUE)
  convert <- function(node, ancestry) {
    children <- setdiff(names(node), "path")
    tree <- list()
    if (!is.null(node$path) && length(children) > 0) {
      selfName <- ancestry[length(ancestry)]
      if (selfName %in% children) {
        selfName <- paste(selfName, "(self)")
      }
      tree[[selfName]] <- ""
      assign(ospsuite::toPathString(c(ancestry, selfName)), node$path, envir = leafPaths)
    }
    for (child in children) {
      childAncestry <- c(ancestry, child)
      if (identical(names(node[[child]]), "path")) {
        tree[[child]] <- ""
        assign(ospsuite::toPathString(childAncestry), node[[child]]$path, envir = leafPaths)
      } else {
        tree[[child]] <- convert(node[[child]], childAncestry)
      }
    }
    return(tree)
  }
  return(list(tree = convert(simulationTree, character(0)), leafPaths = leafPaths))
}

#' @title guiUI
#' @description Builds the user interface of the GUI.
#' @noRd
guiUI <- function() {
  # actionButton() and downloadButton() always add "btn-default", which would override the Bootstrap 5 button styles
  withoutDefaultStyle <- function(button) {
    htmltools::tagQuery(button)$removeClass("btn-default")$allTags()
  }
  styledActionButton <- function(inputId, label, class, icon = NULL) {
    withoutDefaultStyle(actionButton(inputId = inputId, label = label, icon = icon, class = class))
  }
  styledDownloadButton <- function(outputId, label, iconName, class) {
    withoutDefaultStyle(downloadButton(outputId = outputId, label = label, icon = icon(iconName), class = class))
  }
  # Selection step: a sticky tree card next to the forms of the selected quantities.
  # Plain Bootstrap markup is used so that the tree card is not stretched by bslib's fill layout.
  selectionLayout <- function(treeId, treeTitle, formsId) {
    tree <- shinyTree::shinyTree(outputId = treeId, checkbox = TRUE, search = TRUE, theme = "proton", themeIcons = FALSE)
    tree <- htmltools::tagQuery(tree)$filter("input")$addClass("form-control form-control-sm mb-2")$addAttrs(placeholder = "Search the tree...")$allTags()
    div(
      class = "row g-4",
      div(
        class = "col-lg-5",
        div(
          class = "card tree-card",
          div(class = "card-header", icon("sitemap"), " ", treeTitle),
          div(class = "card-body", tree)
        )
      ),
      div(class = "col-lg-7", uiOutput(formsId))
    )
  }
  wizardFooter <- function(back = NULL, nextButton = NULL) {
    div(
      class = "wizard-footer",
      div(back),
      div(nextButton)
    )
  }
  backButton <- function(id) {
    styledActionButton(inputId = id, label = "Back", icon = icon("arrow-left"), class = "btn-outline-secondary")
  }
  nextButton <- function(id, label = "Next") {
    styledActionButton(inputId = id, label = tagList(label, icon("arrow-right")), class = "btn-primary px-4")
  }
  pageHeading <- function(title, subtitle, ...) {
    div(class = "page-heading", div(h2(title), p(subtitle)), div(...))
  }
  exportButtons <- function(resultsId, ggplotId, pngId) {
    tagList(
      div(class = "sidebar-section", "Export results"),
      div(
        class = "export-group",
        styledDownloadButton(resultsId, "Excel", "file-excel", "btn-outline-primary btn-sm"),
        styledDownloadButton(ggplotId, "ggplot", "file-code", "btn-outline-primary btn-sm"),
        styledDownloadButton(pngId, "PNG", "file-image", "btn-outline-primary btn-sm")
      )
    )
  }
  analysisPanel <- function(title, viewerId, intro, settings, runId, runLabel, codeId, exports) {
    bslib::nav_panel(
      title = title,
      bslib::layout_sidebar(
        border = FALSE,
        fillable = FALSE,
        sidebar = bslib::sidebar(
          width = 340,
          open = "always",
          class = "analysis-sidebar",
          p(class = "method-intro", intro),
          div(class = "sidebar-section", "Settings"),
          settings,
          div(
            class = "d-grid gap-2 mt-2",
            styledActionButton(inputId = runId, label = runLabel, icon = icon("play"), class = "btn-primary"),
            shinyjs::hidden(styledActionButton(inputId = paste0(viewerId, "Stop"), label = "Stop analysis", icon = icon("stop"), class = "btn-danger")),
            styledDownloadButton(codeId, "Get R code", "code", "btn-outline-secondary")
          ),
          exports
        ),
        uiOutput(paste0(viewerId, "ResultsUI"))
      )
    )
  }

  bslib::page(
    title = "OSP Global Sensitivity",
    theme = guiTheme(),
    shinyjs::useShinyjs(),
    tags$head(tags$style(HTML(guiCSS))),
    tags$header(
      class = "app-header",
      div(
        class = "container-xl",
        div(
          class = "app-brand",
          div(class = "app-logo", icon("chart-simple")),
          div(
            h1("OSP Global Sensitivity"),
            p("Local, global and uncertainty analyses for PK-Sim and MoBi simulations")
          ),
          # Shown when a simulation is loaded
          shinyjs::hidden(
            div(id = "saveConfigurationPanel", class = "ms-auto", styledDownloadButton("saveConfiguration", "Save configuration", "floppy-disk", "btn-light btn-sm"))
          )
        ),
        uiOutput("stepper")
      )
    ),
    tags$main(
      class = "app-main container-xl",
      bslib::navset_hidden(
        id = "wizard",
        bslib::nav_panel_hidden(
          value = "Start",
          bslib::card(
            class = "start-card",
            bslib::card_header(tagList(icon("file-import"), " Load simulation")),
            bslib::card_body(
              div(
                class = "file-slot",
                h6("Simulation file"),
                p("The PKML simulation whose parameters and outputs will be analyzed."),
                fileInput(inputId = "selectPKML", label = NULL, placeholder = "No file selected", accept = ".pkml", width = "100%")
              ),
              div(
                class = "file-slot",
                h6("DDI simulation file ", tags$span(class = "badge text-bg-light fw-normal", "optional")),
                p("A second simulation, e.g. with a perpetrator drug, to analyze drug-drug interaction ratios."),
                fileInput(inputId = "DDIselectPKML", label = NULL, placeholder = "No file selected", accept = ".pkml", width = "100%")
              ),
              div(
                class = "file-slot",
                h6("Configuration file ", tags$span(class = "badge text-bg-light fw-normal", "optional")),
                p("Restores the parameters, outputs and analysis settings saved with \"Save configuration\". The simulation files are not part of the configuration and must be selected above."),
                fileInput(inputId = "selectConfiguration", label = NULL, placeholder = "No file selected", accept = ".json", width = "100%")
              ),
              uiOutput("loadedStatus")
            ),
            bslib::card_footer(
              class = "d-flex justify-content-end",
              styledActionButton(inputId = "loadPKML", label = tagList("Load and continue", icon("arrow-right")), class = "btn-primary px-4")
            )
          )
        ),
        bslib::nav_panel_hidden(
          value = "Parameters",
          pageHeading(
            "Select parameters",
            "Tick parameters in the simulation tree, then specify the probability distribution of each one.",
            uiOutput("parameterCount", inline = TRUE)
          ),
          selectionLayout("parameterTree", "Simulation parameters", "parametersUI"),
          wizardFooter(backButton("backToloadPKML"), nextButton("goToOutputs"))
        ),
        bslib::nav_panel_hidden(
          value = "Outputs",
          pageHeading(
            "Select outputs",
            "Tick molecules or observers in the simulation tree, then choose the PK parameters to analyze for each.",
            uiOutput("outputCount", inline = TRUE)
          ),
          selectionLayout("outputTree", "Simulation outputs", "outputsUI"),
          wizardFooter(backButton("backToParameters"), nextButton("goToEvaluation"))
        ),
        bslib::nav_panel_hidden(
          value = "Analyses",
          pageHeading(
            "Run sensitivity analyses",
            "Choose an algorithm, adjust its settings and run it. Results can be inspected here and exported."
          ),
          uiOutput("setupSummary"),
          bslib::navset_card_pill(
            id = "analysisTabs",
            analysisPanel(
              title = "Local sensitivity",
              viewerId = "su",
              intro = "One-at-a-time sensitivity of each PK parameter to small parameter variations, optionally followed by an uncertainty analysis.",
              settings = tagList(
                bslib::input_switch(id = "runSensitivityAnalysisForAllParameters", label = "Run for all constant parameters", value = FALSE),
                numericInput(inputId = "variationRangeNumericInput", label = "Variation range", value = guiDefaultVariationRange, min = 0, max = 1, step = 0.05),
                numericInput(inputId = "numberOfStepsNumericInput", label = "Number of steps", value = 2, min = 1, step = 1),
                numericInput(inputId = "sensitivityThreshold", label = "Minimum sensitivity threshold", value = 0.1, min = 0, step = 0.05),
                bslib::input_switch(id = "runUncertaintyCheckbox", label = "Run uncertainty analysis", value = FALSE),
                conditionalPanel(
                  condition = "input.runUncertaintyCheckbox",
                  numericInput(inputId = "numberOfUncertaintySamples", label = "Uncertainty samples", value = 100, min = 1, step = 1),
                  textInput(inputId = "quantilesTestInput", label = "Quantiles (comma separated)", value = "0.05, 0.25, 0.5, 0.75, 0.95")
                )
              ),
              runId = "startLocalSA",
              runLabel = "Run local sensitivity",
              codeId = "getSUCode",
              exports = exportButtons("saveLocalSAResults", "saveTornadoGGPLOT", "saveTornadoPNG")
            ),
            analysisPanel(
              title = "Sobol",
              viewerId = "sobol",
              intro = "Variance-based global sensitivity indices (first order and total) estimated by quasi-Monte Carlo sampling.",
              settings = numericInput(inputId = "numberOfSamplesGSA", label = "Number of samples", value = 10, min = 2, step = 1),
              runId = "startGSA",
              runLabel = "Run Sobol",
              codeId = "getSobolCode",
              exports = exportButtons("saveGSAResults", "saveGSAGGPLOT", "saveGSAPNG")
            ),
            analysisPanel(
              title = "EFAST",
              viewerId = "efast",
              intro = "Extended Fourier amplitude sensitivity test: first order and total sensitivity indices from frequency-based sampling.",
              settings = numericInput(inputId = "numberOfReSamplesEFAST", label = "Number of re-sampling runs", value = 10, min = 1, step = 1),
              runId = "startEFAST",
              runLabel = "Run EFAST",
              codeId = "getEFASTCode",
              exports = exportButtons("saveEFASTResults", "saveEFASTGGPLOT", "saveEFASTPNG")
            ),
            analysisPanel(
              title = "Morris",
              viewerId = "morris",
              intro = "Elementary effects screening: the mean absolute effect μ* ranks parameter importance, σ indicates non-linearity and interactions.",
              settings = numericInput(inputId = "numberOfSamplesMorris", label = "Number of samples", value = 10, min = 1, step = 1),
              runId = "startMorris",
              runLabel = "Run Morris",
              codeId = "getMorrisCode",
              exports = exportButtons("saveMorrisResults", "saveMorrisGGPLOT", "saveMorrisPNG")
            )
          ),
          wizardFooter(backButton("backToOutputs"))
        )
      )
    )
  )
}

#' @title guiServer
#' @description Server function of the GUI.
#' @noRd
guiServer <- function(input, output, session) {
  downloadIds <- list(
    su = c("saveLocalSAResults", "saveTornadoGGPLOT", "saveTornadoPNG"),
    sobol = c("saveGSAResults", "saveGSAGGPLOT", "saveGSAPNG"),
    efast = c("saveEFASTResults", "saveEFASTGGPLOT", "saveEFASTPNG"),
    morris = c("saveMorrisResults", "saveMorrisGGPLOT", "saveMorrisPNG")
  )
  setDownloadsEnabled <- function(method, enabled) {
    for (id in downloadIds[[method]]) {
      if (enabled) shinyjs::enable(id) else shinyjs::disable(id)
    }
  }
  for (method in names(downloadIds)) {
    setDownloadsEnabled(method, FALSE)
  }

  showError <- function(title, ...) {
    showModal(modalDialog(title = tagList(icon("triangle-exclamation", class = "text-danger"), " ", title), ..., easyClose = TRUE, footer = modalButton("Close")))
  }

  simulations <- new.env()
  # Simulation files are copied here because Shiny may delete an uploaded file when another one is selected
  simulationFolder <- tempfile("simulations")
  dir.create(simulationFolder)
  copyUpload <- function(uploadPath) {
    copyPath <- tempfile("simulation", tmpdir = simulationFolder, fileext = ".pkml")
    error(!file.copy(uploadPath, copyPath), "The uploaded file could not be copied.")
    return(copyPath)
  }
  simulationVersion <- reactiveVal(0)

  # Each selected path is mapped to a key that is safe to use in input ids.
  # Keys are never reused so that inputs left over from a previously loaded simulation cannot leak into new forms.
  keyRegistry <- new.env()
  keyRegistry$counter <- 0
  keyRegistry$keys <- character(0)
  # Values from a loaded configuration, named after the ids of their inputs
  keyRegistry$restored <- list()
  # Observers of the inputs of each key
  keyRegistry$observers <- list()
  pathKey <- function(path) {
    if (!path %in% names(keyRegistry$keys)) {
      keyRegistry$counter <- keyRegistry$counter + 1
      keyRegistry$keys[[path]] <- paste0("k", keyRegistry$counter)
    }
    return(keyRegistry$keys[[path]])
  }
  parameterDefaultsCache <- new.env()

  parameterTypeId <- function(key) paste0("parDist_", key)
  parameterNameId <- function(key) paste0("parName_", key)
  parameterUnitId <- function(key) paste0("parUnit_", key)
  parameterArgumentId <- function(key, type, argument) paste0("parArg_", key, "_", type, "_", argument)
  outputNameId <- function(key) paste0("outName_", key)
  outputPKId <- function(key) paste0("outPK_", key)

  # Value of an input. Before the browser has sent it, this is the value from the loaded configuration or else `default`.
  # An input that was sent may also be NULL, if no PK parameter is ticked.
  inputValue <- function(id, default) {
    value <- input[[id]]
    if (is.null(value) && !id %in% isolate(names(input))) {
      return(keyRegistry$restored[[id]] %||% default)
    }
    return(value)
  }
  currentValue <- function(id, default) isolate(inputValue(id, default))

  # ---- Navigation ----
  currentStep <- reactiveVal(1)
  maxStep <- reactiveVal(1)
  goToStep <- function(step) {
    maxStep(max(maxStep(), step))
    currentStep(step)
    bslib::nav_select(id = "wizard", selected = names(guiSteps)[step])
  }

  output$stepper <- renderUI({
    steps <- lapply(seq_along(guiSteps), function(i) {
      status <- if (i == currentStep()) "active" else if (i <= maxStep()) "complete" else "locked"
      tags$button(
        type = "button",
        class = paste("step", status),
        disabled = if (i > maxStep()) NA,
        onclick = sprintf("Shiny.setInputValue('stepNav', %d, {priority: 'event'})", i),
        span(class = "step-index", if (status == "complete") icon("check") else i),
        span(class = "step-label", guiSteps[[i]])
      )
    })
    div(class = "stepper", steps)
  })

  observeEvent(input$stepNav, {
    if (input$stepNav <= maxStep()) {
      goToStep(input$stepNav)
    }
  })
  observeEvent(input$backToloadPKML, goToStep(1))
  observeEvent(input$backToParameters, goToStep(2))
  observeEvent(input$backToOutputs, goToStep(3))

  # ---- Simulation loading ----
  observeEvent(input$loadPKML, {
    if (!is.null(runningMethod())) {
      showError("An analysis is running", "Please stop the running analysis, or wait until it is finished, before loading another simulation.")
      return()
    }
    if (is.null(input$selectPKML$datapath)) {
      showError("No simulation selected", "Please select a PKML simulation file.")
      return()
    }

    configuration <- NULL
    if (!is.null(input$selectConfiguration$datapath)) {
      configuration <- tryCatch(readGuiConfiguration(input$selectConfiguration$datapath), error = function(e) {
        showError("Could not load configuration", conditionMessage(e))
        return(NULL)
      })
      if (is.null(configuration)) {
        return()
      }
    }

    loaded <- tryCatch(
      withProgress(message = "Loading simulation", value = 0.2, {
        simFile <- copyUpload(input$selectPKML$datapath)
        main <- ospsuite::loadSimulation(filePath = simFile)
        ddiFile <- NULL
        ddi <- NULL
        if (!is.null(input$DDIselectPKML$datapath)) {
          incProgress(0.4, message = "Loading DDI simulation")
          ddiFile <- copyUpload(input$DDIselectPKML$datapath)
          ddi <- ospsuite::loadSimulation(filePath = ddiFile)
        }
        incProgress(0.3, message = "Building simulation trees")
        list(
          sim = main,
          ddi = ddi,
          simFile = simFile,
          ddiFile = ddiFile,
          parameterTree = guiSelectionTree(ospsuite::getSimulationTree(simulationOrFilePath = main, quantityType = "Parameter")),
          outputTree = guiSelectionTree(ospsuite::getSimulationTree(simulationOrFilePath = main, quantityType = c("Molecule", "Observer")))
        )
      }),
      error = function(e) {
        showError("Could not load simulation", p("The selected file could not be loaded as an OSP simulation."), tags$pre(conditionMessage(e)))
        return(NULL)
      }
    )
    if (is.null(loaded)) {
      return()
    }

    simulations$sim <- loaded$sim
    simulations$ddi <- loaded$ddi
    simulations$parameterTree <- loaded$parameterTree
    simulations$outputTree <- loaded$outputTree
    simulations$files <- list(
      sim = loaded$simFile,
      ddi = loaded$ddiFile,
      simName = input$selectPKML$name,
      ddiName = input$DDIselectPKML$name,
      configurationName = input$selectConfiguration$name
    )

    keyRegistry$keys <- character(0)
    keyRegistry$restored <- list()
    for (observers in keyRegistry$observers) {
      lapply(observers, function(observer) observer$destroy())
    }
    keyRegistry$observers <- list()
    rm(list = ls(parameterDefaultsCache), envir = parameterDefaultsCache)
    parameterPaths(character(0))
    outputPaths(character(0))
    for (method in names(downloadIds)) {
      results[[method]] <- NULL
      setDownloadsEnabled(method, FALSE)
    }

    if (!is.null(configuration)) {
      restoreConfiguration(configuration)
    }

    simulationVersion(simulationVersion() + 1)
    shinyjs::show("saveConfigurationPanel")
    # All steps are available for a restored configuration, because its settings are checked again before each run
    maxStep(if (length(outputPaths()) > 0) length(guiSteps) else 2)
    goToStep(2)
  })

  output$loadedStatus <- renderUI({
    req(simulationVersion() > 0)
    files <- simulations$files
    div(
      class = "loaded-status",
      icon("circle-check"),
      paste0(
        "Loaded ", files$simName,
        if (!is.null(files$ddiName)) paste0(" and ", files$ddiName),
        if (!is.null(files$configurationName)) paste0(" with configuration ", files$configurationName)
      )
    )
  })

  output$parameterTree <- shinyTree::renderTree({
    req(simulationVersion() > 0)
    simulations$parameterTree$tree
  })
  output$outputTree <- shinyTree::renderTree({
    req(simulationVersion() > 0)
    simulations$outputTree$tree
  })

  # Quantity paths of the leaves ticked in a shinyTree
  selectedTreePaths <- function(tree, selectionTree) {
    selected <- shinyTree::get_selected(tree = tree, format = "names")
    treePaths <- vapply(selected, function(node) {
      ospsuite::toPathString(c(attr(x = node, "ancestry"), as.character(node)))
    }, character(1))
    paths <- unlist(mget(unique(treePaths), envir = selectionTree$leafPaths, ifnotfound = list(NULL)))
    return(unique(unname(as.character(paths))))
  }

  parameterPaths <- reactiveVal(character(0))
  outputPaths <- reactiveVal(character(0))

  # The selection is only updated when the browser sends a tree. After another simulation is loaded, the inputs still
  # contain the previous trees until the new ones are shown.
  parameterTreeInput <- debounce(reactive(input$parameterTree), 300)
  outputTreeInput <- debounce(reactive(input$outputTree), 300)
  observeEvent(parameterTreeInput(), parameterPaths(selectedTreePaths(parameterTreeInput(), simulations$parameterTree)))
  observeEvent(outputTreeInput(), outputPaths(selectedTreePaths(outputTreeInput(), simulations$outputTree)))

  countBadge <- function(n, singular, plural) {
    span(class = "count-badge", paste(n, if (n == 1) singular else plural, "selected"))
  }
  output$parameterCount <- renderUI(countBadge(length(parameterPaths()), "parameter", "parameters"))
  output$outputCount <- renderUI(countBadge(length(outputPaths()), "output", "outputs"))

  emptyState <- function(iconName, title, text) {
    bslib::card(bslib::card_body(div(class = "empty-state", div(class = "empty-icon", icon(iconName)), h5(title), p(text))))
  }

  # ---- Parameters ----
  parameterDefaults <- function(path) {
    if (!is.null(parameterDefaultsCache[[path]])) {
      return(parameterDefaultsCache[[path]])
    }
    ospParameter <- ospsuite::getParameter(path = path, container = simulations$sim)
    value <- ospParameter$value
    dimension <- ospParameter$dimension
    unit <- ospsuite::getBaseUnit(dimension)

    if (dimension == ospsuite::ospDimensions$`Molecular weight`) {
      value <- ospsuite::toUnit(
        quantityOrDimension = ospsuite::ospDimensions$`Molecular weight`,
        values = value,
        targetUnit = ospsuite::ospUnits$`Molecular weight`$`g/mol`
      )
      unit <- ospsuite::ospUnits$`Molecular weight`$`g/mol`
    }

    units <- ospsuite::getUnitsForDimension(dimension)
    units[units == ""] <- "Unitless"
    if (unit == "") {
      unit <- "Unitless"
    }

    variationDefaults <- function(type) {
      c(guiVariationBounds(type, value, guiDefaultVariations[[type]]), variation = guiDefaultVariations[[type]])
    }
    defaults <- list(
      value = value,
      dimension = dimension,
      unit = unit,
      units = units,
      # The log-uniform distribution that SAParameter gives a parameter without a distribution.
      # A log-uniform distribution needs a positive value, so other parameters default to a uniform one.
      type = if (isTRUE(value > 0)) "LogUniform" else "Uniform",
      arguments = list(
        "Uniform" = variationDefaults("Uniform"),
        "LogUniform" = variationDefaults("LogUniform"),
        "Normal" = list(mean = value, stdv = 1),
        "LogNormal" = list(mean = value, CV = 1)
      )
    )
    parameterDefaultsCache[[path]] <- defaults
    return(defaults)
  }

  parameterCard <- function(path) {
    key <- pathKey(path)
    defaults <- parameterDefaults(path)
    typeId <- parameterTypeId(key)

    distributionForms <- lapply(names(guiDistributionArguments), function(type) {
      arguments <- guiDistributionArguments[[type]]
      # A variation shows the bounds that it sets
      variationValues <- isolate(shownVariationBounds(path, type))
      argumentInputs <- lapply(names(arguments), function(argument) {
        id <- parameterArgumentId(key, type, argument)
        value <- variationValues[[argument]] %||% currentValue(id, defaults$arguments[[type]][[argument]])
        numericInput(inputId = id, label = arguments[[argument]], value = value, width = "100%")
      })
      if (type %in% names(guiDefaultVariations)) {
        id <- parameterArgumentId(key, type, "variation")
        label <- tagList("Variation (%) ", bslib::tooltip(icon("circle-info"), guiVariationDescriptions[[type]], " Entering a minimum or maximum clears it."))
        argumentInputs <- c(list(numericInput(inputId = id, label = label, value = currentValue(id, defaults$arguments[[type]]$variation), min = 0, width = "100%")), argumentInputs)
      }
      conditionalPanel(
        condition = sprintf("input['%s'] === '%s'", typeId, type),
        do.call(bslib::layout_columns, c(list(col_widths = rep(12 / length(argumentInputs), length(argumentInputs))), argumentInputs))
      )
    })

    bslib::card(
      class = "selection-card",
      bslib::card_header(
        span(class = "path-chip", path),
        span(class = "meta", paste0("Nominal ", signif(defaults$value, 4), " ", if (defaults$unit != "Unitless") defaults$unit))
      ),
      bslib::card_body(
        bslib::layout_columns(
          col_widths = c(7, 5),
          textInput(inputId = parameterNameId(key), label = "Display name", value = currentValue(parameterNameId(key), path), width = "100%"),
          selectInput(inputId = typeId, label = "Distribution", choices = names(guiDistributionArguments), selected = currentValue(typeId, defaults$type), width = "100%")
        ),
        bslib::layout_columns(
          col_widths = c(8, 4),
          div(distributionForms),
          selectInput(inputId = parameterUnitId(key), label = "Unit", choices = defaults$units, selected = currentValue(parameterUnitId(key), defaults$unit), width = "100%")
        )
      )
    )
  }

  output$parametersUI <- renderUI({
    paths <- parameterPaths()
    if (length(paths) == 0) {
      return(emptyState("sliders", "No parameters selected", "Tick parameters in the simulation tree to specify their distributions."))
    }
    div(class = "selection-list", lapply(paths, parameterCard))
  })

  # ---- Outputs ----
  outputCard <- function(path) {
    key <- pathKey(path)
    bslib::card(
      class = "selection-card",
      bslib::card_header(span(class = "path-chip", path)),
      bslib::card_body(
        textInput(inputId = outputNameId(key), label = "Display name", value = currentValue(outputNameId(key), path), width = "100%"),
        div(
          class = "pk-pills",
          checkboxGroupInput(
            inputId = outputPKId(key),
            label = "PK parameters",
            choices = guiPKParameterChoices,
            selected = currentValue(outputPKId(key), "C_max"),
            inline = TRUE
          )
        )
      )
    )
  }

  output$outputsUI <- renderUI({
    paths <- outputPaths()
    if (length(paths) == 0) {
      return(emptyState("bullseye", "No outputs selected", "Tick molecules or observers in the simulation tree to choose PK parameters."))
    }
    div(class = "selection-list", lapply(paths, outputCard))
  })

  # ---- Current settings ----
  # Settings of a selected parameter or output as entered by the user, in the form in which they are saved
  # The bounds of a distribution are set by its variation, unless the user entered a bound after the variation
  parameterSettings <- function(path) {
    key <- pathKey(path)
    defaults <- parameterDefaults(path)
    type <- inputValue(parameterTypeId(key), defaults$type)
    unit <- inputValue(parameterUnitId(key), defaults$unit)
    arguments <- lapply(stats::setNames(nm = names(guiDistributionArguments[[type]])), function(argument) {
      inputValue(parameterArgumentId(key, type, argument), defaults$arguments[[type]][[argument]])
    })
    variation <- parameterVariation(key, type)
    if (!is.null(variation)) {
      arguments[c("minimum", "maximum")] <- guiVariationBounds(type, nominalValue(path, unit), variation)
      arguments$variation <- variation
    }
    list(
      path = path,
      displayName = inputValue(parameterNameId(key), path),
      unit = unit,
      distribution = c(list(type = type), arguments)
    )
  }

  # Variation in percent that sets the bounds of a distribution, or NULL if the bounds are set by the user
  parameterVariation <- function(key, type) {
    if (!type %in% names(guiDefaultVariations)) {
      return(NULL)
    }
    id <- parameterArgumentId(key, type, "variation")
    variation <- inputValue(id, guiDefaultVariations[[type]])
    if (isTRUE(boundsEntered[[id]]) || length(variation) != 1 || is.na(variation)) {
      return(NULL)
    }
    return(variation)
  }

  # Nominal value of a parameter in one of its units
  nominalValue <- function(path, unit) {
    defaults <- parameterDefaults(path)
    if (identical(unit, defaults$unit)) {
      return(defaults$value)
    }
    ospUnit <- function(unit) if (unit == "Unitless") "" else unit
    return(ospsuite::toUnit(quantityOrDimension = defaults$dimension, values = defaults$value, targetUnit = ospUnit(unit), sourceUnit = ospUnit(defaults$unit)))
  }

  # ---- Variations ----
  # Names are the ids of variation inputs. TRUE if the user entered a bound of the distribution after its variation.
  boundsEntered <- reactiveValues()

  # Bounds that a valid variation gives a distribution, in the unit of the parameter, or NULL
  variationBounds <- function(path, type) {
    key <- pathKey(path)
    variation <- parameterVariation(key, type)
    if (!isTRUE(variation > 0)) {
      return(NULL)
    }
    return(guiVariationBounds(type, nominalValue(path, inputValue(parameterUnitId(key), parameterDefaults(path)$unit)), variation))
  }

  # The bounds that a variation sets are shown rounded, but used exactly
  shownVariationBounds <- function(path, type) lapply(variationBounds(path, type), signif, digits = 6)

  # Keeps the bounds of the distributions of a parameter and their variations in step:
  # a variation shows its bounds in the inputs of the bounds, and a bound that the user enters clears the variation.
  observeVariations <- function(path) {
    key <- pathKey(path)
    if (!is.null(keyRegistry$observers[[key]])) {
      return()
    }
    keyRegistry$observers[[key]] <- do.call(c, lapply(names(guiDefaultVariations), function(type) {
      variationId <- parameterArgumentId(key, type, "variation")
      showBounds <- function() {
        bounds <- shownVariationBounds(path, type)
        for (argument in names(bounds)) {
          updateNumericInput(session, parameterArgumentId(key, type, argument), value = bounds[[argument]])
        }
      }
      boundObservers <- lapply(c("minimum", "maximum"), function(argument) {
        boundId <- parameterArgumentId(key, type, argument)
        observeEvent(input[[boundId]], {
          if (is.null(parameterVariation(key, type))) {
            return()
          }
          # A bound that the variation showed comes back from the browser
          bound <- shownVariationBounds(path, type)[[argument]]
          if (!is.null(bound) && isTRUE(abs(input[[boundId]] - bound) <= 1e-9 * abs(bound))) {
            return()
          }
          boundsEntered[[variationId]] <- TRUE
          updateNumericInput(session, variationId, value = "")
        }, ignoreInit = TRUE)
      })
      c(
        list(
          observeEvent(input[[variationId]], {
            if (!is.na(input[[variationId]])) {
              boundsEntered[[variationId]] <- FALSE
            }
            showBounds()
          }, ignoreInit = TRUE),
          # The variation is of the nominal value in the unit of the bounds
          observeEvent(input[[parameterUnitId(key)]], showBounds(), ignoreInit = TRUE)
        ),
        boundObservers
      )
    }))
  }
  observeEvent(parameterPaths(), {
    for (path in parameterPaths()) {
      observeVariations(path)
    }
  })

  outputSettings <- function(path) {
    key <- pathKey(path)
    list(
      path = path,
      displayName = inputValue(outputNameId(key), path),
      pkParameters = inputValue(outputPKId(key), "C_max")
    )
  }

  displayNameOrPath <- function(settings) {
    displayName <- trimws(settings$displayName)
    return(if (displayName == "") settings$path else displayName)
  }

  # ---- Saving and restoring the configuration ----
  output$saveConfiguration <- downloadHandler(
    filename = function() {
      simulationName <- sub("\\.pkml$", "", simulations$files$simName, ignore.case = TRUE)
      paste0(sanitizeFileName(simulationName), "_configuration_", timestamp(), ".json")
    },
    content = function(file) {
      writeGuiConfiguration(
        configuration = list(
          simulation = list(file = simulations$files$simName, ddiFile = simulations$files$ddiName),
          parameters = lapply(parameterPaths(), parameterSettings),
          outputs = lapply(outputPaths(), outputSettings),
          analyses = lapply(guiAnalysisSettings, function(inputIds) lapply(inputIds, function(id) input[[id]]))
        ),
        file = file
      )
    }
  )

  # Applies a configuration to the simulation that was just loaded, and tells the user what could not be restored
  restoreConfiguration <- function(configuration) {
    files <- simulations$files
    notes <- list()
    # Without white space between the name and the punctuation that follows it
    name <- function(x) strong(x, .noWS = "outside")
    addNote <- function(...) notes[[length(notes) + 1]] <<- tags$li(...)

    if (configuration$simulation$file != files$simName) {
      addNote("The configuration was saved for the simulation ", name(configuration$simulation$file), ", but is applied to ", name(files$simName), ".")
    }
    savedDDI <- configuration$simulation$ddiFile
    if (!is.null(savedDDI) && !identical(savedDDI, files$ddiName)) {
      addNote("The configuration was saved with the DDI simulation ", name(savedDDI), ", but ", if (is.null(files$ddiName)) "no DDI simulation" else name(files$ddiName), " is selected.")
    }

    restored <- list()
    selected <- list(parameters = character(0), outputs = character(0))
    availablePaths <- function(selectionTree) unlist(as.list(selectionTree$leafPaths))

    parametersInSimulation <- availablePaths(simulations$parameterTree)
    for (parameter in configuration$parameters) {
      path <- parameter$path
      if (!path %in% parametersInSimulation) {
        addNote("Parameter ", name(path), " is not in the simulation and was left out.")
        next
      }
      # The distribution would have a different meaning in another unit
      if (!parameter$unit %in% parameterDefaults(path)$units) {
        addNote("Parameter ", name(path), " was left out because it cannot be specified in the unit ", name(parameter$unit), ".")
        next
      }
      key <- pathKey(path)
      type <- parameter$distribution$type
      restored[[parameterNameId(key)]] <- parameter$displayName
      restored[[parameterUnitId(key)]] <- parameter$unit
      restored[[parameterTypeId(key)]] <- type
      for (argument in names(guiDistributionArguments[[type]])) {
        restored[[parameterArgumentId(key, type, argument)]] <- parameter$distribution[[argument]]
      }
      if (type %in% names(guiDefaultVariations)) {
        # The bounds of a distribution saved without a variation were set by the user
        restored[[parameterArgumentId(key, type, "variation")]] <- parameter$distribution$variation %||% NA_real_
      }
      selected$parameters <- union(selected$parameters, path)
    }

    outputsInSimulation <- availablePaths(simulations$outputTree)
    for (savedOutput in configuration$outputs) {
      path <- savedOutput$path
      if (!path %in% outputsInSimulation) {
        addNote("Output ", name(path), " is not in the simulation and was left out.")
        next
      }
      key <- pathKey(path)
      restored[[outputNameId(key)]] <- savedOutput$displayName
      restored[[outputPKId(key)]] <- savedOutput$pkParameters
      selected$outputs <- union(selected$outputs, path)
    }

    keyRegistry$restored <- restored
    simulations$parameterTree <- tickSelectionTree(simulations$parameterTree, selected$parameters)
    simulations$outputTree <- tickSelectionTree(simulations$outputTree, selected$outputs)
    parameterPaths(selected$parameters)
    outputPaths(selected$outputs)

    for (analysis in names(configuration$analyses)) {
      settings <- configuration$analyses[[analysis]]
      for (setting in names(settings)) {
        id <- guiAnalysisSettings[[analysis]][[setting]]
        value <- settings[[setting]]
        if (is.character(value)) {
          updateTextInput(session, id, value = value)
        } else if (isTRUE(value) || isFALSE(value)) {
          bslib::update_switch(id, value = value, session = session)
        } else {
          updateNumericInput(session, id, value = value)
        }
      }
    }

    if (length(notes) > 0) {
      showModal(modalDialog(
        title = tagList(icon("circle-info", class = "text-warning"), " Please check the loaded configuration"),
        tags$ul(notes),
        easyClose = TRUE,
        footer = modalButton("Close")
      ))
    } else {
      showNotification("Configuration loaded.", type = "message")
    }
  }

  # ---- Building analysis inputs ----
  checkDistributionArguments <- function(type, arguments, displayName, variation = NULL) {
    problem <- NULL
    values <- unlist(arguments)
    if (!is.null(variation) && !(is.finite(variation) && variation > 0)) {
      problem <- "the variation must be a positive percentage"
    } else if (length(values) != length(arguments) || any(!is.finite(values))) {
      problem <- "all distribution values must be numbers"
    } else if (type %in% c("Uniform", "LogUniform") && !(arguments$minimum < arguments$maximum)) {
      problem <- "the minimum must be smaller than the maximum"
    } else if (type == "LogUniform" && !(arguments$minimum > 0)) {
      problem <- "the minimum of a log-uniform distribution must be positive"
    } else if (type == "Normal" && !(arguments$stdv > 0)) {
      problem <- "the standard deviation must be positive"
    } else if (type == "LogNormal" && !(arguments$mean > 0 && arguments$CV > 0)) {
      problem <- "the mean and the coefficient of variation of a log-normal distribution must be positive"
    }
    error(!is.null(problem), paste0("Parameter '", displayName, "': ", problem, "."))
  }

  buildParameterList <- function() {
    parameterList <- lapply(parameterPaths(), function(path) {
      settings <- parameterSettings(path)
      type <- settings$distribution$type
      arguments <- settings$distribution[names(guiDistributionArguments[[type]])]
      displayName <- displayNameOrPath(settings)
      checkDistributionArguments(type, arguments, displayName, variation = settings$distribution$variation)

      SAParameter$new(
        simulation = simulations$sim,
        path = path,
        unit = settings$unit,
        displayName = displayName,
        parameterDistribution = do.call(distribution[[type]], arguments)
      )
    })

    displayNames <- vapply(parameterList, function(par) par$displayName, character(1))
    error(anyDuplicated(displayNames) > 0, paste0("Parameter display names must be unique. Duplicated: ", paste0(unique(displayNames[duplicated(displayNames)]), collapse = ", "), "."))
    return(parameterList)
  }

  buildOutputList <- function() {
    outputList <- list()
    for (path in outputPaths()) {
      settings <- outputSettings(path)
      if (length(settings$pkParameters) == 0) {
        next
      }
      outputList[[path]] <- SAOutput$new(simulation = simulations$sim, path = path, displayName = displayNameOrPath(settings))
      for (pk in settings$pkParameters) {
        outputList[[path]]$addPKParameter(standardPKParameter = pk)
      }
    }

    displayNames <- vapply(outputList, function(op) op$displayName, character(1))
    error(anyDuplicated(displayNames) > 0, paste0("Output display names must be unique. Duplicated: ", paste0(unique(displayNames[duplicated(displayNames)]), collapse = ", "), "."))
    return(outputList)
  }

  checkPathsInDDISimulation <- function(parameterList, outputList) {
    parameterChecks <- checkParametersExistInSimulation(
      simulation = simulations$ddi,
      parameterPaths = vapply(parameterList, function(par) par$path, character(1)),
      simulationName = "DDI simulation"
    )
    outputChecks <- checkOutputsExistInSimulation(
      simulation = simulations$ddi,
      outputPaths = vapply(outputList, function(op) op$path, character(1)),
      simulationName = "DDI simulation"
    )

    missingList <- function(checks, title) {
      missing <- names(checks)[!unlist(checks)]
      if (length(missing) == 0) {
        return(NULL)
      }
      tagList(strong(title), tags$ul(lapply(missing, tags$li)))
    }
    passed <- all(c(unlist(parameterChecks), unlist(outputChecks)))
    if (!passed) {
      showError(
        "Paths missing from DDI simulation",
        missingList(parameterChecks, "Parameters not found in DDI simulation:"),
        missingList(outputChecks, "Outputs not found in DDI simulation:")
      )
    }
    return(passed)
  }

  # Validated parameter and output lists for an analysis run, or NULL after reporting the problem to the user
  collectAnalysisInputs <- function(requireParameters = TRUE) {
    if (requireParameters && length(parameterPaths()) == 0) {
      showError("No parameters selected", "Please select at least one parameter in the Parameters step.")
      return(NULL)
    }
    analysisInputs <- tryCatch(
      list(parameters = buildParameterList(), outputs = buildOutputList()),
      error = function(e) {
        showError("Invalid settings", conditionMessage(e))
        return(NULL)
      }
    )
    if (is.null(analysisInputs)) {
      return(NULL)
    }
    if (length(analysisInputs$outputs) == 0) {
      showError("No outputs selected", "Please select at least one output with at least one PK parameter in the Outputs step.")
      return(NULL)
    }
    if (!is.null(simulations$ddi) && !checkPathsInDDISimulation(analysisInputs$parameters, analysisInputs$outputs)) {
      return(NULL)
    }
    return(analysisInputs)
  }

  observeEvent(input$goToOutputs, {
    parameterList <- tryCatch(buildParameterList(), error = function(e) {
      showError("Invalid parameter settings", conditionMessage(e))
      return(NULL)
    })
    if (!is.null(parameterList)) {
      goToStep(3)
    }
  })

  observeEvent(input$goToEvaluation, {
    if (!is.null(collectAnalysisInputs(requireParameters = FALSE))) {
      goToStep(4)
    }
  })

  output$setupSummary <- renderUI({
    req(simulationVersion() > 0)
    nPK <- sum(vapply(outputPaths(), function(pth) length(outputSettings(pth)$pkParameters), integer(1)))
    bslib::layout_column_wrap(
      width = "220px",
      class = "mb-3",
      bslib::value_box(title = "Simulation", value = simulations$files$simName, showcase = icon("flask"), theme = "primary"),
      bslib::value_box(title = "Parameters", value = length(parameterPaths()), showcase = icon("sliders")),
      bslib::value_box(title = "Outputs", value = paste0(length(outputPaths()), " (", nPK, " PK)"), showcase = icon("bullseye")),
      bslib::value_box(title = "DDI simulation", value = simulations$files$ddiName %||% "None", showcase = icon("pills"))
    )
  })

  # ---- Running analyses ----
  results <- reactiveValues(su = NULL, sobol = NULL, efast = NULL, morris = NULL)

  isWholeNumber <- function(x, minimum) {
    is.numeric(x) && length(x) == 1 && is.finite(x) && x %% 1 == 0 && x >= minimum
  }
  checkWholeNumber <- function(x, label, minimum) {
    if (!isWholeNumber(x, minimum)) {
      showError("Invalid setting", paste0("'", label, "' must be a whole number of at least ", minimum, "."))
      return(FALSE)
    }
    return(TRUE)
  }

  parseQuantiles <- function(text) {
    quantiles <- suppressWarnings(as.numeric(trimws(strsplit(text %||% "", ",")[[1]])))
    if (length(quantiles) == 0 || any(is.na(quantiles)) || any(quantiles < 0 | quantiles > 1)) {
      return(NULL)
    }
    return(quantiles)
  }

  timestamp <- function() {
    format(Sys.time(), "%Y%m%d_%H%M%S")
  }

  runButtonIds <- list(su = "startLocalSA", sobol = "startGSA", efast = "startEFAST", morris = "startMorris")

  # Only one analysis runs at a time, because each one uses all available cores.
  # `runningMethod` is the method of that analysis and `currentRun` its background process, progress bars and settings.
  runningMethod <- reactiveVal(NULL)
  currentRun <- NULL

  # Starts `analysis` in a background process. `progressMessages` are the messages of the progress bars to show,
  # named after the arguments of the analysis function that update them.
  # `acknowledgedWarnings` are warnings of the analysis that the user has already confirmed, which are not shown again.
  startAnalysis <- function(method, label, analysis, arguments, progressMessages, extra = list(), acknowledgedWarnings = character(0)) {
    if (!is.null(currentRun)) {
      # A second click on the same button arrives here if it was made before the button was disabled
      if (currentRun$method != method) {
        showError("An analysis is already running", paste0("Please stop the running analysis (", currentRun$label, "), or wait until it is finished."))
      }
      return()
    }

    message(paste("Starting", label, "..."))
    background <- tryCatch(
      startBackgroundAnalysis(
        analysis = analysis,
        arguments = arguments,
        simulationFile = simulations$files$sim,
        DDIsimulationFile = simulations$files$ddi,
        progressArguments = names(progressMessages)
      ),
      error = function(e) {
        showError(paste(label, "could not be started"), tags$pre(conditionMessage(e)))
        return(NULL)
      }
    )
    if (is.null(background)) {
      return()
    }

    results[[method]] <- NULL
    setDownloadsEnabled(method, FALSE)
    progressBars <- lapply(progressMessages, function(progressMessage) {
      progress <- shiny::Progress$new(session)
      progress$set(message = progressMessage, value = 0, detail = "Preparing...")
      return(progress)
    })
    currentRun <<- c(background, list(method = method, label = label, extra = extra, progressBars = progressBars, progress = NULL, acknowledgedWarnings = acknowledgedWarnings))
    shinyjs::disable(runButtonIds[[method]])
    shinyjs::show(paste0(method, "Stop"))
    runningMethod(method)
  }

  # Cleans up after the current run and returns it
  endRun <- function() {
    run <- currentRun
    currentRun <<- NULL
    for (progress in run$progressBars) {
      progress$close()
    }
    unlink(run$progressFile)
    shinyjs::enable(runButtonIds[[run$method]])
    shinyjs::hide(paste0(run$method, "Stop"))
    runningMethod(NULL)
    return(run)
  }

  # Follows the running analysis
  observe({
    req(runningMethod())
    invalidateLater(500, session)
    isolate({
      # Checked first so that everything the process wrote before it ended is read below
      finished <- !currentRun$process$is_alive()
      relayConsoleOutput(currentRun$process)
      if (finished) {
        finishAnalysis()
      } else {
        updateProgressBars()
      }
    })
  })

  updateProgressBars <- function() {
    progress <- readProgress(currentRun$progressFile, previous = currentRun$progress)
    for (argument in names(progress$latest)) {
      update <- progress$latest[[argument]]
      if (!identical(update, currentRun$progress$latest[[argument]])) {
        currentRun$progressBars[[argument]]$set(value = update$value, detail = update$detail)
      }
    }
    currentRun$progress <<- progress
  }

  finishAnalysis <- function() {
    run <- endRun()
    result <- backgroundResult(run$process)
    if (!is.null(result$error)) {
      showError(
        paste(run$label, "failed"),
        p("Verify whether the PKML model can be successfully run at all points in the specified parameter space."),
        tags$pre(result$error)
      )
      return()
    }
    if (is.null(result$output$Results)) {
      showError(paste(run$label, "returned no results"), "No non-negligible sensitivities were found.")
      return()
    }

    results[[run$method]] <- c(list(output = result$output, dateTime = timestamp()), run$extra)
    setDownloadsEnabled(run$method, TRUE)
    showNotification(paste(run$label, "completed."), type = "message")
    warningMessages <- setdiff(result$warnings, run$acknowledgedWarnings)
    if (length(warningMessages) > 0) {
      showModal(modalDialog(
        title = tagList(icon("triangle-exclamation", class = "text-warning"), " ", paste(run$label, "completed with warnings")),
        lapply(warningMessages, function(warningMessage) tags$pre(style = "white-space: pre-wrap;", warningMessage)),
        easyClose = TRUE,
        footer = modalButton("Close")
      ))
    }
  }

  lapply(names(runButtonIds), function(method) {
    observeEvent(input[[paste0(method, "Stop")]], {
      # The analysis may have finished just before the click
      req(identical(runningMethod(), method))
      currentRun$process$kill()
      run <- endRun()
      message(paste("Stopped", run$label))
      showNotification(paste(run$label, "stopped."), type = "warning")
    })
  })

  # Do not leave an analysis running after the browser window is closed, or after the app is
  # interrupted from the R console, in which case the sessions are not ended
  cleanUp <- function() {
    if (!is.null(currentRun)) {
      currentRun$process$kill()
      unlink(currentRun$progressFile)
      currentRun <<- NULL
    }
    unlink(simulationFolder, recursive = TRUE)
  }
  # Without a session, the callback is registered for the end of the app. It is removed when the session ends,
  # because it would otherwise keep the simulations and results of the session in memory until the app ends.
  removeAppCallback <- onStop(cleanUp, session = NULL)
  session$onSessionEnded(function() {
    cleanUp()
    removeAppCallback()
  })

  # Sobol, EFAST and Morris analyses sample all parameters independently, which cuts the formula of a parameter that
  # depends on another selected parameter. The user is asked to confirm before such an analysis is started.
  # `pendingAnalysis` holds the arguments of `startAnalysis` while the confirmation is shown.
  pendingAnalysis <- NULL

  startSamplingAnalysis <- function(method, label, analysis, arguments, progressMessages) {
    startArguments <- list(method = method, label = label, analysis = analysis, arguments = arguments, progressMessages = progressMessages)
    if (!is.null(currentRun)) {
      do.call(startAnalysis, startArguments)
      return()
    }

    parameterPaths <- vapply(arguments$parameters, function(par) par$path, character(1))
    displayNames <- stats::setNames(vapply(arguments$parameters, function(par) par$displayName, character(1)), parameterPaths)
    dependencies <- tryCatch(
      findSampledParameterDependencies(parameterPaths, simulations$sim, simulations$ddi),
      error = function(e) {
        # The check is repeated by the analysis itself, which then reports the problem
        message(paste("Could not check the dependencies between the selected parameters:", conditionMessage(e)))
        return(NULL)
      }
    )
    if (is.null(dependencies) || nrow(dependencies) == 0) {
      do.call(startAnalysis, startArguments)
      return()
    }

    pendingAnalysis <<- c(startArguments, list(acknowledgedWarnings = sampledParameterDependenciesMessage(dependencies)))
    showModal(modalDialog(
      title = tagList(icon("triangle-exclamation", class = "text-warning"), " Selected parameters depend on each other"),
      p("Some of the selected parameters are computed by a formula from other selected parameters:"),
      tags$table(
        class = "table table-sm",
        tags$thead(tags$tr(tags$th("Upstream parameter"), tags$th("Dependent parameter"))),
        tags$tbody(lapply(seq_len(nrow(dependencies)), function(row) {
          tags$tr(tags$td(displayNames[[dependencies$upstream[row]]]), tags$td(displayNames[[dependencies$dependent[row]]]))
        }))
      ),
      p(
        "The ", label, " samples all selected parameters independently, which replaces these formulas by the sampled values.",
        "The results for an upstream parameter will therefore not include its effect through the dependent parameter."
      ),
      p("To include that effect, cancel and deselect the dependent parameter in the Parameters step."),
      footer = tagList(modalButton("Cancel"), actionButton("confirmPendingAnalysis", "Run anyway", class = "btn-warning"))
    ))
  }

  observeEvent(input$confirmPendingAnalysis, {
    removeModal()
    startArguments <- pendingAnalysis
    pendingAnalysis <<- NULL
    req(startArguments)
    do.call(startAnalysis, startArguments)
  })

  observeEvent(input$startLocalSA, {
    analysisInputs <- collectAnalysisInputs(requireParameters = !isTRUE(input$runSensitivityAnalysisForAllParameters))
    if (is.null(analysisInputs)) {
      return()
    }
    variationRange <- input$variationRangeNumericInput
    if (!(is.numeric(variationRange) && is.finite(variationRange) && variationRange > 0 && variationRange < 1)) {
      showError("Invalid setting", "'Variation range' must lie strictly between 0 and 1.")
      return()
    }
    if (!checkWholeNumber(input$numberOfStepsNumericInput, "Number of steps", 1)) {
      return()
    }
    if (!(is.numeric(input$sensitivityThreshold) && is.finite(input$sensitivityThreshold) && input$sensitivityThreshold >= 0)) {
      showError("Invalid setting", "'Minimum sensitivity threshold' must be a non-negative number.")
      return()
    }
    runUncertainty <- isTRUE(input$runUncertaintyCheckbox)
    quantiles <- parseQuantiles(input$quantilesTestInput)
    if (runUncertainty) {
      if (!checkWholeNumber(input$numberOfUncertaintySamples, "Uncertainty samples", 1)) {
        return()
      }
      if (is.null(quantiles)) {
        showError("Invalid setting", "'Quantiles' must be a comma separated list of numbers between 0 and 1.")
        return()
      }
    }

    customParameters <- analysisInputs$parameters
    if (length(customParameters) == 0) {
      customParameters <- NULL
    }
    startAnalysis(
      method = "su",
      label = "Local sensitivity analysis",
      analysis = "runSU",
      arguments = list(
        runUncertaintyAnalysis = runUncertainty,
        evaluateForAllParameters = isTRUE(input$runSensitivityAnalysisForAllParameters),
        customParameters = customParameters,
        sensitivityThreshold = input$sensitivityThreshold,
        variationRange = variationRange,
        numberOfSensitivityAnalysisSteps = input$numberOfStepsNumericInput,
        quantiles = quantiles %||% c(0.05, 0.5, 0.95),
        outputs = analysisInputs$outputs,
        saveFolder = NULL,
        saveResults = FALSE,
        numberOfUncertaintyAnalysisSamples = input$numberOfUncertaintySamples,
        runParallel = TRUE
      ),
      progressMessages = c(
        list(updateProgressSensitivity = "Computing local sensitivity"),
        if (runUncertainty) list(updateProgressUncertainty = "Computing uncertainty")
      ),
      extra = list(uncertainty = runUncertainty)
    )
  })

  observeEvent(input$startGSA, {
    analysisInputs <- collectAnalysisInputs()
    if (is.null(analysisInputs) || !checkWholeNumber(input$numberOfSamplesGSA, "Number of samples", 2)) {
      return()
    }
    startSamplingAnalysis(
      method = "sobol",
      label = "Sobol sensitivity analysis",
      analysis = "runSobol",
      arguments = list(
        parameters = analysisInputs$parameters,
        outputs = analysisInputs$outputs,
        numberOfSamples = input$numberOfSamplesGSA,
        runParallel = TRUE
      ),
      progressMessages = list(updateProgress = "Computing Sobol sensitivity")
    )
  })

  observeEvent(input$startEFAST, {
    analysisInputs <- collectAnalysisInputs()
    if (is.null(analysisInputs) || !checkWholeNumber(input$numberOfReSamplesEFAST, "Number of re-sampling runs", 1)) {
      return()
    }
    startSamplingAnalysis(
      method = "efast",
      label = "EFAST sensitivity analysis",
      analysis = "runEFAST",
      arguments = list(
        parameters = analysisInputs$parameters,
        outputs = analysisInputs$outputs,
        numberOfResamples = input$numberOfReSamplesEFAST,
        runParallel = TRUE
      ),
      progressMessages = list(updateProgress = "Computing EFAST sensitivity")
    )
  })

  observeEvent(input$startMorris, {
    analysisInputs <- collectAnalysisInputs()
    if (is.null(analysisInputs) || !checkWholeNumber(input$numberOfSamplesMorris, "Number of samples", 1)) {
      return()
    }
    if (input$numberOfSamplesMorris < 2) {
      showNotification(HTML("Evaluation of the Morris interaction effect <em>&sigma;</em> requires 2 or more samples."), type = "warning", duration = 8)
    }
    startSamplingAnalysis(
      method = "morris",
      label = "Morris sensitivity analysis",
      analysis = "runMorris",
      arguments = list(
        parameters = analysisInputs$parameters,
        outputs = analysisInputs$outputs,
        numberOfSamples = input$numberOfSamplesMorris,
        runParallel = TRUE
      ),
      progressMessages = list(updateProgress = "Computing Morris sensitivity")
    )
  })

  # ---- Plots ----
  # Nested plot lists [[output]][[pk]] are flattened into a list of entries labelled "output | pk"
  flattenPlots <- function(plotList) {
    entries <- list()
    for (op in names(plotList)) {
      for (pk in names(plotList[[op]])) {
        entries[[paste(op, pk, sep = "  →  ")]] <- list(output = op, pk = pk, plot = plotList[[op]][[pk]])
      }
    }
    return(entries)
  }

  tornadoPlots <- function(res) {
    plots <- list(Sensitivity = generateTornadoPlot(sensitivityDataFrame = res$output$Results))
    if (isTRUE(res$uncertainty)) {
      plots$Uncertainty <- generateTornadoPlot(sensitivityDataFrame = res$output$Results, generateForUncertaintyAnalysis = TRUE)
    }
    return(plots)
  }

  numberOfPlottedParameters <- function(plt) {
    data <- plt$data
    column <- intersect(c("ParameterDisplayName", "Parameter"), names(data))[1]
    return(max(1, length(unique(data[[column]]))))
  }

  plotMethods <- list(
    su = list(
      label = "local sensitivity",
      plots = tornadoPlots,
      fileLabel = "TornadoPNG",
      height = function(plt) max(380, 140 + 34 * numberOfPlottedParameters(plt)),
      pngSize = function(plt) c(7, max(4, 7 * numberOfPlottedParameters(plt) / 4))
    ),
    sobol = list(
      label = "Sobol",
      plots = function(res) {
        list(
          Sobol = generateSobolBarGraph(gsaResultsDataframe = res$output$Results),
          Lowry = generateLowryPlot(gsaResultsDataframe = res$output$Results)
        )
      },
      fileLabel = "GSAPNG",
      height = function(plt) 520,
      pngSize = function(plt) c(max(5, 7 * numberOfPlottedParameters(plt) / 4), 7)
    ),
    efast = list(
      label = "EFAST",
      plots = function(res) {
        list(
          EFAST = generateEFASTBarGraph(gsaResultsDataframe = res$output$Results),
          Lowry = generateLowryPlot(gsaResultsDataframe = res$output$Results)
        )
      },
      fileLabel = "EFASTPNG",
      height = function(plt) 520,
      pngSize = function(plt) c(max(5, 7 * numberOfPlottedParameters(plt) / 4), 7)
    ),
    morris = list(
      label = "Morris",
      plots = function(res) list(Morris = generateMorrisPlot(morrisResults = res$output$Results)),
      fileLabel = "morrisPNG",
      height = function(plt) 560,
      pngSize = function(plt) c(7, 7)
    )
  )

  plotSets <- lapply(stats::setNames(nm = names(plotMethods)), function(method) {
    reactive({
      res <- results[[method]]
      if (is.null(res)) {
        return(NULL)
      }
      sets <- tryCatch(plotMethods[[method]]$plots(res), error = function(e) {
        showNotification(paste("Could not plot results:", conditionMessage(e)), type = "error")
        return(NULL)
      })
      sets <- lapply(Filter(Negate(is.null), sets), flattenPlots)
      return(Filter(function(set) length(set) > 0, sets))
    })
  })

  lapply(names(plotMethods), function(method) {
    kindId <- paste0(method, "PlotKind")
    selectId <- paste0(method, "PlotSelect")

    selectedPlot <- reactive({
      sets <- plotSets[[method]]()
      req(length(sets) > 0)
      kind <- input[[kindId]]
      if (is.null(kind) || !kind %in% names(sets)) {
        kind <- names(sets)[1]
      }
      entries <- sets[[kind]]
      selected <- input[[selectId]]
      if (is.null(selected) || !selected %in% names(entries)) {
        selected <- names(entries)[1]
      }
      entries[[selected]]$plot
    })

    output[[paste0(method, "ResultsUI")]] <- renderUI({
      sets <- plotSets[[method]]()
      if (length(sets) == 0 && identical(runningMethod(), method)) {
        return(div(
          class = "empty-state",
          div(class = "empty-icon", icon("spinner", class = "fa-spin")),
          h5("Analysis running"),
          p("The results will appear here when the analysis is finished.")
        ))
      }
      if (length(sets) == 0) {
        return(div(
          class = "empty-state",
          div(class = "empty-icon", icon("chart-column")),
          h5("No results yet"),
          p(paste0("Adjust the settings and run the ", plotMethods[[method]]$label, " analysis to see results here."))
        ))
      }
      tagList(
        div(
          class = "viewer-controls",
          if (length(sets) > 1) radioButtons(inputId = kindId, label = "Result", choices = names(sets), inline = TRUE),
          selectInput(inputId = selectId, label = "Output / PK parameter", choices = names(sets[[1]]), width = "420px"),
          span(class = "meta ms-auto mb-3", paste("Run", format(strptime(results[[method]]$dateTime, "%Y%m%d_%H%M%S"), "%d %b %Y, %H:%M")))
        ),
        plotOutput(outputId = paste0(method, "Plot"), height = "auto")
      )
    })

    observeEvent(input[[kindId]], {
      sets <- plotSets[[method]]()
      req(input[[kindId]] %in% names(sets))
      choices <- names(sets[[input[[kindId]]]])
      selected <- if (isTRUE(input[[selectId]] %in% choices)) input[[selectId]] else choices[1]
      updateSelectInput(session, selectId, choices = choices, selected = selected)
    })

    output[[paste0(method, "Plot")]] <- renderPlot(
      {
        selectedPlot()
      },
      height = function() plotMethods[[method]]$height(selectedPlot()),
      res = 96
    )
  })

  # ---- Downloads ----
  sanitizeFileName <- function(x) {
    gsub(pattern = "[^[:alnum:]._-]+", replacement = "-", x = x)
  }

  resultsDownload <- function(method, filePrefix) {
    downloadHandler(
      filename = function() paste0(filePrefix, results[[method]]$dateTime, ".xlsx"),
      content = function(file) writexl::write_xlsx(x = results[[method]]$output, path = file)
    )
  }

  ggplotDownload <- function(method, filePrefix) {
    downloadHandler(
      filename = function() paste0(filePrefix, results[[method]]$dateTime, ".rds"),
      content = function(file) {
        plots <- plotMethods[[method]]$plots(results[[method]])
        # Tornado plots keep their Sensitivity/Uncertainty grouping and the Sobol and EFAST plots their
        # bar graph/Lowry grouping; Morris has a single group, which is unwrapped
        if (method != "su" && length(plots) == 1) {
          plots <- plots[[1]]
        }
        saveRDS(object = plots, file = file)
      }
    )
  }

  pngResolution <- 300

  pngDownload <- function(method) {
    downloadHandler(
      filename = function() paste0(plotMethods[[method]]$fileLabel, "_", results[[method]]$dateTime, ".zip"),
      content = function(file) {
        plotDirectory <- tempfile("plots")
        dir.create(plotDirectory)
        on.exit(unlink(plotDirectory, recursive = TRUE), add = TRUE)

        fileNames <- NULL
        sets <- plotSets[[method]]()
        for (kind in names(sets)) {
          for (entry in sets[[kind]]) {
            fileName <- file.path(plotDirectory, paste0(sanitizeFileName(paste(entry$output, entry$pk, kind, results[[method]]$dateTime, sep = "_")), ".png"))
            size <- plotMethods[[method]]$pngSize(entry$plot)
            withShowtextDpi(pngResolution, ggsave(
              filename = fileName, plot = entry$plot, width = size[1], height = size[2],
              units = "in", dpi = pngResolution, device = "png"
            ))
            fileNames <- c(fileNames, fileName)
          }
        }
        utils::zip(zipfile = file, files = fileNames, flags = "-j9X")
      }
    )
  }

  output$saveLocalSAResults <- resultsDownload("su", "one-at-a-time-results-")
  output$saveTornadoGGPLOT <- ggplotDownload("su", "TornadoGGPLOT_")
  output$saveTornadoPNG <- pngDownload("su")
  output$saveGSAResults <- resultsDownload("sobol", "gsaResults_")
  output$saveGSAGGPLOT <- ggplotDownload("sobol", "GSAGGPLOT_")
  output$saveGSAPNG <- pngDownload("sobol")
  output$saveEFASTResults <- resultsDownload("efast", "efastResults_")
  output$saveEFASTGGPLOT <- ggplotDownload("efast", "EFASTGGPLOT_")
  output$saveEFASTPNG <- pngDownload("efast")
  output$saveMorrisResults <- resultsDownload("morris", "morrisResults_")
  output$saveMorrisGGPLOT <- ggplotDownload("morris", "morrisGGPLOT_")
  output$saveMorrisPNG <- pngDownload("morris")

  # ---- Code generation ----
  codeDownload <- function(filePrefix, analysisCode) {
    downloadHandler(
      filename = function() paste0(filePrefix, timestamp(), ".R"),
      content = function(file) {
        script <- tryCatch(
          writeParametersAndOutputsToFile(parametersList = buildParameterList(), outputsList = buildOutputList()),
          error = function(e) {
            showError("Invalid settings", conditionMessage(e))
            stop(e)
          }
        )
        script <- append(x = script, values = analysisCode())
        con <- file(file, open = "wt", encoding = "UTF-8")
        on.exit(close(con), add = TRUE)
        writeLines(text = script, con = con)
      }
    )
  }

  output$getSUCode <- codeDownload("SUCode_", function() {
    quantiles <- parseQuantiles(input$quantilesTestInput) %||% c(0.05, 0.5, 0.95)
    writeSUFunctionToFile(
      runUncertaintyCheckbox = isTRUE(input$runUncertaintyCheckbox),
      runSensitivityAnalysisForAllParameters = isTRUE(input$runSensitivityAnalysisForAllParameters),
      sensitivityThreshold = input$sensitivityThreshold,
      variationRangeNumericInput = input$variationRangeNumericInput,
      numberOfStepsNumericInput = input$numberOfStepsNumericInput,
      quantilesTestInput = paste0(quantiles, collapse = ", "),
      numberOfUncertaintySamples = input$numberOfUncertaintySamples,
      runParallel = TRUE
    )
  })
  output$getSobolCode <- codeDownload("SobolCode_", function() writeSobolSensitivityFunctionToFile(numberOfSamplesGSA = input$numberOfSamplesGSA))
  output$getEFASTCode <- codeDownload("EFASTCode_", function() writeEFASTSensitivityFunctionToFile(numberOfReSamplesEFAST = input$numberOfReSamplesEFAST))
  output$getMorrisCode <- codeDownload("morrisCode_", function() writeMorrisSensitivityFunctionToFile(numberOfSamples = input$numberOfSamplesMorris))
}
