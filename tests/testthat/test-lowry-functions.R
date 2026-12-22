# Variance-based results data frame mirroring the n = 3 parameter example used
# throughout the "Mathematical overview of variance-based methods" vignette and
# the accompanying publication (Najjar et al., CPT:PSP 2024). The first-order
# indices sum to less than one so that interactions are visible in the Lowry
# plot, as described for the total-effect indices S_i^T >= S_i.
makeGSAResults <- function(firstOrder = c(0.5, 0.3, 0.1),
                           total = c(0.6, 0.35, 0.15),
                           output = "Out1",
                           outputDisplayName = "Plasma",
                           pk = "C_max") {
  parameters <- paste0("p", seq_along(firstOrder))
  rbind(
    data.frame(
      Output = output, OutputDisplayName = outputDisplayName, PK = pk,
      Parameter = parameters, ParameterDisplayName = parameters,
      Measure = "FirstOrder", Value = firstOrder, stringsAsFactors = FALSE
    ),
    data.frame(
      Output = output, OutputDisplayName = outputDisplayName, PK = pk,
      Parameter = parameters, ParameterDisplayName = parameters,
      Measure = "Total", Value = total, stringsAsFactors = FALSE
    )
  )
}

test_that("generateLowryPlot returns one ggplot per output/PK combination", {
  results <- rbind(
    makeGSAResults(pk = "C_max"),
    makeGSAResults(pk = "AUC", firstOrder = c(0.4, 0.4, 0.1), total = c(0.5, 0.45, 0.2))
  )

  plotList <- generateLowryPlot(results)

  expect_named(plotList, "Out1")
  expect_named(plotList$Out1, c("C_max", "AUC"))
  expect_s3_class(plotList$Out1$C_max, "ggplot")
  expect_s3_class(plotList$Out1$AUC, "ggplot")
})

# Bar heights of a Lowry plot, by measure, in the order of the plotted parameters
lowryBars <- function(plt, measure) {
  bars <- plt$data[plt$data$Measure == measure, ]
  bars$Value[order(bars$ParameterRanks)]
}

# Data of the first layer of a Lowry plot drawn from the given geom
lowryLayerData <- function(plt, geomClass) {
  layer <- Filter(function(l) inherits(l$geom, geomClass), plt$layers)[[1]]
  layer$data
}

test_that("getLowryPlot splits each total-effect index into first-order effect and interactions", {
  plt <- getLowryPlot(makeGSAResults(firstOrder = c(0.5, 0.3, 0.1), total = c(0.6, 0.35, 0.15)), "Plasma", "C_max")

  expect_equal(lowryBars(plt, "FirstOrder"), c(0.5, 0.3, 0.1))
  expect_equal(lowryBars(plt, "Interaction"), c(0.1, 0.05, 0.05))
})

test_that("getLowryPlot interactions follow the total-effect indices", {
  # Same first-order indices as above, different total-effect indices
  plt <- getLowryPlot(makeGSAResults(firstOrder = c(0.5, 0.3, 0.1), total = c(0.9, 0.35, 0.11)), "Plasma", "C_max")

  expect_equal(lowryBars(plt, "Interaction"), c(0.4, 0.05, 0.01))
})

test_that("getLowryPlot never draws negative interactions", {
  plt <- getLowryPlot(makeGSAResults(firstOrder = c(0.5, 0.3), total = c(0.45, 0.3)), "Plasma", "C_max")

  expect_equal(lowryBars(plt, "Interaction"), c(0, 0))
})

test_that("getLowryPlot orders the parameters by descending total-effect index", {
  # p2 has the smaller first-order index but the larger total-effect index
  plt <- getLowryPlot(makeGSAResults(firstOrder = c(0.4, 0.1), total = c(0.45, 0.9)), "Plasma", "C_max")

  firstOrderBars <- plt$data[plt$data$Measure == "FirstOrder", ]
  expect_equal(firstOrderBars$Parameter[order(firstOrderBars$ParameterRanks)], c("p2", "p1"))
  expect_equal(plt$scales$get_scales("x")$labels, c("p2", "p1"))
  expect_equal(lowryBars(plt, "Interaction"), c(0.8, 0.05))
})

test_that("getLowryPlot ribbon runs from the cumulative first-order to the capped cumulative total-effect indices", {
  plt <- getLowryPlot(makeGSAResults(firstOrder = c(0.5, 0.3, 0.1), total = c(0.6, 0.35, 0.15)), "Plasma", "C_max")

  ribbon <- lowryLayerData(plt, "GeomRibbon")
  expect_equal(ribbon$ymin, c(0.5, 0.8, 0.9))
  expect_equal(ribbon$ymax, c(0.6, 0.95, 1))
})

test_that("getLowryPlot draws the variance bounds of a single parameter as an error bar", {
  singleParameter <- makeGSAResults(firstOrder = 0.6, total = 0.8)

  expect_no_warning(plt <- getLowryPlot(singleParameter, "Plasma", "C_max"))
  expect_no_warning(ggplot2::ggplot_build(plt))
  expect_equal(lowryBars(plt, "Interaction"), 0.2)
  errorBar <- lowryLayerData(plt, "GeomErrorbar")
  expect_equal(c(errorBar$ymin, errorBar$ymax), c(0.6, 0.8))
})

test_that("getLowryPlot titles the plot with the PK parameter and output display name", {
  plt <- getLowryPlot(makeGSAResults(), "Plasma", "C_max")
  expect_equal(plt$labels$title, "Lowry plot")
  expect_equal(plt$labels$subtitle, "Output: Plasma\nPK: C_max")
})

test_that("generateSobolBarGraph returns one labelled ggplot per output/PK combination", {
  plotList <- generateSobolBarGraph(makeGSAResults())

  expect_named(plotList, "Out1")
  expect_named(plotList$Out1, "C_max")
  expect_s3_class(plotList$Out1$C_max, "ggplot")
  expect_equal(plotList$Out1$C_max$labels$title, "Sobol sensitivity")
})

test_that("generateEFASTBarGraph returns one labelled ggplot per output/PK combination", {
  plotList <- generateEFASTBarGraph(makeGSAResults())

  expect_s3_class(plotList$Out1$C_max, "ggplot")
  expect_equal(plotList$Out1$C_max$labels$title, "EFAST sensitivity")
})

test_that("getGSABarGraph orders the parameters by descending first-order index", {
  # p3 has the largest first-order index and should therefore be the first level
  results <- makeGSAResults(firstOrder = c(0.1, 0.3, 0.6), total = c(0.2, 0.35, 0.7))

  plt <- getGSABarGraph(results, "Plasma", "C_max")
  parameterLevels <- levels(plt$data$Parameter)

  expect_equal(parameterLevels, c("p3", "p2", "p1"))
})

# Fill color drawn for each measure of a plot
drawnFills <- function(plt) {
  measures <- unique(as.character(plt$data$Measure))
  fillScale <- ggplot2::ggplot_build(plt)$plot$scales$get_scales("fill")
  stats::setNames(fillScale$map(measures), measures)
}

test_that("a measure has the same color in the bar graph and the Lowry plot", {
  results <- makeGSAResults()
  barFills <- drawnFills(getGSABarGraph(results, "Plasma", "C_max"))
  lowryFills <- drawnFills(getLowryPlot(results, "Plasma", "C_max"))

  expect_equal(lowryFills[["FirstOrder"]], barFills[["FirstOrder"]])
  expect_false(lowryFills[["Interaction"]] %in% barFills)
  expect_equal(unname(barFills[c("FirstOrder", "Total")]), unname(gsaMeasureColors[c("FirstOrder", "Total")]))
})

test_that("the GUI shows and exports Lowry plots alongside the Sobol and EFAST bar graphs", {
  gsaResults <- rbind(makeGSAResults(pk = "C_max"), makeGSAResults(pk = "AUC"))
  suppressWarnings(shiny::testServer(guiServer, {
    for (method in c("sobol", "efast")) {
      results[[method]] <- list(output = list(Results = gsaResults), dateTime = "20261221_120000")
    }
    session$flushReact()

    expect_named(plotSets$sobol(), c("Sobol", "Lowry"))
    expect_named(plotSets$efast(), c("EFAST", "Lowry"))
    expect_equal(plotSets$sobol()$Lowry[[1]]$plot$labels$title, "Lowry plot")

    # The ggplot download keeps the bar graphs and the Lowry plots apart
    sobolPlots <- readRDS(output$saveGSAGGPLOT)
    expect_named(sobolPlots, c("Sobol", "Lowry"))
    expect_named(sobolPlots$Lowry$Out1, c("C_max", "AUC"))
    expect_equal(sobolPlots$Lowry$Out1$C_max$labels$title, "Lowry plot")
    expect_equal(sobolPlots$Sobol$Out1$C_max$labels$title, "Sobol sensitivity")

    # The PNG download holds a bar graph and a Lowry plot for each output/PK combination
    pngFiles <- utils::unzip(output$saveEFASTPNG, list = TRUE)$Name
    expect_setequal(pngFiles, c(
      "Out1_C_max_EFAST_20261221_120000.png", "Out1_AUC_EFAST_20261221_120000.png",
      "Out1_C_max_Lowry_20261221_120000.png", "Out1_AUC_Lowry_20261221_120000.png"
    ))
  }))
})
