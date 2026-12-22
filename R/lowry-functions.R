# Fill colors of the sensitivity measures, shared by the bar graphs and the Lowry plots so that a
# measure has the same color in both. First order and total are the default ggplot2 colors of the
# two measures of the bar graphs.
gsaMeasureColors <- c(FirstOrder = "#F8766D", Total = "#00BFC4", Interaction = "#C77CFF")


#' @title generateLowryPlot
#' @description Function to generate Lowry plots of Sobol or EFAST sensitivity analysis results.
#' @param gsaResultsDataframe Sobol or EFAST results returned by the `runSobol` or `runEFAST` functions, respectively.
#' @return A list of ggplot Lowry plots, one corresponding to each output path/PK parameter combination.
#' @keywords internal
generateLowryPlot <- function(gsaResultsDataframe) {
  return(generateGSABarGraph(gsaResultsDataframe = gsaResultsDataframe, plottingFunction = getLowryPlot))
}


#' @title getLowryPlot
#' @description Function to build a Lowry plot in ggplot for a specific output and PK parameter.
#' The parameters are ordered by decreasing total-effect index. The bar of each
#' parameter is its total-effect index, split into its first-order index and its
#' interactions with the other parameters (the total-effect index minus the
#' first-order index). The ribbon bounds the share of the output variance
#' explained by the parameters up to and including each parameter: from the
#' cumulative sum of the first-order indices, which assumes no interactions, to
#' the cumulative sum of the total-effect indices, capped at one. See McNally,
#' Cotton and Loizou (2011), Frontiers in Pharmacology 2:31.
#' @param df Sobol or EFAST results dataframe.
#' @param outputDisplayName String. The display name of the output.
#' @param pk String. The name of the PK parameter
#' @return A ggplot Lowry plot for a specific output path and PK parameter combination.
#' @keywords internal
getLowryPlot <- function(df, outputDisplayName, pk) {
  firstOrder <- df[df$Measure == "FirstOrder", ]
  total <- df[df$Measure == "Total", ]
  total <- total[match(firstOrder$Parameter, total$Parameter), ]
  parameterOrder <- order(-total$Value, -firstOrder$Value)
  firstOrder <- firstOrder[parameterOrder, ]
  total <- total[parameterOrder, ]
  ranks <- seq_len(nrow(firstOrder))

  barColumns <- c("Parameter", "ParameterDisplayName")
  firstOrderBars <- cbind(firstOrder[, barColumns], ParameterRanks = ranks, Measure = "FirstOrder", Value = firstOrder$Value)
  interactionBars <- cbind(firstOrder[, barColumns], ParameterRanks = ranks, Measure = "Interaction", Value = pmax(total$Value - firstOrder$Value, 0))
  dfBar <- rbind(firstOrderBars, interactionBars)
  dfBar$Measure <- factor(dfBar$Measure, levels = c("Interaction", "FirstOrder"))

  lowerBound <- cumsum(firstOrder$Value)
  upperBound <- pmin(1, cumsum(total$Value))
  dfRibbon <- data.frame(
    ParameterRanks = ranks,
    ymin = lowerBound,
    ymax = upperBound,
    ymean = (lowerBound + upperBound) / 2
  )

  plt <- ggplot(data = dfBar) +
    geom_bar(
      mapping = aes(
        x = ParameterRanks,
        y = Value,
        fill = Measure
      ),
      stat = "identity",
      color = "black"
    ) +
    scale_fill_manual(values = gsaMeasureColors, breaks = c("Interaction", "FirstOrder"))

  # A ribbon over a single parameter has no width, so it is drawn as an error bar instead
  if (length(ranks) > 1) {
    plt <- plt +
      geom_ribbon(
        data = dfRibbon,
        mapping = aes(x = ParameterRanks, ymin = ymin, ymax = ymax),
        alpha = 0.5
      ) +
      geom_line(
        data = dfRibbon,
        mapping = aes(x = ParameterRanks, y = ymean)
      )
  } else {
    plt <- plt + geom_errorbar(
      data = dfRibbon,
      mapping = aes(x = ParameterRanks, ymin = ymin, ymax = ymax),
      width = 0.3
    )
  }

  plt <- plt + scale_x_continuous(
    name = "Parameter",
    labels = firstOrder$ParameterDisplayName,
    breaks = ranks
  )

  plt <- plt + scale_y_continuous(name = "First order effects and interactions")
  plt <- plt + theme(axis.text.x = element_text(angle = 90, hjust = 1))
  plt <- plt + ggtitle(label = "Lowry plot", subtitle = paste0("Output: ", outputDisplayName, "\nPK: ", pk))
  return(plt)
}




#' @title generateSobolBarGraph
#' @description Function to generate a bar graph of Sobol sensitivity analysis results.
#' @param gsaResultsDataframe Sobol results returned by the `runSobol` function.
#' @return A list of ggplot bar graphs, one corresponding to each output path/PK parameter combination.
#' @export
generateSobolBarGraph <- function(gsaResultsDataframe) {
  plotList <- generateGSABarGraph(gsaResultsDataframe = gsaResultsDataframe, plottingFunction = getSobolBarGraph)
  return(plotList)
}



#' @title generateEFASTBarGraph
#' @description Function to generate a bar graph of EFAST sensitivity analysis results.
#' @param gsaResultsDataframe EFAST results returned by the `runEFAST` function.
#' @return A list of ggplot bar graphs, one corresponding to each output path/PK parameter combination.
#' @export
generateEFASTBarGraph <- function(gsaResultsDataframe) {
  plotList <- generateGSABarGraph(gsaResultsDataframe = gsaResultsDataframe, plottingFunction = getEFASTBarGraph)
  return(plotList)
}


#' @title generateGSABarGraph
#' @description Function to generate a bar graph of Sobol or EFAST sensitivity analysis results.
#' @param gsaResultsDataframe Sobol or EFAST results returned by the `runSobol` or `runEFAST` functions, respectively.
#' @param plottingFunction The name of the function to use for plotting. Choose either `getSobolBarGraph` for Sobol results or `getEFASTBarGraph` for EFAST results.
#' @return A list of ggplot bar graphs, one corresponding to each output path/PK parameter combination.
#' @keywords internal
generateGSABarGraph <- function(gsaResultsDataframe,plottingFunction) {
  plotList <- list()
  for (op in unique(gsaResultsDataframe[["Output"]])) {
    plotList[[op]] <- list()
    for (pk in unique(gsaResultsDataframe[["PK"]][gsaResultsDataframe[["Output"]] == op])) {
      df <- gsaResultsDataframe[gsaResultsDataframe$Output == op & gsaResultsDataframe$PK == pk, ]
      outputDisplayName <- unique(df$OutputDisplayName)[1]
      plotList[[op]][[pk]] <- plottingFunction(df, outputDisplayName, pk)
    }
  }
  return(plotList)
}



#' @title generateBarGraph
#' @description Function to generate a bar graph of Sobol or EFAST sensitivity analysis results.
#' @param df Sobol or EFAST results dataframe.
#' @param outputDisplayName String. The display name of the output.
#' @param pk String. The name of the PK parameter
#' @return A list of ggplot bar graph plots, one corresponding to each output path/PK parameter combination.
#' @keywords internal
getGSABarGraph <- function(df, outputDisplayName, pk) {
  parameterOrder <- df[df$Measure == "FirstOrder", ]$Parameter[order(-df$Value[df$Measure == "FirstOrder"])]
  df$Parameter <- factor(df$Parameter, levels = parameterOrder)
  plt <- ggplot(data = df) +
    geom_bar(
      mapping = aes(
        x = Parameter,
        y = Value,
        fill = Measure
      ),
      stat = "identity",
      color = "black",
      position = position_dodge(0.8)
    ) +
    scale_fill_manual(values = gsaMeasureColors, breaks = c("FirstOrder", "Total")) +
    theme(axis.text.x = element_text(
      angle = 90,
      hjust = 1
    ))

  xlabels <- unique(df[, c("Parameter", "ParameterDisplayName")])$ParameterDisplayName
  names(xlabels) <- unique(df[, c("Parameter", "ParameterDisplayName")])$Parameter
  plt <- plt + scale_x_discrete(labels = xlabels)
  return(plt)
}


#' @title getSobolBarGraph
#' @description Function to generate a bar graph of Sobol sensitivity analysis results.
#' @param df Sobol results dataframe.
#' @param outputDisplayName String. The display name of the output.
#' @param pk String. The name of the PK parameter
#' @return A list of ggplot bar graph plots, one corresponding to each output path/PK parameter combination.
#' @keywords internal
getSobolBarGraph <- function(df, outputDisplayName, pk) {
  plt <- getGSABarGraph(df, outputDisplayName, pk)
  plt <- plt + ggtitle(label = paste("Sobol sensitivity"), subtitle = paste0("Output: ", outputDisplayName, "\nPK: ", pk))
  return(plt)
}

#' @title getEFASTBarGraph
#' @description Function to generate a bar graph of EFAST sensitivity analysis results.
#' @param df EFAST results dataframe.
#' @param outputDisplayName String. The display name of the output.
#' @param pk String. The name of the PK parameter
#' @return A list of ggplot bar graph plots, one corresponding to each output path/PK parameter combination.
#' @keywords internal
getEFASTBarGraph <- function(df, outputDisplayName, pk) {
  plt <- getGSABarGraph(df, outputDisplayName, pk)
  plt <- plt + ggtitle(label = paste("EFAST sensitivity"), subtitle = paste0("Output: ", outputDisplayName, "\nPK: ", pk))
  return(plt)
}

