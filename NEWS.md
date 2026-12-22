# ospsuite.globalsensitivity (development version)

* Redesigned the `runGUI()` app as a four-step wizard built with `bslib`:
  searchable simulation trees, per-quantity forms that update as the selection
  changes, in-app plots of the results of each analysis, and validation of all
  settings before a run.
* Fixed `runGUI()` bugs: Sobol, EFAST and Morris runs no longer start without
  any selected parameters; a failed run no longer crashes the app; progress bars
  of local sensitivity runs with uncertainty analysis are closed; downloaded
  tornado plots reflect the uncertainty setting used for the run; PNG exports no
  longer write files to the working directory or fail when plotting results for
  all constant parameters; loading an invalid PKML file shows an error instead of
  crashing the app.
* Added a button to the `runGUI()` app to stop a running analysis. Analyses now
  run in a background R process, so the app also stays usable during a run.
* The configuration of the `runGUI()` app (selected parameters and outputs with
  their settings, and the settings of the analyses) can be saved to a JSON file
  and loaded again in a later session.
* A parameter newly selected in the `runGUI()` app gets the log-uniform
  distribution that the local sensitivity analysis gives the parameters it
  analyzes without a distribution: from the nominal value divided by 1.2 to the
  nominal value multiplied by 1.2, for the default variation range of 0.2. It was
  a uniform distribution from 0.9 to 1.1 times the nominal value. Parameters
  whose value is not positive get a uniform distribution from the nominal value
  minus 20% of it to the nominal value plus 20% of it.
* The bounds of a uniform or log-uniform distribution in the `runGUI()` app can
  also be set by a variation in percent of the nominal value: plus and minus the
  percentage for a uniform distribution, and multiplied and divided by 1 plus the
  percentage for a log-uniform one. Whichever was entered last, the variation or
  a bound, sets the bounds. The variation is saved in the configuration.
* The `runGUI()` app can show a Lowry plot of the results of Sobol and EFAST
  analyses in place of their bar graphs, and adds it to the ggplot and PNG
  downloads as separate plots. The ggplot download of these analyses is now a
  list with one element for the bar graphs and one for the Lowry plots.
* Fixed the text of the plots in the PNG downloads of the `runGUI()` app being
  about a third of its size. The `tlf` package, loaded with `ospsuite`, turns on
  `showtext`, which drew the text for a 96 dpi screen in the 300 dpi PNG files.
  The R code that the app generates for an analysis sets the `showtext`
  resolution to 300 dpi as well, to match `ggsave()`.
* Fixed the Lowry plot, which split the bar of every parameter into its
  first-order index and the same interaction term, one minus the sum of all
  first-order indices, and ignored the total-effect indices. Each bar is now the
  total-effect index of the parameter, split into its first-order index and its
  interactions; the parameters are ordered by decreasing total-effect index; and
  the ribbon runs from the cumulative sum of the first-order indices to the
  cumulative sum of the total-effect indices, capped at one. First-order
  indices have the same color in the Lowry plot as in the bar graphs, and
  interactions a color of their own.

* Fixed `runSU()` freezing formula parameters. Setting every analyzed parameter
  to the median of its distribution replaced the formula of each formula
  parameter by a constant, so a parameter no longer responded when an analyzed
  parameter on which it depends was perturbed, and the indirect effect was
  missing from the sensitivity and uncertainty results. Formula parameters whose
  median equals their formula value now stay on their formula and are only held
  fixed while they are perturbed themselves. A formula parameter with a
  different median is still held fixed at that median, with a warning if a
  parameter on which it depends is analyzed as well. `runSU()` now also restores
  the simulation, including its formulas, when it exits.

* `runSobol()`, `runEFAST()` and `runMorris()` warn when a selected parameter is
  computed by a formula from another selected parameter. These analyses sample
  all parameters independently, so the results for the upstream parameter do not
  include its effect through the dependent parameter. The warning names each
  pair, so that one of the two can be deselected. The `runGUI()` app shows the
  pairs before such an analysis is started and asks whether to run it anyway.
* Warnings raised by an analysis started from the `runGUI()` app are shown in
  the app when the analysis has ended.

# ospsuite.globalsensitivity 1.0.0

First release of the package.
