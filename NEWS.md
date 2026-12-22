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
