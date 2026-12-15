# InterconectaR 1.5.0

## New function

* `ega_report_word()`: saves the report of `ega_report()` as a Word document with the layout of the
  ExGraf report: title, date, data analysis, results by subsection and references, in APA 7 format
  (Times New Roman 12, double spacing, first-line indent, hanging indent and italics in the
  references). It draws and inserts the figures (response distribution, network, item stability,
  hierarchical structure) and an APA table of the standardized network loadings. Needs `officer`
  (added to Suggests).

## Changes in `ega_report()`

* New optional inputs, so the report covers what ExGraf reports: `data` (preliminary item analysis:
  percentage in the lowest and highest option, 15% floor and ceiling criterion), `uva`
  (`EGAnet::UVA()`), `hier` (`EGAnet::hierEGA()`) and `wording` (`EGAnet::riEGA()`). Four references
  were added to the closed list after checking them in Crossref (Terwee et al., 2007; Christensen
  et al., 2023; Jimenez et al., 2025; Garcia-Pardina et al., 2024).
* The results come back by subsection in `results_sections` (preliminary item analysis,
  dimensionality, network loadings, stability, invariance, additional analyses), and the text
  mentions each figure and table by its number. `results` still holds the whole section.
* Fixed: the facts of `invariance()` sent the network of each group instead of the group labels; they
  now send the labels and the size of each group, and the request is about four times smaller.
* Fixed: bootEGA was reported as different from EGA when the same communities had other numbers.

# InterconectaR 1.4.0

## New function

* `ega_report()`: drafts the data analysis and results sections of an exploratory graph analysis from
  the objects of `EGAnet::EGA()`, and optionally `bootEGA()` and `invariance()`, with Claude
  (Claude Haiku 5.5 by default, or Claude Opus 5.5 with `model = "opus"`), in Spanish or English.
  The numbers are read in R and sent as fixed facts; the model only writes the prose. It may cite only a
  closed list of references checked against Crossref, and the reference list is assembled in R from the
  citations found in the text. The key is read from `ANTHROPIC_API_KEY`. New imports: `httr2`,
  `jsonlite`.

# InterconectaR 1.3.0

## New function

* `stability_summary()`: item stability (`EGAnet::itemStability()`) and structural consistency
  (`EGAnet::dimensionStability()`) from a `bootEGA()` result in one call, as two rounded tables and two
  bar plots with a dashed reference line at `cutoff` (0.70 by default), with the theme and community
  colours of the `EGAnet` plots. Printing the result shows both tables.

# InterconectaR 1.2.0

## New function

* `plot_item_allocation()`: plots the `all.dimensions` table of `EGAnet::itemStability()`, that is,
  the share of bootstrap replicates in which each item falls in each community. It keeps the look of
  the `EGAnet` item stability plot (theme, item order and community colours); each bar is one item and
  adds up to 1. `EGAnet` stores this table but does not plot it.

# InterconectaR 1.1.0

## New functions to prepare the data before estimating a network

* `missing_summary()`: blanks per item and per person, incomplete questionnaires and, with `group`,
  whether the people with blanks differ by group (chi-squared test).
* `floor_ceiling()`: percentage of people in the lowest and highest option of each item, the least used
  option and the skewness, with a flag above `cutoff`.
* `compare_correlations()`: the same EGA with Pearson, Spearman and `"auto"` (polychoric or tetrachoric):
  dimensions, edges and edges shared with the `"auto"` network.
* `redundant_pairs()`: item pairs with weighted topological overlap (wTO) above `cut_off`, from
  `EGAnet::UVA()`, with their correlation and the size of the redundancy.

# InterconectaR 1.0.1

First version submitted to CRAN.

* `plot_networks_by_group()` restores `par()` with an immediate `on.exit()` call and always
  closes its temporary device; the NetPowerLab app restores the user's `par()` after the plot.

* The SemPowerLab application (`run_sempowerlab()`), added during development, moved to the
  PsyMetricTools package, which covers latent variable models. `semPower` is no longer
  suggested.

## New functions

* New `run_netpowerlab()`: launches the NetPowerLab Shiny application, which plans the sample
  size of a network study by wrapping `bootnet::netSimulator()` and `powerly::powerly()`.
  The reference network is built block by block (one block per instrument) and acts as the
  effect size; the app also writes the reproducible script and a draft of the Participants
  section. `shiny`, `bslib` and `powerly` moved into Suggests.
* New `sample_size_EGA_montecarlo()`, with `sample_size_EGA_control()`,
  `make_likert_thresholds()`, `plot_sample_size_EGA_montecarlo()`, `plot_power_curve_ci()`,
  `plot_failure_decomposition()`, `show_recommendation()` and `show_plots()`: a priori sample
  size for EGA through Monte Carlo simulation.

## Bug fixes

* NetPowerLab ran powerly with an increasing curve for specificity, which falls as N grows. It
  now reports a recommendation only when powerly converged and the value is not at the top of
  the range, and the script and paragraph follow the network and settings actually simulated.
* `sample_size_EGA_control()` merged nested lists: `control = list(targets = list(ari = .80))`
  silently kept the default `edge_correlation` target. Entries now replace the defaults.
* `sample_size_EGA_montecarlo()`: items that EGA leaves without a community no longer inflate
  the ARI; bootstrap resamples that never reach the target are treated as censored instead of
  dropped, so the upper CI bound is no longer understated; the bootstrap CI is reproducible
  with `parallel = TRUE`; a non positive definite partial network stops with a message that
  gives the admissible edge weight; the sensitivity sweep skips the edge-threshold runs when no
  target depends on them and compares every row with the main run.
* `optimize_leiden_resolution()` treated untested resolutions (after an early stop) as having
  TEFI = 0, could choose one of them as the best, and misaligned the models with their rows in
  `comparison` when a resolution failed.
* `plot_lvm()` labelled residual correlations as residual partial correlations, and did not
  restore the graphical parameters.
* `plot_latent_network_diagram()` called `getmatrix()` without importing it, so psychonetrics
  models failed unless psychonetrics was attached.
* `compute_netScores()` wrote to the global environment when the stability step failed.
* `convert_EGA_to_df()` returned `NA` as the algorithm for EGAnet 2.x results.
* `mgm_error_metrics()` passed `levels` instead of `level` to `mgm::mgm()`.

## CRAN compliance

* No function assigns into the global environment: the `print` methods for `silent_gg` and
  `silent_plot` are now registered by the package.
* Nothing is written to disk by default: `plot_latent_network_diagram()` requires
  `output_path`.
* Functions report progress with `message()` instead of `cat()`, and `compute_netScores()` only
  asks for dimension names in interactive sessions.
* No fixed seeds inside functions: `boot_and_evaluate()`, `refine_items_by_stability()` and
  `compute_netScores()` default to `seed = NULL`; the user's `future` plan is restored on exit;
  parallel defaults use at most 2 cores.
* Every exported function documents its return value and has a runnable example.
* `reshape2` and `stringr` are no longer needed; `viridis` moved to Suggests; `psychonetrics`
  added to Suggests. Requires R >= 4.1.0.

# InterconectaR 1.0.0

* Initial release (GitHub only).
* 40 functions for network analysis and psychometric modeling.
* Tools for centrality calculation, bridge metrics, and community structure visualization.
* Support for group network comparison and Mixed Graphical Models (MGM).
* Exploratory Graph Analysis (EGA) integration via EGAnet.
* Bootstrap evaluation of network estimation algorithms.
* Advanced visualization functions for network plots with R2 rings, Cleveland dot plots, and bullet charts.
