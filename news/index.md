# Changelog

## graphicalMCP 0.1.0

- First release

## graphicalMCP 0.1.1

- Added compilation of vignettes
  ([\#73](https://github.com/openpharma/graphicalMCP/issues/73))
- Removed duplicated columns of “\*” in test values
  ([\#75](https://github.com/openpharma/graphicalMCP/issues/75))

## graphicalMCP 0.1.2

- Updated function documentation
- Updated references

## graphicalMCP 0.2.0

- Corrected typos
- Updated function documentation for CRAN release

## graphicalMCP 0.2.1

- Corrected typos
- First CRAN release

## graphicalMCP 0.2.2

- Updated citations
- Resubmission for first CRAN release

## graphicalMCP 0.2.3

- Included cran-comments.ms in .Rbuildignore
- Resubmission for first CRAN release

## graphicalMCP 0.2.4

- Updated documentation according to issue
  [\#84](https://github.com/openpharma/graphicalMCP/issues/84)
- Resubmission for first CRAN release

## graphicalMCP 0.2.5

CRAN release: 2024-07-13

- Updated adjust_weights_parametric_util.Rd
- Resubmission for first CRAN release

## graphicalMCP 0.2.6

CRAN release: 2024-11-08

- Github repo transferred to openpharma
- Submission for CRAN release

## graphicalMCP 0.2.7

- Added Hochberg-based procedures
- Added internal validations
- Expanded example graphs
- Updated vignettes
- Submission for CRAN release

## graphicalMCP 0.2.8

CRAN release: 2025-05-07

- Corrected urls for references
- Submission for CRAN release

## graphicalMCP 0.2.9

CRAN release: 2026-03-21

- Closed Issue
  [\#90](https://github.com/openpharma/graphicalMCP/issues/90) by
  changing the precision for parametric tests
- Submission for CRAN release

## graphicalMCP 0.3.0

CRAN release: 2026-08-27

- Added group sequential testing for graphical MCPs via
  [`graph_test_shortcut_gsd()`](https://openpharma.github.io/graphicalMCP/reference/graph_test_shortcut_gsd.md),
  which extends
  [`graph_test_shortcut()`](https://openpharma.github.io/graphicalMCP/reference/graph_test_shortcut.md)
  to multiple analyses with per-hypothesis spending functions,
  information fractions, and a `look_back` option to use repeated or
  sequential p-values
- Added spending functions
  [`spending_of()`](https://openpharma.github.io/graphicalMCP/reference/spending_functions.md),
  [`spending_pocock()`](https://openpharma.github.io/graphicalMCP/reference/spending_functions.md),
  [`spending_hsd()`](https://openpharma.github.io/graphicalMCP/reference/spending_functions.md),
  [`spending_linear()`](https://openpharma.github.io/graphicalMCP/reference/spending_functions.md),
  `spending_wt()` (Wang-Tsiatis), and
  [`spending_with_time()`](https://openpharma.github.io/graphicalMCP/reference/spending_with_time.md)
  for a custom spending time
- Added
  [`gs_boundaries()`](https://openpharma.github.io/graphicalMCP/reference/gs_boundaries.md),
  [`gs_corr()`](https://openpharma.github.io/graphicalMCP/reference/gs_corr.md),
  [`repeated_p()`](https://openpharma.github.io/graphicalMCP/reference/repeated_p.md),
  and
  [`sequential_p()`](https://openpharma.github.io/graphicalMCP/reference/sequential_p.md)
- Added vignettes on group sequential testing and on its validation
  against gsDesign and rpact
- Renamed the `Adj. P-value` column to `Adj.p` in
  [`print.graph_report()`](https://openpharma.github.io/graphicalMCP/reference/print.graph_report.md)
- Added a warning in
  [`graph_create()`](https://openpharma.github.io/graphicalMCP/reference/graph_create.md)
  for very small transition weights (Issue
  [\#97](https://github.com/openpharma/graphicalMCP/issues/97))
- Plotting examples, vignettes, and tests are skipped when `igraph` or
  `gMCP` is not installed

## graphicalMCP 0.3.1

CRAN release: 2026-12-08

- Gave an informative error when a graph has lost or has inconsistent
  hypothesis names (e.g. after `graph$hypotheses <- c(0.6, 0.4)`),
  instead of a cryptic downstream failure (Issue
  [\#110](https://github.com/openpharma/graphicalMCP/issues/110))
- [`graph_generate_weights()`](https://openpharma.github.io/graphicalMCP/reference/graph_generate_weights.md)
  is faster, by a factor of about 3 for 4 hypotheses and about 30 for 12
  or more: all intersection hypotheses that delete the same hypothesis
  are now calculated at once instead of one at a time. The weighting
  strategy is unchanged
- The testing and power functions no longer generate the weighting
  strategy during input validation unless there are Hochberg groups,
  which need it to check for uniform weights. Graphs with a single
  hypothesis can now be tested without warnings or errors
- Updated the vignette on generating the closure and the weighting
  strategy: it describes how
  [`graph_generate_weights()`](https://openpharma.github.io/graphicalMCP/reference/graph_generate_weights.md)
  calculates blocks of intersection hypotheses at once, its benchmark of
  approaches to calculating weighting strategies is regenerated and
  extended to 20 hypotheses, and its benchmark of approaches to power
  simulations is regenerated with all approaches simulating the same
  scenario. The vignette no longer needs `lrstat`, `gMCP`, `bench`, or
  `gt` to build, and its graph plot is skipped when `igraph` is not
  installed
- Fixed
  [`graph_calculate_power()`](https://openpharma.github.io/graphicalMCP/reference/graph_calculate_power.md)
  for boundary marginal power values of 0 or 1: Bonferroni testing no
  longer hangs, and Hochberg testing no longer over-rejects, when a
  simulated p-value is exactly 0 or 1 (Issue
  [\#47](https://github.com/openpharma/graphicalMCP/issues/47))
- [`graph_calculate_power()`](https://openpharma.github.io/graphicalMCP/reference/graph_calculate_power.md)
  now requires `alpha` to be strictly between 0 and 1, since marginal
  power is undefined at `alpha` of 0 or 1 (previously these produced an
  error or silently wrong power) (Issue
  [\#47](https://github.com/openpharma/graphicalMCP/issues/47))
- [`graph_calculate_power()`](https://openpharma.github.io/graphicalMCP/reference/graph_calculate_power.md)
  is faster for Bonferroni tests: the shortcut procedure is now applied
  to all simulations at once instead of one simulation at a time.
  Results are unchanged, including under a given seed
- Removed `spending_wt()` (breaking change). It is not an alpha spending
  function in the usual sense: the alpha spent at an analysis depends on
  the information fractions of all analyses, including the final one, so
  it cannot be used at an interim analysis on its own. Its result was
  also random for three or more analyses, which made a test fail on
  R-devel after a change in
  [`stats::uniroot()`](https://rdrr.io/r/stats/uniroot.html). Use
  [`spending_of()`](https://openpharma.github.io/graphicalMCP/reference/spending_functions.md),
  [`spending_pocock()`](https://openpharma.github.io/graphicalMCP/reference/spending_functions.md),
  or
  [`spending_hsd()`](https://openpharma.github.io/graphicalMCP/reference/spending_functions.md)
  instead; any function of `alpha` and `info_frac` can still be passed
  as `spending_fn`
- [`graph_test_closure()`](https://openpharma.github.io/graphicalMCP/reference/graph_test_closure.md)
  now reports adjusted p-values without rounding, as
  [`graph_test_shortcut()`](https://openpharma.github.io/graphicalMCP/reference/graph_test_shortcut.md)
  does. Rounding to 10 decimal places is applied only when adjusted
  p-values are compared with `alpha`, so rejection decisions are
  unchanged and reported adjusted p-values change by at most 5e-11.
  Accordingly,
  [`adjust_p_bonferroni()`](https://openpharma.github.io/graphicalMCP/reference/adjust_p.md),
  [`adjust_p_parametric()`](https://openpharma.github.io/graphicalMCP/reference/adjust_p.md),
  [`adjust_p_simes()`](https://openpharma.github.io/graphicalMCP/reference/adjust_p.md),
  and
  [`adjust_p_hochberg()`](https://openpharma.github.io/graphicalMCP/reference/adjust_p.md)
  no longer round their results

## graphicalMCP (development version)

- [`graph_calculate_power()`](https://openpharma.github.io/graphicalMCP/reference/graph_calculate_power.md)
  is faster for Simes, Hochberg, and parametric tests. The closed test
  procedure is now applied to all simulations at once instead of one
  simulation at a time. The shortcut procedure with Bonferroni tests is
  applied first, because these tests reject every hypothesis that it
  rejects, and only the remaining hypotheses are tested with the
  intersection hypotheses among them. With 100,000 simulations for a
  Holm graph, power for Simes or Hochberg tests is calculated about 30
  to 45 times faster for 4 hypotheses and about 75 to 120 times faster
  for 10 hypotheses. Parametric tests gain less (about 2 to 7 times
  faster for 4 to 6 hypotheses), because the calculation of their
  critical values is unchanged. Results are unchanged, including under a
  given seed
- [`graph_calculate_power()`](https://openpharma.github.io/graphicalMCP/reference/graph_calculate_power.md)
  now applies each function in `sim_success` once to each distinct set
  of rejected hypotheses instead of once to each simulation. Results are
  unchanged
- [`graph_calculate_power()`](https://openpharma.github.io/graphicalMCP/reference/graph_calculate_power.md)
  now reports the Monte Carlo standard errors of all power values. They
  are in the new element `standard_error` of its result, which has the
  same elements as `power`, and are printed next to the power values. A
  standard error shows how much a power value varies from one run of
  simulations to another, which helps to choose the number of
  simulations. Power values are unchanged
- [`graph_calculate_power()`](https://openpharma.github.io/graphicalMCP/reference/graph_calculate_power.md)
  now gives a warning if a function in `sim_success` does not return a
  single non-missing value for each simulation. Such a function
  previously gave a power value which is `NA` or not a proportion of
  simulations without any notice. Power values are unchanged
