# Version 0.3.1

- This is the eleventh submission to CRAN.
- This release fixes the check errors currently shown for the released version
  (0.3.0) on the r-devel Linux flavors. They come from a unit test of
  `spending_wt()`, whose result depends on random numbers: R-devel r91014
  changed how many times `uniroot()` calls its function, which changed the
  random numbers used in the test. `spending_wt()` has been removed, and three
  other unit tests that compare results of randomized integration now use
  tolerances that match the integration error.
- `graph_generate_weights()` and `graph_calculate_power()` are faster, and
  `graph_test_closure()` now reports adjusted p-values without rounding.

## R CMD check results

0 errors | 0 warnings | 0 notes

# Version 0.3.0

- This is the tenth submission to CRAN. This is a resubmission: the previous
  submission's incoming check flagged one NOTE for the `print.power_report`
  example running longer than 10 seconds. The number of simulations in that
  example has been reduced (matching the `graph_calculate_power` example), so it
  now runs in a fraction of a second.
- This release adds group sequential testing for graphical multiple comparison
  procedures via `graph_test_shortcut_gsd()`, with spending functions and the
  supporting functions `gs_boundaries()`, `gs_corr()`, `repeated_p()`, and
  `sequential_p()`, plus two new vignettes (including validation against the
  gsDesign and rpact packages).
- The check errors currently shown for the released version (0.2.9) come from a
  Suggests-only unit test comparing adjusted p-values against the lrstat
  package, which broke when lrstat 0.3.3 changed its `fadjp*` interface. This
  release updates that test for the lrstat 0.3.3 interface (coordinated with its
  maintainer); it runs only when lrstat (>= 0.3.3) is installed.

## R CMD check results

0 errors | 0 warnings | 0 notes

# Version 0.2.9

- This is the ninth submission to CRAN.
- Closed Issue #90 by changing the precision for parametric tests

## R CMD check results

0 errors | 0 warnings | 0 notes

# Version 0.2.8

- This is the eighth submission to CRAN.
- Corrected urls of references

## R CMD check results

0 errors | 0 warnings | 0 notes

# Version 0.2.7

- This is the seventh submission to CRAN.
- Added Hochberg tests
- Added interval validation

## R CMD check results

0 errors | 0 warnings | 0 notes

# Version 0.2.6

- This is the sixth submission to CRAN.
  + Updated links since the repository has been moved to openpharma

## R CMD check results

0 errors | 0 warnings | 0 notes

# Version 0.2.5

- This is the fifth submission to CRAN.
  + Updated adjust_weights_parametric_util.Rd
  + There is one note regarding the spelling of "al", "et", "Bretz", "MCPs" and
    "familywise". This is to confirm that they are correct.

## R CMD check results

0 errors | 0 warnings | 0 notes

# Version 0.2.4

- This is the fourth submission to CRAN.
  + Updated documentation according to issue #84
  + There is one note regarding the spelling of "MCPs" and "familywise". This is
    to confirm that they are correct.

## R CMD check results

0 errors | 0 warnings | 0 notes

# Version 0.2.3

- This is the third submission to CRAN.
  + Included cran-comments.md in .Rbuildignore.
  + There is one note regarding the spelling of "MCPs" and "familywise". This is
    to confirm that they are correct.

## R CMD check results

0 errors | 0 warnings | 0 notes

# Version 0.2.2

- This is the second submission to CRAN.
  + Updated citations to correct three notes.
  + Reduced the number of simulations in the example for `graph_calculate_power`
    to correct one note regarding long run time.

## R CMD check results

0 errors | 0 warnings | 0 notes

# Version 0.2.1

- This is a new release and the first submission to CRAN.

## R CMD check results

0 errors | 0 warnings | 0 notes

