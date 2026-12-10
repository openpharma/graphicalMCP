# Perform graphical multiple comparison procedures efficiently for power calculation

These functions performs similarly to
[`graph_test_closure()`](https://openpharma.github.io/graphicalMCP/reference/graph_test_closure.md)
or
[`graph_test_shortcut()`](https://openpharma.github.io/graphicalMCP/reference/graph_test_shortcut.md)
but are optimized for efficiently calculating power. For example,
generating weights and calculating adjusted weights can be done only
once. Vectorization has been applied where possible.

`graph_test_closure_fast()` and `graph_test_shortcut_fast()` test a
single set of p-values. `graph_test_closure_vectorized()` and
`graph_test_shortcut_vectorized()` perform the same procedures for many
sets of p-values at once, such as all simulations of a power
calculation. They give the same results as applying
`graph_test_closure_fast()` and `graph_test_shortcut_fast()`,
respectively, to each row of `p_sim`.

`graph_test_closure_shortcut_first()` gives the same results as
`graph_test_closure_vectorized()` with less computation. It first
applies the shortcut procedure with Bonferroni tests, whose rejections
are also rejections of closure testing with Simes, Hochberg, or
parametric tests. It then tests only the intersection hypotheses among
the hypotheses not yet rejected, for the sets of p-values that could
reject more hypotheses.

## Usage

``` r
graph_test_closure_fast(p, alpha, adjusted_weights, matrix_intersections)

graph_test_closure_vectorized(
  p_sim,
  alpha,
  adjusted_weights,
  matrix_intersections,
  groups_simes = list(),
  groups_hochberg = list(),
  max_elements = 5e+05
)

graph_test_closure_shortcut_first(
  p_sim,
  alpha,
  matrix_weights,
  adjusted_weights,
  matrix_intersections,
  groups_simes = list(),
  groups_hochberg = list(),
  max_elements = 5e+05
)

graph_test_shortcut_fast(p, alpha, adjusted_weights)

graph_test_shortcut_vectorized(p_sim, alpha, adjusted_weights)
```

## Arguments

- p:

  A numeric vector of one-sided p-values (unadjusted, raw), whose values
  should be between 0 & 1. The length should match the number of
  hypotheses in `graph`.

- alpha:

  A numeric value of the one-sided overall significance level, which
  should be between 0 & 1. The default is 0.025 for one-sided hypothesis
  testing. Note that only one-sided tests are supported.

- adjusted_weights:

  The adjusted hypothesis weights, which are the second half of columns
  from
  [`graph_generate_weights()`](https://openpharma.github.io/graphicalMCP/reference/graph_generate_weights.md)
  output, adjusted by the appropriate test types (Bonferroni, Simes, or
  parametric). For `graph_test_closure_vectorized()` and
  `graph_test_closure_shortcut_first()`, only the columns of hypotheses
  with Bonferroni and parametric tests are adjusted. The columns of
  hypotheses in `groups_simes` and `groups_hochberg` are the hypothesis
  weights without adjustment, because their adjusted weights depend on
  the order of p-values and are calculated for each set of p-values.

- matrix_intersections:

  A matrix of hypothesis indicators in a weighting strategy, which are
  the first half the
  [`graph_generate_weights()`](https://openpharma.github.io/graphicalMCP/reference/graph_generate_weights.md)
  output.

- p_sim:

  A numeric matrix of one-sided p-values (unadjusted, raw), whose values
  should be between 0 & 1, with one row per set of p-values (e.g., per
  simulation) and one column per hypothesis in `graph`.

- groups_simes, groups_hochberg:

  Lists of integer vectors, each of which gives the hypotheses (columns)
  of one group tested with Simes or Hochberg tests, respectively. All
  other hypotheses are tested with the critical values given by their
  columns of `adjusted_weights`.

- max_elements:

  A numeric value to limit memory usage. Sets of p-values are tested in
  batches such that the number of sets of p-values times the number of
  intersection hypotheses is at most `max_elements` per batch. A batch
  always has at least twice as many sets of p-values as hypotheses.
  Results do not depend on this value.

- matrix_weights:

  The hypothesis weights without adjustment, which are the second half
  of columns from
  [`graph_generate_weights()`](https://openpharma.github.io/graphicalMCP/reference/graph_generate_weights.md)
  output. They are used for the shortcut procedure with Bonferroni
  tests.

## Value

A logical or integer vector indicating whether each hypothesis can be
rejected or not. For `graph_test_closure_vectorized()`,
`graph_test_closure_shortcut_first()`, and
`graph_test_shortcut_vectorized()`, a logical matrix with the same
dimensions as `p_sim`, indicating whether each hypothesis (column) can
be rejected or not for each set of p-values (row).

## See also

- [`graph_test_closure()`](https://openpharma.github.io/graphicalMCP/reference/graph_test_closure.md)
  for closed graphical multiple comparison procedures.

- [`graph_test_shortcut()`](https://openpharma.github.io/graphicalMCP/reference/graph_test_shortcut.md)
  for shortcut graphical multiple comparison procedures.
