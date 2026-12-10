# Power simulations using multiple approaches for internal validation

``` r

library(graphicalMCP)
```

## Introduction

Multiple approaches are implemented in `graphicalMCP` to reject a
hypothesis for different purposes and/or considerations. One approach is
to calculate the adjusted p-value of this hypothesis and compare it with
`alpha`. This approach is implemented in `adjusted_p` functions and
[`graph_test_closure()`](https://openpharma.github.io/graphicalMCP/reference/graph_test_closure.md)
(when `test_values = FALSE`). Another approach is to calculate the
adjusted significance level of this hypothesis and compare it with its
p-value. This approach is implemented in `adjusted_weights` functions,
[`graph_test_closure()`](https://openpharma.github.io/graphicalMCP/reference/graph_test_closure.md)
(when `test_values = TRUE`), and
[`graph_calculate_power()`](https://openpharma.github.io/graphicalMCP/reference/graph_calculate_power.md).
To further tailor this approach for different outputs, a different way
of coding are used for
[`graph_test_closure()`](https://openpharma.github.io/graphicalMCP/reference/graph_test_closure.md)
(when `test_values = TRUE`). When implementing these approaches in
[`graph_calculate_power()`](https://openpharma.github.io/graphicalMCP/reference/graph_calculate_power.md),
variations are added to optimize computing speed. Thus, these approaches
could be compared with each other for internal validation.

## Power simulations

A random graph will be generated and used for the comparison. A set of
marginal power (without multiplicity adjustment) is randomly generated.
Local power (with multiplicity adjustment) is calculated using
[`graph_calculate_power()`](https://openpharma.github.io/graphicalMCP/reference/graph_calculate_power.md).
In addition, p-values simulated from
[`graph_calculate_power()`](https://openpharma.github.io/graphicalMCP/reference/graph_calculate_power.md)
are saved. These p-values are used to generate local power via
[`graph_test_shortcut()`](https://openpharma.github.io/graphicalMCP/reference/graph_test_shortcut.md)
and
[`graph_test_closure()`](https://openpharma.github.io/graphicalMCP/reference/graph_test_closure.md)
as the proportion of times every hypothesis can be rejected. We expect
to observe matching results for 1000 random graphs, except for p-values
at the boundary of rejection with parametric tests, as explained below.

### Bonferroni tests

We compare power simulations from
[`graph_calculate_power()`](https://openpharma.github.io/graphicalMCP/reference/graph_calculate_power.md)
and those using
[`graph_test_shortcut()`](https://openpharma.github.io/graphicalMCP/reference/graph_test_shortcut.md)
via respectively the adjusted p-value approach and the adjusted
significance level approach.

``` r

out <- read.csv(here::here("vignettes/internal-validation_bonferroni.csv"))
# Matching power using the adjusted p-value approach
all.equal(out$adjusted_p, rep(TRUE, nrow(out)))
#> [1] TRUE
# Matching power using the adjusted significance level approach
all.equal(out$adjusted_significance_level, rep(TRUE, nrow(out)))
#> [1] TRUE
```

### Hochberg tests

We compare power simulations from
[`graph_calculate_power()`](https://openpharma.github.io/graphicalMCP/reference/graph_calculate_power.md)
and those using
[`graph_test_closure()`](https://openpharma.github.io/graphicalMCP/reference/graph_test_closure.md)
via respectively the adjusted p-value approach and the adjusted
significance level approach. Two test groups are used with randomly
assigned hypotheses.

``` r

out <- read.csv(here::here("vignettes/internal-validation_hochberg.csv"))
# Matching power using the adjusted p-value approach
all.equal(out$adjusted_p, rep(TRUE, nrow(out)))
#> [1] TRUE
# Matching power using the adjusted significance level approach
all.equal(out$adjusted_significance_level, rep(TRUE, nrow(out)))
#> [1] TRUE
```

### Simes tests

We compare power simulations from
[`graph_calculate_power()`](https://openpharma.github.io/graphicalMCP/reference/graph_calculate_power.md)
and those using
[`graph_test_closure()`](https://openpharma.github.io/graphicalMCP/reference/graph_test_closure.md)
via respectively the adjusted p-value approach and the adjusted
significance level approach. Two test groups are used with randomly
assigned hypotheses.

``` r

out <- read.csv(here::here("vignettes/internal-validation_simes.csv"))
# Matching power using the adjusted p-value approach
all.equal(out$adjusted_p, rep(TRUE, nrow(out)))
#> [1] TRUE
# Matching power using the adjusted significance level approach
all.equal(out$adjusted_significance_level, rep(TRUE, nrow(out)))
#> [1] TRUE
```

### Parametric tests

We compare power simulations from
[`graph_calculate_power()`](https://openpharma.github.io/graphicalMCP/reference/graph_calculate_power.md)
and those using
[`graph_test_closure()`](https://openpharma.github.io/graphicalMCP/reference/graph_test_closure.md)
via respectively the adjusted p-value approach and the adjusted
significance level approach. Two test groups are used with randomly
assigned hypotheses.

``` r

out <- read.csv(here::here("vignettes/internal-validation_parametric.csv"))
# Number of graphs with matching power using the adjusted p-value approach
sum(out$adjusted_p == "TRUE")
#> [1] 999
# Number of graphs with matching power using the adjusted significance level
# approach
sum(out$adjusted_significance_level == "TRUE")
#> [1] 1000
```

Power matches for all 1000 graphs using the adjusted significance level
approach, and for 999 graphs using the adjusted p-value approach. For
the remaining graph, the two approaches differ in one of the 100
simulations, in which the adjusted p-value of one hypothesis is larger
than `alpha` by less than $`10^{-6}`$. Adjusted p-values for parametric
tests are calculated by numerical integration, so
[`graph_test_closure()`](https://openpharma.github.io/graphicalMCP/reference/graph_test_closure.md)
allows a tolerance of $`10^{-6}`$ when comparing them with `alpha` and
rejects this hypothesis. The adjusted significance level approach, which
is also used by
[`graph_calculate_power()`](https://openpharma.github.io/graphicalMCP/reference/graph_calculate_power.md),
compares p-values with adjusted significance levels without this
tolerance and does not reject this hypothesis. Such differences are
limited to p-values at the boundary of rejection and have a negligible
impact on power.

### Mixed tests of Bonferroni, Hochberg and Simes

We compare power simulations from
[`graph_calculate_power()`](https://openpharma.github.io/graphicalMCP/reference/graph_calculate_power.md)
and those using
[`graph_test_closure()`](https://openpharma.github.io/graphicalMCP/reference/graph_test_closure.md)
via respectively the adjusted p-value approach and the adjusted
significance level approach. Two test groups are used with randomly
assigned hypotheses. Two test types are randomly picked among
Bonferroni, Hochberg and Simes tests.

``` r

out <- read.csv(here::here("vignettes/internal-validation_mixed.csv"))
# Matching power using the adjusted p-value approach
all.equal(out$adjusted_p, rep(TRUE, nrow(out)))
#> [1] TRUE
# Matching power using the adjusted significance level approach
all.equal(out$adjusted_significance_level, rep(TRUE, nrow(out)))
#> [1] TRUE
```

### Mixed tests of parametric and one of Bonferroni, Hochberg and Simes

We compare power simulations from
[`graph_calculate_power()`](https://openpharma.github.io/graphicalMCP/reference/graph_calculate_power.md)
and those using
[`graph_test_closure()`](https://openpharma.github.io/graphicalMCP/reference/graph_test_closure.md)
via respectively the adjusted p-value approach and the adjusted
significance level approach. Two test groups are used with randomly
assigned hypotheses. Parametric test type is assigned to the first test
group and the test type for the second test group is randomly picked
among Bonferroni, Hochberg and Simes tests.

``` r

out <- read.csv(here::here("vignettes/internal-validation_parametric-mixed.csv"))
# Number of graphs with matching power using the adjusted p-value approach
sum(out$adjusted_p == "TRUE")
#> [1] 999
# Number of graphs with matching power using the adjusted significance level
# approach
sum(out$adjusted_significance_level == "TRUE")
#> [1] 1000
```

As for parametric tests above, power matches for all 1000 graphs using
the adjusted significance level approach, and for 999 graphs using the
adjusted p-value approach. For the remaining graph, the two approaches
differ in one of the 100 simulations, in which the adjusted p-value of
one hypothesis is larger than `alpha` by less than $`10^{-6}`$.

## Conclusions

Multiple approaches are implemented in `graphicalMCP` to reject a
hypothesis for different purposes and/or considerations. One approach is
to calculate the adjusted p-value of this hypothesis and compare it with
`alpha`. Another approach is to calculate the adjusted significance
level of this hypothesis and compare it with its p-value. Based on 1000
random graphs, these two approaches produce matching power for all types
of tests. The only exceptions are two simulations with parametric tests,
in which an adjusted p-value is within the numerical tolerance of
`alpha`. Therefore, the internal validation is considered to be
complete.
