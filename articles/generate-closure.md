# Rationales to generate the closure and the weighting strategy of a graph

## Motivating example

Consider a simple successive graph with four hypotheses. It has two
primary hypotheses $`H_1`$ and $`H_2`$ and two secondary hypotheses
$`H_3`$ and $`H_4`$. Initially, hypothesis weights are split equally
between $`H_1`$ and $`H_2`$ with 0.5. Hypotheses $`H_3`$ and $`H_4`$
receive 0 hypothesis weights because $`H_3 (H_4)`$ is tested only if
$`H_1 (H_2)`$ is rejected. Thus there is an edge from $`H_1 (H_2)`$ to
$`H_3 (H_4)`$ with a transition weight of 1. When both $`H_1`$ and
$`H_3`$ are rejected, their hypothesis weights are propagated to
$`H_2`$; similarly, when both $`H_2`$ and $`H_4`$ are rejected, their
hypothesis weights are propagated to $`H_1`$. Thus there is an edge from
$`H_3 (H_4)`$ to $`H_2 (H_1)`$ with a transition weight of 1. A
graphical multiple comparison procedure is illustrated below.

![](generate-closure_files/figure-html/plot-base-graph-1-1.png)

## Generating the closure

The closure of this multiple comparison procedure is a collection of
intersection hypotheses $`H_1\cap H_2\cap H_3\cap H_4`$,
$`H_1\cap H_2\cap H_3`$, $`H_1\cap H_2\cap H_4`$,
$`H_1\cap H_3\cap H_4`$, $`H_2\cap H_3\cap H_4\ \ldots, H_1, H_2, H_3`$,
and $`H_4`$. In other words, these intersection hypotheses consist of
intersections based on all non-empty subsets of $`\{1, 2, 3, 4\}`$,
e.g., $`\{1, 2, 3\}`$, $`\{1, 2, 4\}`$, $`\{1, 3, 4\}`$,
$`\{2, 3, 4\}`$, $`\ldots`$. Thus there are $`2^4-1`$ intersection
hypotheses. An equivalent way to generate all intersection hypotheses is
to use a binary representation. For example, the intersection hypothesis
$`H_1\cap H_2\cap H_3\cap H_4`$ corresponds to $`(1, 1, 1, 1)`$ and
$`H_1\cap H_2\cap H_3`$ corresponds to $`(1, 1, 1, 0)`$. Then the
closure can be indexed by the power set of $`\{1, 2, 3, 4\}`$ as below.
In general, one can use `rev(expand.grid(rep(list(1:0), m)))` to
generate the closure, where $`m`$ is the number of hypotheses.

    #>    H1 H2 H3 H4
    #> 1   1  1  1  1
    #> 2   1  1  1  0
    #> 3   1  1  0  1
    #> 4   1  1  0  0
    #> 5   1  0  1  1
    #> 6   1  0  1  0
    #> 7   1  0  0  1
    #> 8   1  0  0  0
    #> 9   0  1  1  1
    #> 10  0  1  1  0
    #> 11  0  1  0  1
    #> 12  0  1  0  0
    #> 13  0  0  1  1
    #> 14  0  0  1  0
    #> 15  0  0  0  1

### Calculating the weighting strategy

Given the closure, one can calculate the hypothesis weight associated
with every hypothesis in every intersection hypothesis using Algorithm 1
(Bretz et al. 2011). The whole collection of hypothesis weights is
called a weighting strategy. For example, hypothesis weights are
$`(0.5, 0.5, 0, 0)`$ for the intersection hypothesis
$`H_1\cap H_2 \cap H_3\cap H_4`$. Then hypothesis weights for the
intersection hypothesis $`H_1\cap H_2 \cap H_3`$ are
$`(0.5, 0.5, 0, 0)`$, which can be calculated by removing $`H_4`$ from
the initial graph and applying Algorithm 1 (Bretz et al. 2011). The
algorithm calculates hypothesis weights in a step-by-step fashion. For
example, for the intersection hypothesis $`H_1\cap H_2`$, it can start
from $`H_1\cap H_2 \cap H_3\cap H_4`$ and calculates hypothesis weights
for $`H_1\cap H_2 \cap H_3`$ by removing $`H_4`$ and then calculates
hypothesis weights for $`H_1\cap H_2`$ by removing $`H_3`$; it can also
start from $`H_1\cap H_2 \cap H_3`$ (assuming its hypotheses weights are
stored) and calculates hypothesis weights for $`H_1\cap H_2`$ by
removing $`H_3`$. Therefore, there are two strategies to calculate the
weighting strategy.

    #>      H1   H2   H3   H4
    #> 1  0.50 0.50 0.00 0.00
    #> 2  0.50 0.50 0.00 0.00
    #> 3  0.50 0.50 0.00 0.00
    #> 4  0.50 0.50 0.00 0.00
    #> 5  0.75 0.00 0.00 0.25
    #> 6  1.00 0.00 0.00 0.00
    #> 7  0.75 0.00 0.00 0.25
    #> 8  1.00 0.00 0.00 0.00
    #> 9  0.00 0.75 0.25 0.00
    #> 10 0.00 0.75 0.25 0.00
    #> 11 0.00 1.00 0.00 0.00
    #> 12 0.00 1.00 0.00 0.00
    #> 13 0.00 0.00 0.50 0.50
    #> 14 0.00 0.00 1.00 0.00
    #> 15 0.00 0.00 0.00 1.00

#### Approach 1: Simple approach

The first strategy utilizes the initial graph as the starting point and
calculates hypothesis weights for all other intersection hypotheses. For
example, to calculate hypothesis weights for $`H_1\cap H_2`$, it will
start with the intersection hypothesis $`H_1\cap H_2 \cap H_3\cap H_4`$
and sequentially remove $`H_4`$ and $`H_3`$ (or in the other order).
This approach is simple to implement since hypothesis weights for
$`H_1\cap H_2 \cap H_3\cap H_4`$ are determined by the initial graph and
always available. This approach is similar to the one implemented in the
`gMCP` R package. The drawback is that it does not use other information
to reduce the number of calculations. For example, it is possible that
hypothesis weights for $`H_1\cap H_2 \cap H_3`$ have been calculated
when calculating for $`H_1\cap H_2`$. Using the information from
$`H_1\cap H_2 \cap H_3`$ would only need the one-step calculation,
compared to the two-step calculation using
$`H_1\cap H_2 \cap H_3\cap H_4`$.

#### Approach 2: Parent-child approach

This approach tries to avoid the drawback of Approach 1 by saving
intermediate graphs. Then it only performs one-step calculation which
could save time. In general, an intersection hypothesis has a parent
intersection hypothesis, which involves all hypotheses involved in the
first intersection and has one extra hypothesis. For example, the second
row of `matrix_intersections` is $`H_1\cap H_2 \cap H_3`$ and its parent
intersection is $`H_1\cap H_2 \cap H_3\cap H_4`$ in the first row; the
third row of `matrix_intersections` is $`H_1\cap H_2 \cap H_4`$ and its
parent intersection is $`H_1\cap H_2 \cap H_3\cap H_4`$ in the first
row. Thus we can identify the parent intersection hypothesis for each
row in `matrix_intersections` (except row 1) as the row number 1, 1, 2,
1, 2, 3, 4, 1, 2, 3, 4, 5, 6, 7. Given this sequence of parent
hypotheses, it is simple to obtain hypothesis weights for an
intersection hypothesis based on its parent intersection hypothesis via
one-step calculation.

It is of interest to understand this pattern and obtain it efficiently.
First, between the bottom half (rows 9 - 15) and top half (rows 1 - 7),
each row’s parent in the bottom half is the corresponding row in the top
half, eight rows up, because the only difference is the flipping of
$`H_1`$ from 1 in the top half to 0 in the bottom half. For example, row
15’s parent is in row 15 - 8 = 7. Using this observation, we can
determine parent hypotheses for rows from 9 to 15 as 1, 2, 3, 4, 5, 6,
7. A similar pattern can be observed for rows from 5 to 8. Their parent
hypotheses are in rows 1, 2, 3, 4, respectively, by flipping $`H_2`$
from 1 to 0. For rows 3 - 4, their parent hypotheses are in rows 1, 2,
respectively, by flipping $`H_3`$ from 1 to 0. Lastly for row 2, its
parent hypothesis is in row 1. The row number of the parent hypothesis
can be efficiently generated by running
`do.call(c, lapply(2^(seq_len(m) - 1), seq_len))[-(2^m - 1)]`, where
$`m`$ is the number of hypotheses.

This pattern also means that the calculation does not have to be done
for one intersection hypothesis at a time. All rows in a block are
obtained by removing the same hypothesis from their parents: row 2 by
removing $`H_4`$ from row 1, rows 3 - 4 by removing $`H_3`$ from rows
1 - 2, rows 5 - 8 by removing $`H_2`$ from rows 1 - 4, and rows 9 - 15
by removing $`H_1`$ from rows 1 - 7. The one-step calculation is the
same for every row in a block and only the numbers differ. Therefore,
hypothesis weights of all graphs can be stored in a matrix and their
transition weights in a three-dimensional array, and the one-step
calculation can be performed for a whole block at once using array
arithmetic. We call this the vectorized parent-child approach. For $`m`$
hypotheses, there are then only $`m`$ such calculations, rather than
$`2^m - 2`$ separate ones. In addition, a hypothesis that has been
removed in one block is not removed again in later blocks, so the
transition weights from this hypothesis to other hypotheses are no
longer needed and do not have to be updated or stored. Since later
blocks contain more graphs, this further reduces the amount of
calculation. The resulting weighting strategy is the same as the one
calculated for one intersection hypothesis at a time.

### Comparing different approaches to calculating weighting strategies

To benchmark against existing approaches to calculating weighting
strategies, we compare the following approaches:
[`gMCP::generateWeights()`](https://rdrr.io/pkg/gMCP/man/generateWeights.html)
(Rohmeyer and Klinglmueller 2024),
[`lrstat::fwgtmat()`](https://kaifenglu.github.io/lrstat/reference/fwgtmat.html)
(Lu 2016), Approach 1 (graphicalMCP simple) and Approach 2. Approach 2
is run in two ways: calculating one intersection hypothesis at a time
(graphicalMCP parent-child), and the vectorized parent-child approach
described above, which calculates a whole block of intersection
hypotheses at once (graphicalMCP parent-child (vectorized)) and is how
[`graphicalMCP::graph_generate_weights()`](https://openpharma.github.io/graphicalMCP/reference/graph_generate_weights.md)
is implemented. Graphs for the Holm procedure are used for the numbers
of hypotheses of 4, 6, 8, 10, 12, 14, 16, 18, and 20, except that
[`gMCP::generateWeights()`](https://rdrr.io/pkg/gMCP/man/generateWeights.html)
is not run for more than 16 hypotheses because of its long computing
time. Computing time (in median log-10 milliseconds) is plotted below.
We can see that
[`gMCP::generateWeights()`](https://rdrr.io/pkg/gMCP/man/generateWeights.html)
is the slowest, followed by Approach 1 (graphicalMCP simple). Approach 2
calculated one intersection hypothesis at a time is faster than Approach
1 by a factor of about 4 for 4 hypotheses, increasing to a factor of
about 16 for 20 hypotheses. The vectorized parent-child approach is
faster than calculating one intersection hypothesis at a time by a
factor of about 3 for 4 hypotheses and by a factor of 25 to 40 for 10 or
more hypotheses. Compared to Approach 1, it is faster by a factor of 10
for 4 hypotheses and by a factor of several hundred (between about 270
and 560) for 12 or more hypotheses.
[`lrstat::fwgtmat()`](https://kaifenglu.github.io/lrstat/reference/fwgtmat.html)
is faster than Approach 2 calculated one intersection hypothesis at a
time for all numbers of hypotheses. Compared to the vectorized
parent-child approach,
[`lrstat::fwgtmat()`](https://kaifenglu.github.io/lrstat/reference/fwgtmat.html)
is the fastest for up to 10 hypotheses, where it is faster by at most a
quarter of a millisecond, and the vectorized parent-child approach is
the fastest for 12 or more hypotheses. For example, for 20 hypotheses,
Approach 2 takes about 1 second when vectorized and about 34 seconds
when calculated one intersection hypothesis at a time, compared to about
8 seconds for
[`lrstat::fwgtmat()`](https://kaifenglu.github.io/lrstat/reference/fwgtmat.html)
and about 9 minutes for Approach 1. Note that
[`lrstat::fwgtmat()`](https://kaifenglu.github.io/lrstat/reference/fwgtmat.html)
implements the calculation using C++, which is known to be faster than
R. Given that the vectorized parent-child approach takes at most a
quarter of a millisecond longer than the C++ implementation and is
faster for larger graphs, adding Rcpp dependency is not considered in
`graphicalMCP`. For these considerations, we implement the vectorized
parent-child approach in
[`graphicalMCP::graph_generate_weights()`](https://openpharma.github.io/graphicalMCP/reference/graph_generate_weights.md).
The benchmark was run with R 4.4.3, `gMCP` 0.8-17, and `lrstat` 0.3.4.

![](generate-closure_files/figure-html/plot-gw-benchmarks-1.png)

## Improving power simulations using parent-child relationships

### Conventional approach for power simulations

The conventional approach for power simulations is to repeat the
following process many times, e.g., 100,000 times.

1.  Simulate a set of p-values
2.  Run the graphical multiple comparison procedure to
    - Determine which hypothesis can be rejected
    - Remove the rejected hypothesis and update the graph
    - Repeat until no more hypotheses can be rejected

Note that the same step to update the graph may repeat in many
replications, which may be repetitive. For $`m`$ hypotheses, there are
at most $`2^m-1`$ graphs depending on which hypotheses are rejected.
These graphs correspond to the closure and the weighting strategy. Thus
an idea to avoid redundant updating of graphs is to utilize the
weighting strategy.

### Power simulations using parent-child relationships

The key to allow this approach is to efficiently identify the row of the
weighting strategy, given which hypotheses are rejected. Remembering the
pattern we found for Approach 2, the bottom half (rows 9 - 15) of
`matrix_intersections` is the same as the top half (rows 1 - 7), except
flipping $`H_1`$ from 1 to 0. This means that if $`H_1`$ has not been
rejected (1 for $`H_1`$ in `matrix_intersections`), the row number of
that index should be in the top half. For example, assume that $`H_2`$
and $`H_4`$ have been rejected and the index in `matrix_intersections`
should be $`(1, 0, 1, 0)`$. Since $`H_1`$ is 1, the corresponding row
should be in the top half (rows 1 - 8). But $`H_2`$ is 0 and thus the
corresponding row should be in the bottom half within the top half (rows
5 - 8). Since $`H_3`$ is 1 and thus the corresponding row should be in
the top half (rows 5 - 6). But $`H_4`$ is 0 and thus the corresponding
row should be 6. A useful way to calculate the row number for an index
of XXXX is `2^m - sum(XXXX * 2^(m:1 - 1))`. For example for XXXX=1010,
its row number should be
`(1 - 1) * 8 + (1 - 0) * 4 + (1 - 1) * 2 + (1 - 0) * 1 + 1 = 16 - 10 = 6`.

With the above way of efficiently identifying rows of
`weighting_strategy`, power simulations could be implemented as follows:

1.  Obtain the weighting strategy (once for all simulations)
2.  Simulate a set of p-values
3.  Run the graphical multiple comparison procedure to
    - Determine which hypothesis can be rejected
    - Remove the rejected hypothesis and identify the row of the
      weighting strategy
    - Repeat until no more hypotheses can be rejected

The small modification in Step 3b makes this approach much faster than
the conventional approach for power simulations. For Bonferroni tests,
[`graphicalMCP::graph_calculate_power()`](https://openpharma.github.io/graphicalMCP/reference/graph_calculate_power.md)
further runs Step 3 for all simulations at once, rather than for one
simulation at a time. In each round, the row of the weighting strategy
is identified for every simulation, hypotheses are rejected, and only
simulations with a new rejection continue to the next round. Simes,
Hochberg, and parametric tests do not have such a shortcut in general,
but they reject every hypothesis that Bonferroni tests reject. For these
tests,
[`graphicalMCP::graph_calculate_power()`](https://openpharma.github.io/graphicalMCP/reference/graph_calculate_power.md)
therefore runs Step 3 with Bonferroni tests first, and then tests only
the intersection hypotheses among the hypotheses not yet rejected, which
is also done for all simulations at once.

### Comparing different approaches to power simulations

To benchmark against existing approaches to power simulations, we
compare the following approaches:
[`gMCP::calcPower()`](https://rdrr.io/pkg/gMCP/man/calcPower.html), the
conventional approach (graphicalMCP conventional), and the approach
using the weighting strategy and parent-child relationships
(graphicalMCP weighting strategy), which is implemented in
[`graphicalMCP::graph_calculate_power()`](https://openpharma.github.io/graphicalMCP/reference/graph_calculate_power.md).
Both Holm and fixed sequence procedures are considered with the numbers
of hypotheses of 4, 6, 8, 10, 12, 14, and 16. Every approach runs
$`2^{14} = 16,384`$ simulations, in which every hypothesis has a
marginal power of 90% at the one-sided significance level of 0.025.
Computing time (in median log-10 seconds) is plotted below. We can see
that the conventional approach is the slowest. It takes about 3.5
seconds for 4 hypotheses and more than 80 seconds for 16 hypotheses,
which is slower than the approach using the weighting strategy by a
factor between about 360 and 1,200.
[`gMCP::calcPower()`](https://rdrr.io/pkg/gMCP/man/calcPower.html) and
the approach using the weighting strategy have similar computing time,
and both take less than 0.2 seconds for all numbers of hypotheses. For
the Holm procedure, the approach using the weighting strategy is faster
than [`gMCP::calcPower()`](https://rdrr.io/pkg/gMCP/man/calcPower.html)
for 8 to 14 hypotheses, by up to about 35%, and
[`gMCP::calcPower()`](https://rdrr.io/pkg/gMCP/man/calcPower.html) is
faster for 4, 6, and 16 hypotheses. For the fixed sequence procedure,
[`gMCP::calcPower()`](https://rdrr.io/pkg/gMCP/man/calcPower.html) is
faster for all numbers of hypotheses, by a factor of about 1.3 to 1.7
for up to 14 hypotheses and by a factor of about 3 for 16 hypotheses.
For 16 hypotheses, the computing time of the approach using the
weighting strategy increases more, because the weighting strategy with
$`2^{16} - 1`$ rows takes longer to generate and to use. Note that
[`gMCP::calcPower()`](https://rdrr.io/pkg/gMCP/man/calcPower.html)
implements the simulation using C, which is known to be faster than R
but is not easy to extend to other situations. Given that the computing
time of the approach using the weighting strategy is similar to that of
the C implementation, we implement it in
[`graphicalMCP::graph_calculate_power()`](https://openpharma.github.io/graphicalMCP/reference/graph_calculate_power.md).
The benchmark was run with R 4.4.3 and `gMCP` 0.8-17.

![](generate-closure_files/figure-html/plot-power-benchmarks-1.png)

## Reference

Bretz, Frank, Martin Posch, Ekkehard Glimm, Florian Klinglmueller, Willi
Maurer, and Kornelius Rohmeyer. 2011. “Graphical Approaches for Multiple
Comparison Procedures Using Weighted Bonferroni, Simes, or Parametric
Tests.” *Biometrical Journal* 53 (6): 894–913.
<https://doi.org/10.1002/bimj.201000239>.

Lu, Kaifeng. 2016. “Graphical Approaches Using a Bonferroni Mixture of
Weighted Simes Tests.” *Statistics in Medicine* 35 (22): 4041–55.
<https://doi.org/10.1002/sim.6985>.

Rohmeyer, Kornelius, and Florian Klinglmueller. 2024. *gMCP: Graph Based
Multiple Test Procedures*. <https://cran.r-project.org/package=gMCP>.
