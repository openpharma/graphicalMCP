test_that("improper inputs throw errors", {
  rando <- random_graph(3)

  expect_no_error(graph_calculate_power(rando))

  expect_error(graph_calculate_power(rando, sim_n = 100.5))

  expect_error(graph_calculate_power(rando, power_marginal = c("1", 1, 1)))
  expect_error(graph_calculate_power(rando, sim_corr = matrix("1", 3, 3)))

  expect_error(graph_calculate_power(rando, power_marginal = c(1, 1)))
  expect_error(graph_calculate_power(rando, sim_corr = matrix(1, 2, 2)))

  expect_error(graph_calculate_power(rando, sim_corr = matrix(NA, 3, 3)))
  corr_inval <- matrix(c(1, 0, .5, 0, 1, 0, 0, 0, 1), nrow = 3, byrow = TRUE)
  expect_error(graph_calculate_power(rando, sim_corr = corr_inval))

  expect_error(graph_calculate_power(rando, sim_success = "non-function"))

  expect_error(
    graph_calculate_power(
      rando,
      test_groups = list(f1 = 1:2, f2 = 3),
      test_types = c(f2 = "b", f1 = "s"),
      test_corr = list(f3 = NA, f1 = NA)
    )
  )

  expect_no_error(
    graph_calculate_power(
      rando,
      test_groups = list(f1 = 1:2, f2 = 3),
      test_types = c(f2 = "b", f1 = "s"),
      test_corr = list(f2 = NA, f1 = NA)
    )
  )
})

test_that("power results are identical under a given seed", {
  rando <- random_graph(2)

  set.seed(42823)
  bonf_1 <- graph_calculate_power(rando, sim_n = 1e5)

  set.seed(42823)
  bonf_2 <- graph_calculate_power(rando, sim_n = 1e5)

  expect_equal(bonf_1, bonf_2)

  set.seed(42824)
  simes_1 <- graph_calculate_power(rando, test_types = "s", sim_n = 1e5)

  set.seed(42824)
  simes_2 <- graph_calculate_power(rando, test_types = "s", sim_n = 1e5)

  expect_equal(simes_1, simes_2)

  set.seed(42825)
  para_1 <- graph_calculate_power(
    rando,
    test_types = "p",
    test_corr = list(diag(2)),
    sim_n = 1e4
  )

  set.seed(42825)
  para_2 <- graph_calculate_power(
    rando,
    test_types = "p",
    test_corr = list(diag(2)),
    sim_n = 1e4
  )

  expect_equal(para_1, para_2)
})

test_that("size one groups are turned into Bonferroni", {
  g <- fallback(rep(1 / 3, 3))

  set.seed(42823)
  expect_equal(
    graph_calculate_power(
      graph = g,
      alpha = 0.05,
      test_groups = list(1, 2, 3),
      test_types = c("s", "p", "p"),
      sim_n = 1e5
    )$inputs$test_types,
    c("bonferroni", "bonferroni", "bonferroni"),
    ignore_attr = TRUE
  )
})

test_that("multi-group/multi-test type runs without error", {
  expect_no_error(
    graph_calculate_power(
      graph = random_graph(4),
      test_groups = list(c(4, 1), 2:3),
      test_types = "s"
    )
  )

  expect_no_error(
    graph_calculate_power(
      graph = random_graph(4),
      test_groups = list(c(3, 1), c(2, 4)),
      test_types = "p",
      test_corr = list(diag(2), diag(2))
    )
  )
})

test_that("medium graph runs without error", {
  # random positive definite matrix - not sure if the diag override can break
  # this, but it's at least better than my last try
  t_corr <- matrix(abs(stats::rWishart(1, 9, diag(9))), 9, 9)
  t_corr <- t_corr / max(t_corr)
  diag(t_corr) <- 1
  t_corr_para <- t_corr[c(1, 4, 7), c(1, 4, 7)]

  expect_no_error(
    graph_calculate_power(
      graph = bonferroni(9),
      alpha = 0.025,
      test_groups = list(c(1, 4, 7), 2:3, 5:6, 8:9),
      test_types = c("p", "s", "s", "s"),
      test_corr = list(t_corr_para, NA, NA, NA),
      sim_n = 1e4,
      power_marginal = runif(9, min = 0, max = 1),
      sim_corr = diag(9),
      sim_success = function(.) .[1] || .[4] || .[7]
    )
  )
})

test_that("verbose output", {
  t_corr <- matrix(abs(stats::rWishart(1, 9, diag(9))), 9, 9)
  t_corr <- t_corr / max(t_corr)
  diag(t_corr) <- 1
  t_corr_para <- t_corr[c(1, 4, 7), c(1, 4, 7)]

  expect_equal(
    names(
      graph_calculate_power(
        graph = fallback_improved_1(rep(1 / 3, 3)),
        alpha = 0.025,
        sim_n = 1e4,
        power_marginal = runif(3, min = 0, max = 1),
        verbose = TRUE
      )$details
    ),
    c("p_sim", "test_results")
  )
})

test_that("boundary marginal power 0/1 is handled correctly (#47)", {
  # Holm procedure: two hypotheses, equal alpha split
  holm <- graph_create(
    hypotheses = c(0.5, 0.5),
    transitions = matrix(c(0, 1, 1, 0), nrow = 2, byrow = TRUE)
  )

  # With power_marginal = c(1, 0) the simulated p-values are deterministically
  # (0, 1), so H1 should always be rejected and H2 never.

  # Bonferroni previously hung forever in graph_test_shortcut_fast()
  bonf <- graph_calculate_power(holm, power_marginal = c(1, 0), sim_n = 1)
  expect_equal(unname(bonf$power$power_local), c(1, 0))

  # Hochberg previously returned (1, 1) from graph_test_closure_fast()
  hoch <- graph_calculate_power(
    holm,
    power_marginal = c(1, 0),
    test_groups = list(c(1, 2)),
    test_types = list("hochberg"),
    sim_n = 1
  )
  expect_equal(unname(hoch$power$power_local), c(1, 0))

  # The mirror image and the all-0 / all-1 cases should also be exact
  expect_equal(
    unname(
      graph_calculate_power(holm, power_marginal = c(0, 1), sim_n = 1)$
        power$power_local
    ),
    c(0, 1)
  )
  expect_equal(
    unname(
      graph_calculate_power(holm, power_marginal = c(1, 1), sim_n = 1)$
        power$power_local
    ),
    c(1, 1)
  )
  expect_equal(
    unname(
      graph_calculate_power(holm, power_marginal = c(0, 0), sim_n = 1)$
        power$power_local
    ),
    c(0, 0)
  )

  # Power simulation must agree with the exact closed test on the boundary
  expect_equal(
    unname(bonf$power$power_local) == 1,
    unname(graph_test_shortcut(holm, p = c(0, 1), alpha = 0.025)$
      outputs$rejected)
  )
})

test_that("alpha of exactly 0 or 1 is rejected in power calculations (#47)", {
  holm <- graph_create(
    hypotheses = c(0.5, 0.5),
    transitions = matrix(c(0, 1, 1, 0), nrow = 2, byrow = TRUE)
  )

  # alpha 0/1 makes the marginal-power -> noncentrality mapping degenerate:
  # NaN when power_marginal is also 0/1, or silently wrong power otherwise.
  # All four must error rather than hang, error cryptically, or mislead.
  expect_error(
    graph_calculate_power(holm, alpha = 0, power_marginal = c(0, 0), sim_n = 1),
    "strictly between 0 and 1"
  )
  expect_error(
    graph_calculate_power(holm, alpha = 0, power_marginal = c(0.5, 0.5), sim_n = 1),
    "strictly between 0 and 1"
  )
  expect_error(
    graph_calculate_power(holm, alpha = 1, power_marginal = c(1, 1), sim_n = 1),
    "strictly between 0 and 1"
  )
  expect_error(
    graph_calculate_power(holm, alpha = 1, power_marginal = c(0.5, 0.5), sim_n = 1),
    "strictly between 0 and 1"
  )

  # interior alpha with boundary marginal power stays valid
  expect_no_error(
    graph_calculate_power(holm, alpha = 0.025, power_marginal = c(1, 0), sim_n = 1)
  )
})

test_that("Bonferroni power uses the same results as per-simulation testing", {
  rando <- random_graph(6)
  power <- graph_calculate_power(
    rando,
    sim_n = 500,
    power_marginal = runif(6, 0.3, 0.9),
    verbose = TRUE
  )

  gw_weights <- graph_generate_weights(rando)[, 6 + seq_len(6)]
  per_simulation <- power$details$test_results
  for (row in seq_len(500)) {
    per_simulation[row, ] <-
      graph_test_shortcut_fast(power$details$p_sim[row, ], 0.025, gw_weights)
  }

  expect_identical(power$details$test_results, per_simulation)
  expect_equal(power$power$power_local, colMeans(per_simulation))
})

test_that("closure power uses the same results as per-simulation testing", {
  # Hochberg tests need equal weights within a group, as in the Holm procedure
  holm <- bonferroni_holm(6)
  power <- graph_calculate_power(
    holm,
    test_groups = list(c(1, 4), c(2, 6, 3), 5),
    test_types = c("simes", "hochberg", "bonferroni"),
    sim_n = 500,
    power_marginal = runif(6, 0.3, 0.9),
    verbose = TRUE
  )

  gw <- graph_generate_weights(holm)
  per_simulation <- power$details$test_results
  per_simulation[] <- closure_per_simulation(
    power$details$p_sim,
    0.025,
    gw[, 6 + seq_len(6)],
    gw[, seq_len(6)],
    groups_simes = list(c(1, 4)),
    groups_hochberg = list(c(2, 6, 3))
  )

  expect_identical(power$details$test_results, per_simulation)
  expect_equal(power$power$power_local, colMeans(per_simulation))
})

test_that("success criteria match applying functions to each simulation", {
  rando <- random_graph(5)
  success_fns <- list(
    `H1 or H2` = function(x) x[1] || x[2],
    all = function(x) all(x),
    function(x) sum(x) >= 2,
    function(x) x[["H3"]] && !x[["H5"]]
  )

  power <- graph_calculate_power(
    rando,
    sim_n = 1000,
    power_marginal = runif(5, 0.3, 0.9),
    sim_success = success_fns,
    verbose = TRUE
  )

  per_simulation <- vapply(
    success_fns,
    function(fn) mean(apply(power$details$test_results, 1, fn)),
    numeric(1)
  )

  expect_identical(power$power$power_success, per_simulation)

  # A single distinct set of test results: no hypothesis is ever rejected
  power_none <- graph_calculate_power(
    rando,
    sim_n = 100,
    power_marginal = rep(0, 5),
    sim_success = list(any = function(x) any(x), none = function(x) !any(x))
  )

  expect_identical(power_none$power$power_success, c(any = 0, none = 1))

  # A function that does not return a single value is still applied to each
  # simulation
  fn_two_values <- function(x) x[1:2]
  power_two_values <- graph_calculate_power(
    rando,
    sim_n = 100,
    power_marginal = runif(5, 0.3, 0.9),
    sim_success = fn_two_values,
    verbose = TRUE
  )

  expect_identical(
    unname(power_two_values$power$power_success),
    mean(apply(power_two_values$details$test_results, 1, fn_two_values))
  )
})
