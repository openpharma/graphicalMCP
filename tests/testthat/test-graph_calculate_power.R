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
  # simulation, with a warning
  fn_two_values <- function(x) x[1:2]
  expect_warning(
    power_two_values <- graph_calculate_power(
      rando,
      sim_n = 100,
      power_marginal = runif(5, 0.3, 0.9),
      sim_success = fn_two_values,
      verbose = TRUE
    ),
    "should return a single value for each simulation"
  )

  expect_identical(
    unname(power_two_values$power$power_success),
    mean(apply(power_two_values$details$test_results, 1, fn_two_values))
  )
})

test_that("standard errors match the results of individual simulations", {
  rando <- random_graph(5)
  success_fns <- list(
    any_of_3 = function(x) x[1] || x[2] || x[3],
    # A number rather than an indicator of success
    num_rejected = function(x) sum(x)
  )

  sim_n <- 500
  power <- graph_calculate_power(
    rando,
    power_marginal = runif(5, 0.3, 0.9),
    sim_n = sim_n,
    sim_success = success_fns,
    verbose = TRUE
  )
  test_results <- power$details$test_results

  expect_named(power, c("inputs", "power", "standard_error", "details"))
  expect_named(power$standard_error, names(power$power))

  # The standard deviation with `sim_n` as the denominator, divided by the
  # square root of `sim_n`
  standard_error <- function(x) {
    sd(x) * sqrt((sim_n - 1) / sim_n) / sqrt(sim_n)
  }

  expect_equal(
    power$standard_error$power_local,
    apply(test_results, 2, standard_error)
  )
  expect_equal(
    power$standard_error$rejection_expected,
    standard_error(rowSums(test_results))
  )
  expect_equal(
    power$standard_error$power_at_least_1,
    standard_error(rowSums(test_results) > 0)
  )
  expect_equal(
    power$standard_error$power_all,
    standard_error(rowSums(test_results) == 5)
  )
  expect_equal(
    power$standard_error$power_success,
    vapply(
      success_fns,
      function(fn_success) standard_error(apply(test_results, 1, fn_success)),
      numeric(1)
    )
  )

  # The standard error of a proportion of simulations
  expect_equal(
    power$standard_error$power_local,
    sqrt(power$power$power_local * (1 - power$power$power_local) / sim_n)
  )
})

test_that("standard errors handle edge cases", {
  holm <- bonferroni_holm(2)

  # Power of exactly 0 or 1 has a standard error of 0. Without success
  # criteria, there are no standard errors for them.
  power <- graph_calculate_power(holm, power_marginal = c(1, 0), sim_n = 100)

  expect_equal(unname(power$power$power_local), c(1, 0))
  expect_identical(power$standard_error$power_local, c(H1 = 0, H2 = 0))
  expect_identical(power$standard_error$rejection_expected, 0)
  expect_identical(power$standard_error$power_at_least_1, 0)
  expect_identical(power$standard_error$power_all, 0)
  expect_length(power$standard_error$power_success, 0)

  # A single simulation gives standard errors of 0 rather than missing values
  power_one <- graph_calculate_power(
    holm,
    sim_n = 1,
    sim_success = list(any = function(x) any(x))
  )

  expect_identical(
    unlist(power_one$standard_error),
    c(
      power_local.H1 = 0,
      power_local.H2 = 0,
      rejection_expected = 0,
      power_at_least_1 = 0,
      power_all = 0,
      power_success.any = 0
    )
  )

  # A function which does not return a single value for each simulation has
  # no standard error. Standard errors use the names given to success criteria.
  expect_warning(
    power_two_values <- graph_calculate_power(
      holm,
      power_marginal = c(0.8, 0.6),
      sim_n = 100,
      sim_success = list(function(x) x, function(x) x[[1]])
    ),
    "should return a single value for each simulation"
  )

  expect_identical(
    names(power_two_values$standard_error$power_success),
    names(power_two_values$power$power_success)
  )
  expect_identical(
    unname(is.na(power_two_values$standard_error$power_success)),
    c(TRUE, FALSE)
  )
  expect_equal(
    power_two_values$standard_error$power_success[[2]],
    power_two_values$standard_error$power_local[["H1"]]
  )
})

test_that("success functions without a usable value give a warning", {
  holm <- bonferroni_holm(3)

  calculate_power <- function(sim_success) {
    set.seed(5823)

    graph_calculate_power(
      holm,
      power_marginal = c(0.9, 0.7, 0.5),
      sim_n = 200,
      sim_success = sim_success,
      verbose = TRUE
    )
  }

  # Functions returning a single logical or numeric value give no warning
  expect_no_warning(
    power_valid <- calculate_power(
      list(
        all = function(x) all(x),
        count = function(x) sum(x),
        single_integer = function(x) 1L
      )
    )
  )

  expect_false(anyNA(power_valid$power$power_success))
  expect_false(anyNA(power_valid$standard_error$power_success))

  test_results <- power_valid$details$test_results

  # More than one value for each simulation: the power is unchanged, which is
  # the mean of all returned values, and there is no standard error
  expect_warning(
    power_two_values <- calculate_power(list(two_values = function(x) x[1:2])),
    paste0(
      "Success function \"two_values\" should return a single value for ",
      "each simulation but does not"
    )
  )

  expect_equal(
    power_two_values$power$power_success,
    c(two_values = mean(test_results[, 1:2]))
  )
  expect_identical(
    power_two_values$standard_error$power_success,
    c(two_values = NA_real_)
  )

  # No value for each simulation
  expect_warning(
    expect_warning(
      power_no_value <- calculate_power(list(no_value = function(x) NULL)),
      "Success function \"no_value\" should return a single value"
    ),
    "argument is not numeric or logical"
  )

  expect_identical(
    power_no_value$power$power_success,
    c(no_value = NA_real_)
  )
  expect_identical(
    power_no_value$standard_error$power_success,
    c(no_value = NA_real_)
  )

  # A missing value for some simulations or for all simulations
  for (fn_missing in list(
    function(x) if (x[[3]]) NA else x[[1]],
    function(x) NA,
    function(x) NA_real_
  )) {
    expect_warning(
      power_missing <- calculate_power(list(missing = fn_missing)),
      paste0(
        "Success function \"missing\" returns a missing value \\(NA\\) for ",
        "some simulations"
      )
    )

    expect_identical(
      power_missing$power$power_success,
      c(missing = NA_real_)
    )
    expect_identical(
      power_missing$standard_error$power_success,
      c(missing = NA_real_)
    )
  }

  # A value which is not logical or numeric
  expect_warning(
    power_character <- calculate_power(
      list(character = function(x) paste(x, collapse = ""))
    ),
    paste0(
      "Success function \"character\" should return a logical or numeric ",
      "value"
    )
  )

  expect_identical(
    power_character$power$power_success,
    c(character = NA_real_)
  )
  expect_identical(
    power_character$standard_error$power_success,
    c(character = NA_real_)
  )

  # One warning for each function with a problem. A function without a name is
  # identified by its body or, in a partly named list, by its position. Other
  # power values and standard errors are not affected.
  warnings_unnamed <- capture_warnings(
    power_unnamed <- calculate_power(
      list(function(x) all(x), function(x) x[1:2], function(x) NA)
    )
  )

  expect_length(warnings_unnamed, 2)
  expect_match(warnings_unnamed[[1]], "Success function \"x[1:2]\"", fixed = TRUE)
  expect_match(warnings_unnamed[[2]], "Success function \"NA\"", fixed = TRUE)

  expect_equal(
    power_unnamed$power$power_success[[1]],
    power_valid$power$power_success[["all"]]
  )
  expect_equal(
    power_unnamed$standard_error$power_success[[1]],
    power_valid$standard_error$power_success[["all"]]
  )
  expect_identical(power_unnamed$power[1:4], power_valid$power[1:4])
  expect_identical(
    power_unnamed$standard_error[1:4],
    power_valid$standard_error[1:4]
  )

  warnings_partly_named <- capture_warnings(
    calculate_power(list(all = function(x) all(x), function(x) NA))
  )

  expect_length(warnings_partly_named, 1)
  expect_match(
    warnings_partly_named[[1]],
    "Success function number 2 returns a missing value",
    fixed = TRUE
  )
})
