test_that("vectorized testing matches standard testing (single-group)", {
  m <- 6
  rando <- random_graph(m)
  hyp_names <- names(rando$hypotheses)

  p <- pnorm(rnorm(m, 2), lower.tail = FALSE)
  gw <- graph_generate_weights(rando)
  gw_h <- gw[, seq_len(m)]
  gw_weights <- gw[, seq_len(m) + m]

  groups1 <- list(seq_len(m))

  gw_compact_simes <- adjust_weights_simes(
    gw_weights,
    p,
    groups1
  )

  gw_compact_parametric <- adjust_weights_parametric_util(
    gw_weights,
    gw_h,
    diag(m),
    0.025,
    list(seq_len(m))
  )

  expect_equal(
    graphicalMCP:::graph_test_closure_fast(p, 0.025, gw_weights, gw_h),
    graph_test_closure(rando, p)$outputs$rejected,
    ignore_attr = TRUE
  )

  expect_equal(
    graphicalMCP:::graph_test_closure_fast(
      p,
      0.025,
      gw_compact_simes[, hyp_names],
      gw_h
    ),
    graph_test_closure(rando, p, test_types = "s")$outputs$rejected,
    ignore_attr = TRUE
  )

  expect_equal(
    graphicalMCP:::graph_test_closure_fast(
      p,
      0.025,
      gw_compact_parametric,
      gw_h
    ),
    graph_test_closure(
      rando,
      p,
      test_types = "p",
      test_corr = list(diag(m))
    )$outputs$rejected,
    ignore_attr = TRUE
  )
})

test_that("vectorized testing matches standard testing (multi-group)", {
  m <- 6
  rando <- random_graph(m)
  hyp_names <- names(rando$hypotheses)

  p <- pnorm(rnorm(m, 2), lower.tail = FALSE)
  gw <- graph_generate_weights(rando)
  gw_h <- gw[, seq_len(m)]
  gw_weights <- gw[, seq_len(m) + m]

  bonf_groups <- list(2:1)
  simes_groups <- list(3:4)
  simes_groups_reduce <- list(1:2)
  para_groups <- list(5:m)

  adjusted_weights_simes <- adjust_weights_simes(
    gw_weights[, unlist(simes_groups)],
    p[unlist(simes_groups)],
    simes_groups_reduce
  )

  adjusted_weights_parametric <- adjust_weights_parametric_util(
    gw_weights,
    gw_h,
    diag(m),
    0.05,
    para_groups
  )

  gw_weights <- gw_weights[, unlist(bonf_groups)]

  expect_equal(
    graphicalMCP:::graph_test_closure_fast(
      p,
      0.025,
      cbind(
        gw_weights,
        adjusted_weights_simes,
        adjusted_weights_parametric
      )[, hyp_names],
      gw_h
    ),
    graph_test_closure(
      rando,
      p,
      test_groups = list(1:2, 4:3, 5:m),
      test_types = c("b", "s", "p"),
      test_corr = list(NA, NA, diag(m - 4))
    )$outputs$rejected,
    ignore_attr = TRUE
  )
})

test_that("vectorized shortcut testing matches per-simulation testing", {
  for (m in c(1, 2, 5, 8)) {
    graph <- if (m == 1) graph_create(1, matrix(0, 1, 1)) else random_graph(m)
    gw_weights <- graph_generate_weights(graph)[, seq_len(m) + m, drop = FALSE]

    # Include p-values of exactly 0 and 1, which need care with zero weights
    p_sim <- matrix(pnorm(rnorm(200 * m, 2), lower.tail = FALSE), ncol = m)
    p_sim[sample(length(p_sim), 20)] <- 0
    p_sim[sample(length(p_sim), 20)] <- 1

    per_simulation <- matrix(NA, nrow = nrow(p_sim), ncol = m)
    for (row in seq_len(nrow(p_sim))) {
      per_simulation[row, ] <-
        graph_test_shortcut_fast(p_sim[row, ], 0.025, gw_weights)
    }

    expect_identical(
      graph_test_shortcut_vectorized(p_sim, 0.025, gw_weights),
      per_simulation
    )
  }
})

test_that("vectorized shortcut testing matches graph_test_shortcut()", {
  m <- 5
  rando <- random_graph(m)
  gw_weights <- graph_generate_weights(rando)[, seq_len(m) + m]

  p_sim <- matrix(pnorm(rnorm(20 * m, 2), lower.tail = FALSE), ncol = m)
  vectorized <- graph_test_shortcut_vectorized(p_sim, 0.025, gw_weights)

  for (row in seq_len(nrow(p_sim))) {
    expect_equal(
      vectorized[row, ],
      graph_test_shortcut(rando, p_sim[row, ], 0.025)$outputs$rejected,
      ignore_attr = TRUE
    )
  }
})

test_that("vectorized shortcut testing handles edge cases", {
  holm <- graph_create(c(0.5, 0.5), rbind(c(0, 1), c(1, 0)))
  gw_weights <- graph_generate_weights(holm)[, 3:4]

  # A single set of p-values gives a one-row matrix
  expect_identical(
    graph_test_shortcut_vectorized(
      matrix(c(0.01, 0.9), nrow = 1),
      0.025,
      gw_weights
    ),
    matrix(c(TRUE, FALSE), nrow = 1)
  )

  # No sets of p-values
  expect_identical(
    graph_test_shortcut_vectorized(
      matrix(numeric(0), ncol = 2),
      0.025,
      gw_weights
    ),
    matrix(logical(0), ncol = 2)
  )

  # All rejected, none rejected, and rejection only after propagation
  expect_identical(
    graph_test_shortcut_vectorized(
      rbind(c(0.001, 0.001), c(0.5, 0.5), c(0.02, 0.001)),
      0.025,
      gw_weights
    ),
    rbind(c(TRUE, TRUE), c(FALSE, FALSE), c(TRUE, TRUE))
  )

  # A p-value of 0 with a weight of 0 must not be rejected again and again,
  # which would never terminate (#47)
  expect_identical(
    graph_test_shortcut_vectorized(rbind(c(0, 1), c(1, 0)), 0.025, gw_weights),
    rbind(c(TRUE, FALSE), c(FALSE, TRUE))
  )
})

test_that("vectorized closure testing matches per-simulation testing", {
  # Hochberg tests need equal weights within a group, as in the Holm procedure
  cases <- list(
    list(
      graph = random_graph(2),
      groups_simes = list(1:2)
    ),
    list(
      graph = random_graph(5),
      groups_simes = list(c(4, 1), 2:3),
      groups_parametric = list(5)
    ),
    list(
      graph = random_graph(6),
      groups_simes = list(c(2, 6, 3)),
      groups_parametric = list(c(5, 1))
    ),
    list(
      graph = bonferroni_holm(4),
      groups_hochberg = list(1:4)
    ),
    list(
      graph = bonferroni_holm(7),
      groups_simes = list(c(7, 2)),
      groups_hochberg = list(c(3, 1), c(4, 6)),
      groups_parametric = list(5)
    )
  )

  for (case in cases) {
    m <- length(case$graph$hypotheses)
    gw <- graph_generate_weights(case$graph)
    gw_h <- gw[, seq_len(m), drop = FALSE]
    adjusted_weights <- gw[, seq_len(m) + m, drop = FALSE]

    groups_parametric <- case$groups_parametric
    if (length(groups_parametric) > 0) {
      test_corr <- matrix(NA, m, m)
      for (group in groups_parametric) test_corr[group, group] <- 0.5
      diag(test_corr) <- 1

      adjusted_weights[, unlist(groups_parametric)] <-
        adjust_weights_parametric_util(
          adjusted_weights,
          gw_h,
          test_corr,
          0.025,
          groups_parametric
        )
    }

    # Include p-values of exactly 0 and 1, which need care with zero weights
    p_sim <- matrix(pnorm(rnorm(300 * m, 2), lower.tail = FALSE), ncol = m)
    p_sim[sample(length(p_sim), 30)] <- 0
    p_sim[sample(length(p_sim), 30)] <- 1

    per_simulation <- closure_per_simulation(
      p_sim,
      0.025,
      adjusted_weights,
      gw_h,
      case$groups_simes,
      case$groups_hochberg
    )

    expect_identical(
      graph_test_closure_vectorized(
        p_sim,
        0.025,
        adjusted_weights,
        gw_h,
        case$groups_simes,
        case$groups_hochberg
      ),
      per_simulation
    )

    # Results do not depend on how simulations are split into batches,
    # including the smallest batches
    for (max_elements in c(1, 1000)) {
      expect_identical(
        graph_test_closure_vectorized(
          p_sim,
          0.025,
          adjusted_weights,
          gw_h,
          case$groups_simes,
          case$groups_hochberg,
          max_elements = max_elements
        ),
        per_simulation
      )
    }
  }
})

test_that("vectorized closure testing matches graph_test_closure()", {
  m <- 5
  p_sim <- matrix(pnorm(rnorm(20 * m, 2), lower.tail = FALSE), ncol = m)

  # Bonferroni, Simes, and parametric tests
  rando <- random_graph(m)
  gw <- graph_generate_weights(rando)
  gw_h <- gw[, seq_len(m)]
  adjusted_weights <- gw[, seq_len(m) + m]

  test_corr <- matrix(NA, m, m)
  test_corr[4:5, 4:5] <- 0.5
  diag(test_corr) <- 1
  adjusted_weights[, 4:5] <- adjust_weights_parametric_util(
    adjusted_weights,
    gw_h,
    test_corr,
    0.025,
    list(4:5)
  )

  vectorized <- graph_test_closure_vectorized(
    p_sim,
    0.025,
    adjusted_weights,
    gw_h,
    groups_simes = list(c(3, 1))
  )

  for (row in seq_len(nrow(p_sim))) {
    expect_equal(
      vectorized[row, ],
      graph_test_closure(
        rando,
        p_sim[row, ],
        0.025,
        test_groups = list(2, c(3, 1), 4:5),
        test_types = c("b", "s", "p"),
        test_corr = list(NA, NA, test_corr[4:5, 4:5])
      )$outputs$rejected,
      ignore_attr = TRUE
    )
  }

  # Simes and Hochberg tests
  holm <- bonferroni_holm(m)
  gw <- graph_generate_weights(holm)

  vectorized <- graph_test_closure_vectorized(
    p_sim,
    0.025,
    gw[, seq_len(m) + m],
    gw[, seq_len(m)],
    groups_simes = list(c(5, 2)),
    groups_hochberg = list(c(1, 3, 4))
  )

  for (row in seq_len(nrow(p_sim))) {
    expect_equal(
      vectorized[row, ],
      graph_test_closure(
        holm,
        p_sim[row, ],
        0.025,
        test_groups = list(c(5, 2), c(1, 3, 4)),
        test_types = c("s", "h")
      )$outputs$rejected,
      ignore_attr = TRUE
    )
  }
})

test_that("vectorized closure testing handles edge cases", {
  holm <- bonferroni_holm(3)
  gw <- graph_generate_weights(holm)
  gw_h <- gw[, 1:3]
  gw_weights <- gw[, 4:6]

  # A single set of p-values gives a one-row matrix
  expect_identical(
    graph_test_closure_vectorized(
      matrix(c(0.001, 0.02, 0.9), nrow = 1),
      0.025,
      gw_weights,
      gw_h,
      groups_simes = list(1:3)
    ),
    matrix(c(TRUE, FALSE, FALSE), nrow = 1)
  )

  # No sets of p-values
  expect_identical(
    graph_test_closure_vectorized(
      matrix(numeric(0), ncol = 3),
      0.025,
      gw_weights,
      gw_h,
      groups_simes = list(1:3)
    ),
    matrix(logical(0), ncol = 3)
  )

  # No Simes or Hochberg groups: the closure of Bonferroni tests gives the
  # same results as the shortcut procedure
  p_sim <- matrix(pnorm(rnorm(300, 2), lower.tail = FALSE), ncol = 3)
  expect_identical(
    graph_test_closure_vectorized(p_sim, 0.025, gw_weights, gw_h),
    graph_test_shortcut_vectorized(p_sim, 0.025, gw_weights)
  )

  # Equal p-values. Adjusted weights of hypotheses with equal p-values are
  # equal, so that results match graph_test_closure()
  p_ties <- rbind(
    c(0.02, 0.02, 0.02),
    c(0.012, 0.012, 0.9),
    c(0.02, 0.9, 0.02),
    c(0.012, 0.012, 0.012)
  )

  for (test_type in c("simes", "hochberg")) {
    vectorized <- graph_test_closure_vectorized(
      p_ties,
      0.025,
      gw_weights,
      gw_h,
      groups_simes = if (test_type == "simes") list(1:3) else list(),
      groups_hochberg = if (test_type == "hochberg") list(1:3) else list()
    )

    for (row in seq_len(nrow(p_ties))) {
      expect_equal(
        vectorized[row, ],
        graph_test_closure(
          holm,
          p_ties[row, ],
          0.025,
          test_types = test_type
        )$outputs$rejected,
        ignore_attr = TRUE
      )
    }

    expect_identical(
      vectorized,
      closure_per_simulation(
        p_ties,
        0.025,
        gw_weights,
        gw_h,
        groups_simes = if (test_type == "simes") list(1:3) else list(),
        groups_hochberg = if (test_type == "hochberg") list(1:3) else list()
      )
    )
  }
})

test_that("shortcut-first closure testing matches testing all intersections", {
  # Hochberg tests need equal weights within a group, as in the Holm procedure
  cases <- list(
    list(
      graph = random_graph(2),
      groups_simes = list(1:2)
    ),
    list(
      graph = random_graph(5),
      groups_simes = list(c(4, 1), 2:3),
      groups_parametric = list(5)
    ),
    list(
      graph = random_graph(6),
      groups_simes = list(c(2, 6, 3)),
      groups_parametric = list(c(5, 1))
    ),
    list(
      graph = random_graph(5),
      groups_parametric = list(1:5)
    ),
    list(
      graph = fixed_sequence(4),
      groups_simes = list(1:4)
    ),
    list(
      graph = bonferroni_holm(4),
      groups_hochberg = list(1:4)
    ),
    list(
      graph = bonferroni_holm(7),
      groups_simes = list(c(7, 2)),
      groups_hochberg = list(c(3, 1), c(4, 6)),
      groups_parametric = list(5)
    )
  )

  for (case in cases) {
    m <- length(case$graph$hypotheses)
    gw <- graph_generate_weights(case$graph)
    gw_h <- gw[, seq_len(m), drop = FALSE]
    gw_weights <- gw[, seq_len(m) + m, drop = FALSE]
    adjusted_weights <- gw_weights

    groups_parametric <- case$groups_parametric
    if (length(groups_parametric) > 0) {
      test_corr <- matrix(NA, m, m)
      for (group in groups_parametric) test_corr[group, group] <- 0.5
      diag(test_corr) <- 1

      adjusted_weights[, unlist(groups_parametric)] <-
        adjust_weights_parametric_util(
          gw_weights,
          gw_h,
          test_corr,
          0.025,
          groups_parametric
        )
    }

    # From low to high power, so that the shortcut procedure rejects no, some,
    # or all hypotheses
    for (mean in c(0, 2, 4)) {
      # Include p-values of exactly 0 and 1, which need care with zero weights
      p_sim <- matrix(pnorm(rnorm(200 * m, mean), lower.tail = FALSE), ncol = m)
      p_sim[sample(length(p_sim), 20)] <- 0
      p_sim[sample(length(p_sim), 20)] <- 1

      all_intersections <- graph_test_closure_vectorized(
        p_sim,
        0.025,
        adjusted_weights,
        gw_h,
        case$groups_simes,
        case$groups_hochberg
      )

      expect_identical(
        all_intersections,
        closure_per_simulation(
          p_sim,
          0.025,
          adjusted_weights,
          gw_h,
          case$groups_simes,
          case$groups_hochberg
        )
      )

      # Results do not depend on how simulations are split into batches
      for (max_elements in c(1, 5e5)) {
        expect_identical(
          graph_test_closure_shortcut_first(
            p_sim,
            0.025,
            gw_weights,
            adjusted_weights,
            gw_h,
            case$groups_simes,
            case$groups_hochberg,
            max_elements = max_elements
          ),
          all_intersections
        )
      }
    }
  }
})

test_that("shortcut-first closure testing rejects more than the shortcut", {
  holm <- bonferroni_holm(2)
  gw <- graph_generate_weights(holm)
  gw_h <- gw[, 1:2]
  gw_weights <- gw[, 3:4]

  p_sim <- rbind(
    # Neither hypothesis is rejected by the Holm procedure, but both are
    # rejected by closure testing with Simes or Hochberg tests
    c(0.02, 0.02),
    # Not rejected by any of the procedures
    c(0.02, 0.03),
    # Rejections by the Holm procedure, with nothing more to reject
    c(0.01, 0.9),
    c(0.001, 0.02)
  )

  expect_identical(
    graph_test_shortcut_vectorized(p_sim, 0.025, gw_weights),
    rbind(c(FALSE, FALSE), c(FALSE, FALSE), c(TRUE, FALSE), c(TRUE, TRUE))
  )

  expected <-
    rbind(c(TRUE, TRUE), c(FALSE, FALSE), c(TRUE, FALSE), c(TRUE, TRUE))

  expect_identical(
    graph_test_closure_shortcut_first(
      p_sim,
      0.025,
      gw_weights,
      gw_weights,
      gw_h,
      groups_simes = list(1:2)
    ),
    expected
  )

  expect_identical(
    graph_test_closure_shortcut_first(
      p_sim,
      0.025,
      gw_weights,
      gw_weights,
      gw_h,
      groups_hochberg = list(1:2)
    ),
    expected
  )
})

test_that("shortcut-first closure testing handles edge cases", {
  holm <- bonferroni_holm(3)
  gw <- graph_generate_weights(holm)
  gw_h <- gw[, 1:3]
  gw_weights <- gw[, 4:6]

  # A single set of p-values gives a one-row matrix
  expect_identical(
    graph_test_closure_shortcut_first(
      matrix(c(0.001, 0.02, 0.9), nrow = 1),
      0.025,
      gw_weights,
      gw_weights,
      gw_h,
      groups_simes = list(1:3)
    ),
    matrix(c(TRUE, FALSE, FALSE), nrow = 1)
  )

  # No sets of p-values
  expect_identical(
    graph_test_closure_shortcut_first(
      matrix(numeric(0), ncol = 3),
      0.025,
      gw_weights,
      gw_weights,
      gw_h,
      groups_simes = list(1:3)
    ),
    matrix(logical(0), ncol = 3)
  )

  # No Simes or Hochberg groups: the closure of Bonferroni tests gives the
  # same results as the shortcut procedure
  p_sim <- matrix(pnorm(rnorm(300, 2), lower.tail = FALSE), ncol = 3)
  expect_identical(
    graph_test_closure_shortcut_first(
      p_sim,
      0.025,
      gw_weights,
      gw_weights,
      gw_h
    ),
    graph_test_shortcut_vectorized(p_sim, 0.025, gw_weights)
  )

  # Equal p-values
  p_ties <- rbind(
    c(0.02, 0.02, 0.02),
    c(0.012, 0.012, 0.9),
    c(0.02, 0.9, 0.02),
    c(0.012, 0.012, 0.012)
  )

  for (test_type in c("simes", "hochberg")) {
    shortcut_first <- graph_test_closure_shortcut_first(
      p_ties,
      0.025,
      gw_weights,
      gw_weights,
      gw_h,
      groups_simes = if (test_type == "simes") list(1:3) else list(),
      groups_hochberg = if (test_type == "hochberg") list(1:3) else list()
    )

    for (row in seq_len(nrow(p_ties))) {
      expect_equal(
        shortcut_first[row, ],
        graph_test_closure(
          holm,
          p_ties[row, ],
          0.025,
          test_types = test_type
        )$outputs$rejected,
        ignore_attr = TRUE
      )
    }
  }

  # Adjusted weights smaller than the hypothesis weights, which numerical
  # error could give for parametric tests. The shortcut procedure at `alpha`
  # would then reject hypotheses that closure testing does not reject.
  holm <- bonferroni_holm(2)
  gw <- graph_generate_weights(holm)
  gw_h <- gw[, 1:2]
  gw_weights <- gw[, 3:4]
  adjusted_weights <- 0.9 * gw_weights

  p_sim <- rbind(
    c(0.012, 0.9),
    c(0.001, 0.9),
    c(0.012, 0.012),
    c(0.011, 0.02)
  )

  expect_true(graph_test_shortcut_vectorized(p_sim, 0.025, gw_weights)[1, 1])

  expected <-
    rbind(c(FALSE, FALSE), c(TRUE, FALSE), c(FALSE, FALSE), c(TRUE, TRUE))

  expect_identical(
    graph_test_closure_vectorized(p_sim, 0.025, adjusted_weights, gw_h),
    expected
  )
  expect_identical(
    graph_test_closure_shortcut_first(
      p_sim,
      0.025,
      gw_weights,
      adjusted_weights,
      gw_h
    ),
    expected
  )
})

test_that("one intersection hypothesis is tested for each set of p-values", {
  holm <- bonferroni_holm(3)
  gw <- graph_generate_weights(holm)
  gw_h <- gw[, 1:3]
  gw_weights <- gw[, 4:6]

  p_sim <- rbind(
    c(0.02, 0.02, 0.9),
    c(0.02, 0.02, 0.9),
    c(0.02, 0.03, 0.9),
    c(0.01, 0.9, 0.9),
    # Hypotheses outside the intersection hypothesis are not used, including
    # one with a p-value of 0
    c(0.9, 0.02, 0.001),
    c(0.9, 0.9, 0)
  )

  # The intersection hypothesis of all three hypotheses for the second set of
  # p-values, and of the first two hypotheses for the others
  rows <- c(2, 1, 2, 2, 2, 2)
  in_intersection <- gw_h[rows, ] == 1
  expect_equal(
    in_intersection,
    rbind(
      c(TRUE, TRUE, FALSE),
      c(TRUE, TRUE, TRUE),
      c(TRUE, TRUE, FALSE),
      c(TRUE, TRUE, FALSE),
      c(TRUE, TRUE, FALSE),
      c(TRUE, TRUE, FALSE)
    ),
    ignore_attr = TRUE
  )

  # Bonferroni tests
  expect_identical(
    graph_test_intersection_vectorized(
      p_sim,
      0.025,
      gw_weights,
      in_intersection,
      rows
    ),
    c(FALSE, FALSE, FALSE, TRUE, FALSE, FALSE)
  )

  # Simes and Hochberg tests
  expect_identical(
    graph_test_intersection_vectorized(
      p_sim,
      0.025,
      gw_weights,
      in_intersection,
      rows,
      groups_simes = list(1:3)
    ),
    c(TRUE, FALSE, FALSE, TRUE, FALSE, FALSE)
  )

  expect_identical(
    graph_test_intersection_vectorized(
      p_sim,
      0.025,
      gw_weights,
      in_intersection,
      rows,
      groups_hochberg = list(1:3)
    ),
    c(TRUE, FALSE, FALSE, TRUE, FALSE, FALSE)
  )

  # No sets of p-values
  expect_identical(
    graph_test_intersection_vectorized(
      matrix(numeric(0), ncol = 3),
      0.025,
      gw_weights,
      matrix(logical(0), ncol = 3),
      integer(0),
      groups_simes = list(1:2)
    ),
    logical(0)
  )
})
