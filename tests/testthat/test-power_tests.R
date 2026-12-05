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
