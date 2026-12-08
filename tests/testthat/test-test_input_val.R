test_that("weights are only generated to validate Hochberg groups", {
  skip_if_not_installed("testthat", "3.2.0")

  bh4 <- bonferroni_holm(4)
  p <- c(0.01, 0.02, 0.03, 0.04)

  local_mocked_bindings(
    graph_generate_weights = function(graph) stop("weights were generated")
  )

  groups <- list(1:4)

  expect_no_error(
    test_input_val(bh4, p, 0.025, groups, "bonferroni", list(NA), FALSE, FALSE)
  )
  expect_no_error(
    test_input_val(bh4, p, 0.025, groups, "simes", list(NA), FALSE, FALSE)
  )
  expect_no_error(
    test_input_val(
      bh4, p, 0.025, list(1:2, 3:4), c("parametric", "bonferroni"),
      list(diag(2), NA), FALSE, FALSE
    )
  )

  expect_error(
    test_input_val(bh4, p, 0.025, groups, "hochberg", list(NA), FALSE, FALSE),
    "weights were generated"
  )
})

test_that("Hochberg groups must have uniform weights in all subgraphs", {
  p <- c(0.01, 0.02, 0.03, 0.04)

  expect_no_error(
    test_input_val(
      bonferroni_holm(4), p, 0.025, list(1:4), "hochberg", list(NA), FALSE,
      FALSE
    )
  )

  expect_error(
    test_input_val(
      bonferroni_holm_weighted(c(0.4, 0.3, 0.2, 0.1)), p, 0.025, list(1:4),
      "hochberg", list(NA), FALSE, FALSE
    ),
    "Each Hochberg group must have uniform weights in all subgraphs"
  )
})

test_that("graphs with a single hypothesis can be tested", {
  single <- graph_create(1, matrix(0, 1, 1))

  expect_no_warning(shortcut <- graph_test_shortcut(single, 0.01, 0.025))
  expect_equal(shortcut$outputs$rejected, c(H1 = TRUE))

  expect_no_warning(closure <- graph_test_closure(single, 0.03, 0.025))
  expect_equal(closure$outputs$rejected, c(H1 = FALSE))

  expect_no_warning(
    hochberg <- graph_test_closure(single, 0.01, 0.025, test_types = "h")
  )
  expect_equal(hochberg$outputs$rejected, c(H1 = TRUE))

  expect_no_warning(
    test_input_val(
      single, 0.01, 0.025, list(1), "hochberg", list(NA), FALSE, FALSE
    )
  )

  expect_no_warning(
    power <- graph_calculate_power(single, sim_n = 100, power_marginal = 1)
  )
  expect_equal(power$power$power_local, c(H1 = 1))
})
