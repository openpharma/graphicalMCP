hypotheses <- c(0.5, 0.5, 0, 0)
transitions <- rbind(
  c(0, 0, 1, 0),
  c(0, 0, 0, 1),
  c(0, 1, 0, 0),
  c(1, 0, 0, 0)
)
names <- c("H1", "H2", "H3", "H4")
g <- graph_create(hypotheses, transitions, names)
gw4 <- graph_generate_weights(g)

bh10 <- bonferroni_holm(10)
gw10 <- graph_generate_weights(bh10)

# 2.1 from the gMCP vignette
m <- rbind(
  H11 = c(0, 0.5, 0, 0.5, 0, 0),
  H21 = c(1 / 3, 0, 1 / 3, 0, 1 / 3, 0),
  H31 = c(0, 0.5, 0, 0, 0, 0.5),
  H12 = c(0, 1, 0, 0, 0, 0),
  H22 = c(0.5, 0, 0.5, 0, 0, 0),
  H32 = c(0, 1, 0, 0, 0, 0)
)
w <- c(1 / 3, 1 / 3, 1 / 3, 0, 0, 0)

graph <- graph_create(w, m)
gw_11 <- graph_generate_weights(graph)

test_that("compare to gMCP", {
  skip_if_not(suppressWarnings(requireNamespace("gMCP", quietly = TRUE)), "gMCP not available")

  gw4_gmcp <- gMCP::generateWeights(g$transitions, g$hypotheses)
  gw10_gmcp <- gMCP::generateWeights(bh10$transitions, bh10$hypotheses)

  gmcp_graph <- gMCP::matrix2graph(m)
  gmcp_graph@weights <- structure(w, names = rownames(m))
  gw_11_gmcp <- gMCP::generateWeights(gmcp_graph)

  # The `[nrow():1,]` piece reverses row order to match gmcp ordering
  expect_true(all.equal(unname(gw4[seq(nrow(gw4), 1), ]), unname(gw4_gmcp)))
  expect_true(all.equal(unname(gw10[seq(nrow(gw10), 1), ]), unname(gw10_gmcp)))
  expect_true(
    all.equal(unname(gw_11[seq(nrow(gw_11), 1), ]), unname(gw_11_gmcp))
  )
})

test_that("compare to lrstat", {
  skip_on_cran()
  skip_if_not_installed("lrstat", "0.3.3")

  # lrstat orders intersection hypotheses in the same way. It returns the
  # hypothesis weights as a matrix or, in later versions, as the element
  # `wgtmat` of a list that also has the indicators of intersection
  # hypotheses as the element `inthyp`.
  expect_matches_lrstat <- function(one_graph) {
    num_hyps <- length(one_graph$hypotheses)
    gw <- unname(graph_generate_weights(one_graph))
    gw_lrstat <- lrstat::fwgtmat(one_graph$hypotheses, one_graph$transitions)

    if (is.list(gw_lrstat)) {
      expect_equal(gw[, seq_len(num_hyps), drop = FALSE], gw_lrstat$inthyp)
      gw_lrstat <- gw_lrstat$wgtmat
    }

    expect_equal(gw[, seq_len(num_hyps) + num_hyps, drop = FALSE], gw_lrstat)
  }

  expect_matches_lrstat(g)
  expect_matches_lrstat(bh10)
  expect_matches_lrstat(graph)
  expect_matches_lrstat(fallback_improved_1(c(0.5, 0.25, 0.25)))
  expect_matches_lrstat(huque_etal())
  expect_matches_lrstat(three_doses_two_primary_two_secondary())
})

# The weighting strategy calculated one graph at a time: each intersection
# hypothesis is obtained from its parent graph by deleting one hypothesis,
# using scalar updates (Algorithm 1 in Bretz et al., 2011). This is how
# `graph_generate_weights()` was implemented before all graphs deleting the
# same hypothesis were calculated at once, and it serves as a reference.
generate_weights_one_at_a_time <- function(graph) {
  hyp_names <- names(graph$hypotheses)
  num_hyps <- length(graph$hypotheses)

  parents <- do.call(c, lapply(2^(seq_len(num_hyps) - 1), seq_len))
  parents <- parents[-(2^num_hyps - 1)]

  delete <- rep(rev(seq_len(num_hyps)), 2^(seq_len(num_hyps) - 1))
  delete <- delete[-(2^num_hyps - 1)]

  graphs <- vector("list", length(parents))
  graphs[[1]] <- graph

  matrix_weights <- matrix(nrow = 2^num_hyps - 1, ncol = num_hyps)
  dimnames(matrix_weights) <- list(seq_len(2^num_hyps - 1), hyp_names)
  matrix_weights[1, ] <- graph$hypotheses

  for (i in seq_along(parents)) {
    parent <- graphs[[parents[[i]]]]
    del_index <- which(hyp_names[[delete[[i]]]] == names(parent$hypotheses))

    init_hypotheses <- hypotheses <- parent$hypotheses
    init_transitions <- transitions <- parent$transitions

    hyp_nums <- seq_along(hypotheses)[-del_index]

    for (hyp_num in hyp_nums) {
      hypotheses[[hyp_num]] <-
        init_hypotheses[[hyp_num]] +
        init_hypotheses[[del_index]] * init_transitions[[del_index, hyp_num]]

      denominator <- 1 - init_transitions[[hyp_num, del_index]] *
        init_transitions[[del_index, hyp_num]]

      for (end_num in hyp_nums) {
        if (hyp_num == end_num || denominator <= 0) {
          transitions[[hyp_num, end_num]] <- 0
        } else {
          transitions[[hyp_num, end_num]] <-
            (init_transitions[[hyp_num, end_num]] +
              init_transitions[[hyp_num, del_index]] *
                init_transitions[[del_index, end_num]]) / denominator
        }
      }
    }

    graphs[[i + 1]] <- list(
      hypotheses = hypotheses[-del_index],
      transitions = transitions[-del_index, -del_index, drop = FALSE]
    )

    matrix_weights[i + 1, ] <- hypotheses[-del_index][hyp_names]
  }

  matrix_intersections <- !is.na(matrix_weights)
  matrix_weights[is.na(matrix_weights)] <- 0

  cbind(matrix_intersections, matrix_weights)
}

test_that("weights match calculating one graph at a time", {
  # Includes graphs with a single hypothesis, zero denominators (e.g., Holm
  # with two hypotheses), epsilon edges, weights not summing to 1, and
  # hypothesis names other than the default
  graphs <- list(
    graph_create(1, matrix(0, 1, 1)),
    bonferroni_holm(2),
    bonferroni_holm(7),
    fixed_sequence(5),
    fallback(c(0.5, 0.25, 0.25)),
    fallback_improved_1(c(0.5, 0.25, 0.25)),
    fallback_improved_2(c(0.5, 0.25, 0.25)),
    simple_successive_1(),
    simple_successive_2(),
    huque_etal(),
    two_doses_two_primary_two_secondary(),
    three_doses_two_primary_two_secondary(),
    graph_create(
      c(0.4, 0.3, 0.2),
      rbind(c(0, 0.5, 0.2), c(0.3, 0, 0.3), c(0, 0, 0))
    ),
    g,
    graph
  )

  for (num_hyps in 2:8) {
    graphs <- c(graphs, list(random_graph(num_hyps), random_graph(num_hyps)))
  }

  for (one_graph in graphs) {
    expect_identical(
      graph_generate_weights(one_graph),
      generate_weights_one_at_a_time(one_graph)
    )
  }
})

test_that("weighting strategy has the expected structure", {
  num_hyps <- 5
  rando <- random_graph(num_hyps)
  hyp_names <- names(rando$hypotheses)
  gw <- graph_generate_weights(rando)

  expect_equal(dim(gw), c(2^num_hyps - 1, 2 * num_hyps))
  expect_identical(
    dimnames(gw),
    list(as.character(seq_len(2^num_hyps - 1)), c(hyp_names, hyp_names))
  )

  gw_intersections <- gw[, seq_len(num_hyps)]
  gw_weights <- gw[, seq_len(num_hyps) + num_hyps]

  # The first row is the initial graph, and each non-empty subset of
  # hypotheses appears exactly once
  expect_equal(gw_intersections[1, ], rep(1, num_hyps), ignore_attr = TRUE)
  expect_equal(gw_weights[1, ], rando$hypotheses, ignore_attr = TRUE)
  expect_true(all(gw_intersections %in% c(0, 1)))
  expect_true(all(rowSums(gw_intersections) > 0))
  expect_identical(anyDuplicated(gw_intersections), 0L)

  # Hypotheses outside an intersection have no weight, and no intersection
  # has more total weight than the initial graph
  expect_true(all(gw_weights[gw_intersections == 0] == 0))
  expect_true(all(gw_weights >= 0))
  expect_true(all(rowSums(gw_weights) <= sum(rando$hypotheses) + 1e-8))
})

test_that("weights of a single hypothesis and of Holm with two hypotheses", {
  expect_equal(
    graph_generate_weights(graph_create(1, matrix(0, 1, 1))),
    matrix(c(1, 1), nrow = 1),
    ignore_attr = TRUE
  )

  expect_equal(
    graph_generate_weights(bonferroni_holm(2)),
    rbind(c(1, 1, 0.5, 0.5), c(1, 0, 1, 0), c(0, 1, 0, 1)),
    ignore_attr = TRUE
  )
})
