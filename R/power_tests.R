#' Perform graphical multiple comparison procedures efficiently for power
#' calculation
#'
#' @description
#' These functions performs similarly to [graph_test_closure()] or
#' [graph_test_shortcut()] but are optimized for efficiently calculating power.
#' For example, generating weights and calculating adjusted weights can be done
#' only once. Vectorization has been applied where possible.
#'
#' `graph_test_closure_fast()` and `graph_test_shortcut_fast()` test a single
#' set of p-values. `graph_test_closure_vectorized()` and
#' `graph_test_shortcut_vectorized()` perform the same procedures for many sets
#' of p-values at once, such as all simulations of a power calculation. They
#' give the same results as applying `graph_test_closure_fast()` and
#' `graph_test_shortcut_fast()`, respectively, to each row of `p_sim`.
#'
#' @param p A numeric vector of one-sided p-values (unadjusted, raw), whose
#'   values should be between 0 & 1. The length should match the number of
#'   hypotheses in `graph`.
#' @param p_sim A numeric matrix of one-sided p-values (unadjusted, raw), whose
#'   values should be between 0 & 1, with one row per set of p-values (e.g.,
#'   per simulation) and one column per hypothesis in `graph`.
#' @param alpha A numeric value of the one-sided overall significance level,
#'   which should be between 0 & 1. The default is 0.025 for one-sided
#'   hypothesis testing. Note that only one-sided tests are supported.
#' @param adjusted_weights The adjusted hypothesis weights, which are the
#'   second half of columns from [graph_generate_weights()] output, adjusted by
#'   the appropriate test types (Bonferroni, Simes, or parametric). For
#'   `graph_test_closure_vectorized()`, only the columns of hypotheses with
#'   Bonferroni and parametric tests are adjusted. The columns of hypotheses
#'   in `groups_simes` and `groups_hochberg` are the hypothesis weights
#'   without adjustment, because their adjusted weights depend on the order of
#'   p-values and are calculated for each set of p-values.
#' @param matrix_intersections A matrix of hypothesis indicators in a weighting
#'   strategy, which are the first half the [graph_generate_weights()] output.
#' @param groups_simes,groups_hochberg Lists of integer vectors, each of which
#'   gives the hypotheses (columns) of one group tested with Simes or Hochberg
#'   tests, respectively. All other hypotheses are tested with the critical
#'   values given by their columns of `adjusted_weights`.
#' @param max_elements A numeric value to limit memory usage. Sets of p-values
#'   are tested in batches such that the number of sets of p-values times the
#'   number of intersection hypotheses is at most `max_elements` per batch. A
#'   batch always has at least twice as many sets of p-values as hypotheses.
#'   Results do not depend on this value.
#'
#' @return A logical or integer vector indicating whether each hypothesis can
#'   be rejected or not. For `graph_test_closure_vectorized()` and
#'   `graph_test_shortcut_vectorized()`, a logical matrix with the same
#'   dimensions as `p_sim`, indicating whether each hypothesis (column) can be
#'   rejected or not for each set of p-values (row).
#'
#' @seealso
#'   * [graph_test_closure()] for closed graphical multiple comparison
#'   procedures.
#'   * [graph_test_shortcut()] for shortcut graphical multiple comparison
#'   procedures.
#'
#' @rdname graph_test_fast
#'
#' @keywords internal
#'
graph_test_closure_fast <- function(p,
                                    alpha,
                                    adjusted_weights,
                                    matrix_intersections) {
  # Mask by intersection membership *before* reducing over hypotheses: a
  # hypothesis not in an intersection must never count toward rejecting it.
  # Otherwise a hypothesis with p-value 0 and weight 0 (so `0 <= 0 * alpha` is
  # TRUE) would mark intersections it does not belong to as rejected (#47).
  rej_hyps <- t(p <= alpha * t(adjusted_weights)) & (matrix_intersections == 1)

  # "+ 0" converts to integer from logical
  matrixStats::colSums2(
    matrix_intersections * matrixStats::rowMaxs(rej_hyps + 0)
  ) == 2^(ncol(adjusted_weights) - 1)
}

#' @rdname graph_test_fast
#' @keywords internal
graph_test_closure_vectorized <- function(p_sim,
                                          alpha,
                                          adjusted_weights,
                                          matrix_intersections,
                                          groups_simes = list(),
                                          groups_hochberg = list(),
                                          max_elements = 5e5) {
  num_hyps <- ncol(p_sim)
  num_sims <- nrow(p_sim)
  num_intersections <- nrow(matrix_intersections)

  # Rows of these matrices are repeated below, once per simulation. Dropping
  # the dimnames avoids repeating the names as well.
  dimnames(p_sim) <- NULL
  dimnames(adjusted_weights) <- NULL
  dimnames(matrix_intersections) <- NULL

  # Hypotheses whose adjusted weights do not depend on p-values (Bonferroni and
  # parametric tests)
  hyps_fixed <-
    setdiff(seq_len(num_hyps), unlist(c(groups_simes, groups_hochberg)))
  critical_values <- alpha * adjusted_weights

  # A hypothesis can only reject the intersection hypotheses that it belongs
  # to. Restricting each hypothesis to these rows of the weighting strategy
  # also prevents a hypothesis with p-value 0 and weight 0 (so
  # `0 <= 0 * alpha` is TRUE) from rejecting other intersections (#47).
  intersections_with <- lapply(
    seq_len(num_hyps),
    function(hyp) which(matrix_intersections[, hyp] == 1)
  )

  rejected <- matrix(FALSE, nrow = num_sims, ncol = num_hyps)

  # `graph_test_closure_fast()` is applied to all simulations at once, rather
  # than to one simulation at a time. Simulations are processed in batches,
  # because the rejection indicators of all intersection hypotheses are needed
  # for all simulations in a batch.
  #
  # Each batch repeats some work that does not depend on the number of
  # simulations in it, such as extracting the weights of the intersection
  # hypotheses that a hypothesis belongs to. This work would dominate if a
  # batch only had a few simulations, which `max_elements` alone gives for
  # many hypotheses. A batch therefore has at least `2 * num_hyps`
  # simulations, which needs memory of the same order as the weighting
  # strategy itself.
  batch_size <- max(2 * num_hyps, floor(max_elements / num_intersections))
  batch_starts <- (seq_len(ceiling(num_sims / batch_size)) - 1) * batch_size + 1

  for (batch_start in batch_starts) {
    sims <- batch_start:min(batch_start + batch_size - 1, num_sims)
    num_sims_batch <- length(sims)
    p <- p_sim[sims, , drop = FALSE]

    # Simulation x intersection hypothesis. An intersection hypothesis is
    # rejected if it is rejected by at least one of its hypotheses.
    rejected_intersections <-
      matrix(FALSE, nrow = num_sims_batch, ncol = num_intersections)

    # Bonferroni and parametric tests: p_i <= alpha * adjusted weight
    for (hyp in hyps_fixed) {
      rows <- intersections_with[[hyp]]

      rejected_intersections[, rows] <- rejected_intersections[, rows] |
        p[, hyp] <= rep(critical_values[rows, hyp], each = num_sims_batch)
    }

    # Simes tests: The adjusted weight of a hypothesis is the sum of weights of
    # hypotheses in its group whose p-values are not larger than its own. It
    # depends on the order of p-values, so it differs between simulations.
    # Hypotheses outside an intersection hypothesis have a weight of 0 and do
    # not contribute to the sum.
    for (group in groups_simes) {
      p_group <- p[, group, drop = FALSE]

      for (i in seq_along(group)) {
        rows <- intersections_with[[group[[i]]]]

        # Simulation x hypothesis in the group
        not_larger <- p_group <= p_group[, i]
        storage.mode(not_larger) <- "double"

        # Simulation x intersection hypothesis
        adjusted_weights_simes <-
          tcrossprod(not_larger, adjusted_weights[rows, group, drop = FALSE])

        rejected_intersections[, rows] <- rejected_intersections[, rows] |
          p_group[, i] <= alpha * adjusted_weights_simes
      }
    }

    # Hochberg tests: The adjusted weight of a hypothesis is the total weight
    # of its group divided by one plus the number of hypotheses in its group
    # and in the intersection hypothesis whose p-values are larger than its own
    for (group in groups_hochberg) {
      p_group <- p[, group, drop = FALSE]
      weights_group <- rowSums(adjusted_weights[, group, drop = FALSE])

      for (i in seq_along(group)) {
        rows <- intersections_with[[group[[i]]]]

        larger <- p_group > p_group[, i]
        storage.mode(larger) <- "double"

        # Simulation x intersection hypothesis
        num_larger <-
          tcrossprod(larger, matrix_intersections[rows, group, drop = FALSE])

        adjusted_weights_hochberg <-
          rep(weights_group[rows], each = num_sims_batch) / (num_larger + 1)

        rejected_intersections[, rows] <- rejected_intersections[, rows] |
          p_group[, i] <= alpha * adjusted_weights_hochberg
      }
    }

    # A hypothesis is rejected if all intersection hypotheses that it belongs
    # to are rejected
    for (hyp in seq_len(num_hyps)) {
      rejected[sims, hyp] <- matrixStats::rowAlls(
        rejected_intersections,
        cols = intersections_with[[hyp]]
      )
    }
  }

  rejected
}

#' @rdname graph_test_fast
#' @keywords internal
graph_test_shortcut_fast <- function(p, alpha, adjusted_weights) {
  num_hyps <- ncol(adjusted_weights)
  # There is a mapping from current rejected hypotheses to corresponding row of
  # the closure weights matrix by treating the rejected vector as a binary
  # number. This line creates a vector of binary place values.
  binary_slots <- 2^(num_hyps:1 - 1)
  nrow_critical <- nrow(adjusted_weights)

  rejected <- vector("logical", num_hyps)

  while (!all(rejected)) {
    # The actual mapping to intersection number is to treat the rejected vector
    # as a binary number, then count that many lines up from the bottom of the
    # weights matrix, then go down one line
    intersection_num <-
      nrow_critical - sum(binary_slots * !rejected) + 1
    # Only hypotheses still in the current intersection (i.e. not yet rejected)
    # can be rejected in this step. Without the `!rejected` guard, a hypothesis
    # with p-value 0 and weight 0 (so `0 <= 0 * alpha` is TRUE) would be flagged
    # again every iteration, so `rejected` would stop changing while
    # `any(rejected_step)` stayed TRUE, looping forever (#47).
    rejected_step <-
      !rejected &
        p <= adjusted_weights[intersection_num, , drop = TRUE] * alpha

    if (!any(rejected_step)) {
      break
    } else {
      rejected <- rejected | rejected_step
    }
  }

  rejected
}

#' @rdname graph_test_fast
#' @keywords internal
graph_test_shortcut_vectorized <- function(p_sim, alpha, adjusted_weights) {
  num_hyps <- ncol(adjusted_weights)
  # The same mapping from rejected hypotheses to a row of the closure weights
  # matrix as in `graph_test_shortcut_fast()`
  binary_slots <- 2^(num_hyps:1 - 1)
  nrow_critical <- nrow(adjusted_weights)

  # Rows of this matrix are repeated below, once per simulation. Dropping the
  # dimnames avoids repeating the row names as well.
  critical_values <- adjusted_weights * alpha
  dimnames(critical_values) <- NULL

  rejected <- matrix(FALSE, nrow = nrow(p_sim), ncol = num_hyps)

  # `graph_test_shortcut_fast()` is applied to all simulations at once. Each
  # pass of the loop is one step of the shortcut procedure for every simulation
  # that can still reject a hypothesis: a simulation leaves `active` as soon as
  # a step rejects nothing new, or once all of its hypotheses are rejected.
  # There are at most `num_hyps` passes.
  active <- seq_len(nrow(p_sim))

  while (length(active) > 0) {
    rejected_active <- rejected[active, , drop = FALSE]

    # The row of the closure weights matrix for each simulation's current
    # intersection, i.e. its hypotheses not yet rejected
    intersection_num <-
      nrow_critical - drop((!rejected_active) %*% binary_slots) + 1

    # As in `graph_test_shortcut_fast()`, only hypotheses not yet rejected can
    # be rejected in this step (#47)
    rejected_step <-
      !rejected_active &
        p_sim[active, , drop = FALSE] <=
          critical_values[intersection_num, , drop = FALSE]

    has_new_rejection <- matrixStats::rowAnys(rejected_step)

    if (!any(has_new_rejection)) {
      break
    }

    active <- active[has_new_rejection]
    rejected_active <-
      rejected_active[has_new_rejection, , drop = FALSE] |
        rejected_step[has_new_rejection, , drop = FALSE]
    rejected[active, ] <- rejected_active

    active <- active[!matrixStats::rowAlls(rejected_active)]
  }

  rejected
}
