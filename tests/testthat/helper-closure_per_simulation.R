# Closure testing of one simulation at a time, as a reference for
# `graph_test_closure_vectorized()` and `graph_test_closure_shortcut_first()`.
# Simes and Hochberg adjusted weights are calculated for each simulation with
# `adjust_weights_simes()` and `adjust_weights_hochberg()`, and each simulation
# is tested with `graph_test_closure_fast()`. The arguments are those of
# `graph_test_closure_vectorized()`, and `adjusted_weights` needs hypothesis
# names as column names.
closure_per_simulation <- function(p_sim,
                                   alpha,
                                   adjusted_weights,
                                   matrix_intersections,
                                   groups_simes = list(),
                                   groups_hochberg = list()) {
  hyps_simes <- unlist(groups_simes)
  hyps_hochberg <- unlist(groups_hochberg)

  # `adjust_weights_simes()` and `adjust_weights_hochberg()` need groups to be
  # indexed by their positions within all Simes (Hochberg) hypotheses
  groups_simes_reduce <-
    lapply(groups_simes, function(group) which(hyps_simes %in% group))
  groups_hochberg_reduce <-
    lapply(groups_hochberg, function(group) which(hyps_hochberg %in% group))

  rejected <- matrix(NA, nrow = nrow(p_sim), ncol = ncol(p_sim))

  for (row in seq_len(nrow(p_sim))) {
    adjusted_weights_row <- adjusted_weights

    if (length(groups_simes) > 0) {
      # Columns are returned in the order of p-values, so they are matched by
      # hypothesis names
      adjusted_weights_simes <- adjust_weights_simes(
        adjusted_weights[, hyps_simes, drop = FALSE],
        p_sim[row, hyps_simes],
        groups_simes_reduce
      )
      adjusted_weights_row[, colnames(adjusted_weights_simes)] <-
        adjusted_weights_simes
    }

    if (length(groups_hochberg) > 0) {
      adjusted_weights_hochberg <- adjust_weights_hochberg(
        adjusted_weights[, hyps_hochberg, drop = FALSE],
        matrix_intersections[, hyps_hochberg, drop = FALSE],
        p_sim[row, hyps_hochberg],
        groups_hochberg_reduce
      )
      adjusted_weights_row[, colnames(adjusted_weights_hochberg)] <-
        adjusted_weights_hochberg
    }

    adjusted_weights_row[!matrix_intersections] <- 0

    rejected[row, ] <- graph_test_closure_fast(
      p_sim[row, ],
      alpha,
      adjusted_weights_row,
      matrix_intersections
    )
  }

  rejected
}
