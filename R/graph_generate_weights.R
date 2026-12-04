#' Generate the weighting strategy based on a graphical multiple comparison
#' procedure
#'
#' @description
#' A graphical multiple comparison procedure defines a closed test procedure,
#' which tests each intersection hypothesis and reject an individual hypothesis
#' if all intersection hypotheses involving it have been rejected. An
#' intersection hypothesis represents the parameter space where individual null
#' hypotheses involved are true simultaneously.
#'
#' The closure based on a graph consists of all updated graphs (corresponding
#' to intersection hypotheses) after all combinations of hypotheses are deleted.
#' For a graphical multiple comparison procedure with \eqn{m} hypotheses, there
#' are \eqn{2^{m}-1} updated graphs (intersection hypotheses), including the
#' initial graph (the overall intersection hypothesis). The weighting strategy
#' of this graph consists of hypothesis weights from all \eqn{2^{m}-1} updated
#' graphs (intersection hypotheses). The algorithm to derive the weighting
#' strategy is based on Algorithm 1 in Bretz et al. (2011).
#'
#' @inheritParams graph_update
#'
#' @return A numeric matrix of all intersection hypotheses and their hypothesis
#' weights. For a graphical multiple comparison procedure with \eqn{m} hypotheses,
#' the number of rows is \eqn{2^{m}-1}, each of which corresponds to an intersection
#' hypothesis. The number of columns is \eqn{2\cdot m}. The first \eqn{m} columns
#' indicate which individual hypotheses are included in a given intersection
#' hypothesis and the second half of columns provide hypothesis weights for each
#' individual hypothesis for a given intersection hypothesis.
#'
#' @section Performance:
#' Generation of intersection hypotheses is closely related to the power set
#' of a given set of indices. As the number of hypotheses increases, the memory
#' and time usage can grow quickly (e.g., at a rate of \eqn{O(2^n)}). There are also
#' multiple ways to implement Algorithm 1 in Bretz et al. (2011). See
#' `vignette("generate-closure")` for more information about generating
#' intersection hypotheses and comparisons of different approaches to calculate
#' weighting strategies.
#'
#' @seealso
#'   [graph_test_closure()] for graphical multiple comparison procedures using
#'   the closed test.
#'
#' @rdname graph_generate_weights
#'
#' @export
#'
#' @references
#'   Bretz, F., Posch, M., Glimm, E., Klinglmueller, F., Maurer, W., and
#'   Rohmeyer, K. (2011). Graphical approaches for multiple comparison
#'   procedures using weighted Bonferroni, Simes, or parametric tests.
#'   \emph{Biometrical Journal}, 53(6), 894-913.
#'
#' @examples
#' # A graphical multiple comparison procedure with two primary hypotheses (H1
#' # and H2) and two secondary hypotheses (H3 and H4)
#' # See Figure 1 in Bretz et al. (2011).
#' hypotheses <- c(0.5, 0.5, 0, 0)
#' transitions <- rbind(
#'   c(0, 0, 1, 0),
#'   c(0, 0, 0, 1),
#'   c(0, 1, 0, 0),
#'   c(1, 0, 0, 0)
#' )
#' g <- graph_create(hypotheses, transitions)
#'
#' graph_generate_weights(g)
graph_generate_weights <- function(graph) {
  test_graph_names(graph)

  hyp_names <- names(graph$hypotheses)
  num_hyps <- length(graph$hypotheses)
  num_intersections <- 2^num_hyps - 1

  # Each intersection hypothesis (child) is obtained from an earlier one
  # (parent) by deleting a single hypothesis, so that only a one-step update
  # of the parent graph is needed. The rows are ordered such that the last
  # hypothesis is deleted from row 1 to give row 2, the second last hypothesis
  # from rows 1-2 to give rows 3-4, the third last from rows 1-4 to give rows
  # 5-8, and so on. All children that delete the same hypothesis are therefore
  # calculated at once, with one row of `matrix_weights` and one slice of
  # `transitions` per graph, rather than one graph at a time.
  matrix_intersections <- matrix(0, nrow = num_intersections, ncol = num_hyps)
  matrix_weights <- matrix(0, nrow = num_intersections, ncol = num_hyps)
  matrix_intersections[1, ] <- 1
  matrix_weights[1, ] <- graph$hypotheses

  # Transition weights of the graphs calculated so far, with dimensions
  # graph x origin hypothesis x destination hypothesis. Deleted hypotheses keep
  # their column, filled with zeros. A hypothesis is never deleted twice, so
  # once it has been deleted from all graphs its row is no longer needed, and
  # only the rows of hypotheses still to be deleted are kept.
  transitions <- array(graph$transitions, dim = c(1, num_hyps, num_hyps))
  num_graphs <- 1

  for (delete in rev(seq_len(num_hyps))) {
    parents <- seq_len(num_graphs)
    # Deleting the only hypothesis of the last graph would leave an empty graph
    if (delete == 1) parents <- parents[-num_graphs]
    num_children <- length(parents)
    if (num_children == 0) break
    children <- num_graphs + seq_len(num_children)

    # Transition weights from the deleted hypothesis: graph x destination
    transitions_from_delete <- transitions[parents, delete, , drop = FALSE]
    dim(transitions_from_delete) <- c(num_children, num_hyps)

    # Hypothesis weights: w_j + w_delete * g_delete,j
    weights_children <- matrix_weights[parents, , drop = FALSE] +
      matrix_weights[parents, delete] * transitions_from_delete
    weights_children[, delete] <- 0
    matrix_weights[children, ] <- weights_children

    intersections_children <- matrix_intersections[parents, , drop = FALSE]
    intersections_children[, delete] <- 0
    matrix_intersections[children, ] <- intersections_children

    if (delete > 1) {
      # Hypotheses still to be deleted, whose transition weights are updated
      origins <- seq_len(delete - 1)
      dims_children <- c(num_children, delete - 1, num_hyps)

      # g_j,k for the origins j
      transitions_parents <- transitions[parents, origins, , drop = FALSE]
      # g_j,delete
      transitions_to_delete <- transitions_parents[, , delete]
      dim(transitions_to_delete) <- c(num_children, delete - 1)

      # 1 - g_j,delete * g_delete,j
      denominator <- 1 -
        transitions_to_delete *
          transitions_from_delete[, origins, drop = FALSE]

      # Transition weights: (g_j,k + g_j,delete * g_delete,k) / denominator.
      # The two factors of the product are expanded to graph x origin x
      # destination: the first is constant over destinations, the second over
      # origins.
      transitions_children <- (
        transitions_parents +
          array(transitions_to_delete, dim = dims_children) *
            array(
              transitions_from_delete[
                ,
                rep(seq_len(num_hyps), each = delete - 1),
                drop = FALSE
              ],
              dim = dims_children
            )
      ) / array(denominator, dim = dims_children)

      transitions_children[array(denominator <= 0, dim = dims_children)] <- 0
      # No transition from a hypothesis to itself
      transitions_children[
        cbind(
          rep(seq_len(num_children), delete - 1),
          rep(origins, each = num_children),
          rep(origins, each = num_children)
        )
      ] <- 0
      # No transition to the deleted hypothesis
      transitions_children[, , delete] <- 0

      transitions_all <- array(
        0,
        dim = c(num_graphs + num_children, delete - 1, num_hyps)
      )
      transitions_all[parents, , ] <- transitions_parents
      transitions_all[children, , ] <- transitions_children
      transitions <- transitions_all
    }

    num_graphs <- num_graphs + num_children
  }

  weighting_strategy <- cbind(matrix_intersections, matrix_weights)
  dimnames(weighting_strategy) <-
    list(seq_len(num_intersections), c(hyp_names, hyp_names))

  weighting_strategy
}
