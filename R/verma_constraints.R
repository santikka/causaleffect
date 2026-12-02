#' Find the Verma constraints of a causal model
#'
#' @description
#' Derives the Verma constraints implied by a semi-Markovian causal model on
#' the joint distribution of its observed variables, following Tian and Pearl
#' (2002). Verma constraints are equality constraints that are not
#' conditional independence constraints: a certain function of the joint
#' distribution, a c-factor obtained by summing a product of conditional
#' distributions over some variables, does not depend on some of its
#' arguments.
#'
#' `verma.constraints()` is an alias of `verma_constraints()`, kept for backward
#' compatibility.
#'
#' @details
#' The vertices are processed in a topological order. For each vertex, the
#' c-component that contains it in the subgraph induced by the vertex and its
#' predecessors is considered, together with the subsets of this c-component
#' that can be summed out, and every resulting c-factor whose arguments do not
#' include all parents of the original c-component gives a constraint.
#' Conditional independence constraints are not reported.
#'
#' @param G The causal diagram: a character string in the syntax of the
#'   dosearch package, a `caugi` DAG or ADMG, or an `igraph` graph in the
#'   syntax of the package, as in [causal_effect()]. The latent variables of
#'   the right-hand side expressions, one for each bidirected edge, are
#'   numbered in the order of the bidirected edges of `G`.
#' @returns A list of constraints, which is empty if the model implies no
#'   Verma constraints. Each constraint is a list with the elements
#' * `lhs.cfactor` and `rhs.cfactor`: character strings that give, in LaTeX
#'   syntax, the two c-factors that are equal by the constraint, the first one
#'   written in terms of the larger c-factor it is computed from,
#' * `lhs.expr` and `rhs.expr`: the expressions of these c-factors in LaTeX
#'   syntax, the first in terms of the observational distribution and the
#'   second in terms of the causal model with its latent variables, and
#' * `vars`: a character vector of the variables that the c-factor does not
#'   depend on.
#' @references
#' Tian, J., Pearl J. 2002 On Testable Implications of Causal Models with
#' Hidden variables. *Proceedings of the Eighteenth Conference on Uncertainty
#' in Artificial Intelligence*, 519--527.
#' @author Santtu Tikka
#' @seealso [causal_effect()]
#' @examples
#' # The graph of Verma and Pearl: a -> b -> c -> d with a bidirected edge
#' # between b and d. The constraint states that the c-factor of {b, d}
#' # summed over b does not depend on a.
#' verma_constraints("a -> b; b -> c; c -> d; b <-> d")
#' @export
verma_constraints <- function(G) {
  G <- prepare_graph(G, "G")$graph
  if (length(graph_nodes(G)) == 0L) {
    stop("Graph 'G' must have at least one vertex.", call. = FALSE)
  }
  G_obs <- observed_graph(G)
  G_unobs <- unobserved_graph(G)
  v <- topological_order(G)
  v_unobs <- topological_order(G_unobs)
  constraints <- list()
  s <- NULL
  for (i in seq_along(v)) {
    vi <- v[1:i]
    G_vi <- causal_subgraph(G, vi)
    cc <- c_components(G_vi, v)
    if (length(cc) > 1) {
      s <- Find(function(x) v[i] %in% x, cc)
    } else {
      s <- cc[[1]]
    }
    constraints <- c(
      constraints,
      q_constraints(s, v[i], G, G_obs, G_unobs, v, v_unobs, list())
    )
  }
  constraints
}

#' @rdname verma_constraints
#' @usage NULL
#' @export
verma.constraints <- verma_constraints
