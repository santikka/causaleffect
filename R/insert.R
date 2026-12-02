#' Insert
#'
#' \code{Insert} will insert a missing variable into a joint distribution \eqn{P(J|D)}
#' using d-separation criteria in a given graph \code{G}.
#' It is called when there are variables without corresponding terms in the expression
#'
#' @param J character vector. The set of variables representing the joint distribution.
#' @param D character vector. The set of variables representing the conditioning set of the joint distribution.
#' @param M character vector. The variable to be inserted.
#' @param cond character vector. The set of conditioning variables.
#' @param S character vector. The current summation variable.
#' @param O character vector. The set of observed variables.
#' @param G_unobs The graph in which separation is tested: the internal graph `G` with its bidirected edges (m-separation), see graph.R.
#' @param G The internal graph of the causal diagram (see graph.R). Includes bidirected edges.
#' @param G_obs The internal graph `G` without its bidirected edges, from \code{observed_graph(G)}.
#' @param topo The topological order of the vertices of `G`, from \code{topological_order(G)}.
#' @return \code{Insert} returns a list with:
#' \code{J_new}{character vector. An updated set of joint distribution variables.}
#' \code{D_new}{character vector. An updated set of conditioning variables.}
#' \code{M}{character vector. The inserted variable.}
#' \code{ds[[i]]}{character vector. The subset from the power set used in the insertion.}
#' However, if no conditions were met, \code{insert} will return the original \code{J} and \code{D}.
#'
#' @references Tikka, S., & Karvanen, J. (2017). Simplifying probabilistic expressions in causal inference. Journal of Machine Learning Research, 18(36), 1-30.
#'
#' @author Haley Hummel,
#' Psychology PhD student at Oregon State University
#'
#' @examples
#' \dontrun{
#' # defining the internal graph G_1 (see graph.R) and its topological order
#' input_1 <- prepare_causal_graph("x -> y; z -> x; z -> y; x <-> z")
#' G_1 <- input_1$graph
#' topo_1 <- input_1$topo
#'
#' # the observed part of G_1, without its bidirected edges
#' G_1_obs <- observed_graph(G_1)
#'
#' # separation is tested in G_1 itself, with its bidirected edges
#' G_1_unobs <- G_1
#'
#' # we can obtain the following from running simplify(P_1, topo_1, G_1_unobs, G_1,
#' # G_1_obs) with break points (the browser() function). I added print statements
#' # after step #5 in simplify():
#' # Step 6 - Inside nested while loop before join operation
#' # P$children[[k]]$var: y (this represents vari in simplify())
#' # P$children[[k]]$cond: z x (this represents cond in simplify())
#' # P$sumset[j]: z (this reprensents S in simplify())
#'
#' J_1 <- character()
#' D_1 <- character()
#' M_1 <- "x"
#' cond_1 <- c("z", "x")
#' S_1 <- "z"
#' O_1 <- c("z", "y")
#'
#' # we can obtain the following from the graph information:
#' # G_unobs = G_1_unobs
#' # G = G_1
#' # G_obs = G_1_obs
#' # topo = topo_1
#'
#' # we expect the output from this (representing J, D) to be:
#' # [1] character(0)
#' # [2] character(0)
#'
#' insert(J_1, D_1, M_1, cond_1, S_1, O_1, G_1_unobs, G_1, G_1_obs, topo_1)
#' }
#'
#' @seealso \code{\link{join}}, \code{\link{simplify}}, \code{\link{wrap_dsep}}, \code{\link{powerset}}
#'
#' @keywords models manip math utilities
#' @keywords graphs methods multivariate distribution probability
#' @concept probabilistic expressions
#' @concept graph theory
#' @concept joint distribution
#' @concept causal inference
#' @concept d-separation
#' @noRd
insert <- function(J, D, M, cond, S, O, G_unobs, G, G_obs, topo) {
  # Identify which elements of M are in D
  mis_ind <- which(M %in% D)
  # If no elements of M are in D, return original J and D
  if (length(mis_ind) == 0) return(list(J, D))
  
  # Identify the missing variable to be inserted
  mis <- M[mis_ind]
  M <- mis[length(mis)]
  # If M is in cond, return original J and D
  if (M %in% cond) return(list(J, D))
  
  # Find the first element of J in the topological ordering 'topo'.
  # Set V_prev to this element
  # V_pi is set of vertices that are the ancestors of (precede) V_prev.
  J_min <- min(which(J %in% topo))
  V_prev <- J[J_min]
  ind <- which(topo == V_prev)
  # Get all vertices before V_prev in topological order
  V_pi <- topo[0:(ind-1)]
  
  # Compute the power set of V_pi excluding M.
  # n is the numbere of subsets in the power set.
  ds <- powerset(setdiff(V_pi, M))
  n <- length(ds)
  # Create the candidate set add
  for (i in 1:n) {
    add <- union(ds[[i]], M)
    # Compute the set A
    a_set <- union(setdiff(add, D), setdiff(D, add))
    
    # Check the d-separation criteria
    if (wrap_dsep(G_unobs, J, a_set, setdiff(D, a_set)) &&
        wrap_dsep(G_unobs, M, S, setdiff(ds[[i]], S))) {
      # Update J_new and D_new
      J_new <- union(J, M)
      D_new <- ds[[i]]
      return(list(J_new, D_new, M, ds[[i]]))
    }
  }
  # If no conditions were met, return original J and D
  return(list(J, D))
}
