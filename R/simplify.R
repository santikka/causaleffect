#' Simplify
#'
#' This function algebraically simplifies probabilistic expressions given by the ID algorithm from \link{causal_effect}. It always attempts to perform maximal simplification, meaning that as many variables of the set are removed as possible. If the simplification in terms of the entire set cannot be completed, the intermediate result with as many variables simplified as possible should be returned.
#'
#' Run \link{causal_effect} with the graph information first, then use the output of \link{causal_effect} as the \code{P} in \link{parse_expression}. Use the output from \link{parse_expression} as the \code{P} in \code{simplify}.
#'
#' For further information, see Tikka & Karvanen (2017) "Simplifying Probabilistic Expressions in Causal Inference" Algorithm 1.
#'
#' @param P probability object created with \link{probability()}. The probabilistic expression that will be simplified.
#' @param topo The topological order of the vertices of `G`, from \code{topological_order(G)}.
#' @param G_unobs object created with \link{unobserved_graph(G)}. Separate graph that turns bidirected edges into explicit nodes for unobserved confounders.
#' @param G The internal graph of the causal diagram (see graph.R). Includes bidirected edges.
#' @param G_obs object created with \link{observed_graph(G)}. Separate graph that does not contain bidirected edges (only contains the directed edges with observed nodes).
#' @return \code{simplify()} will return the simplified atomic expression in a list structure. For example (from example below):
#'  \preformatted{
#'  $var: character(0)
#'
#'  $cond: character(0)
#'
#'  $sumset: [1] "z"
#'
#'  $do: character(0)
#'
#'  $product: [1] TRUE
#'
#'  $fraction: [1] FALSE
#'
#'  $sum: [1] FALSE
#'
#'  $children: list()
#'
#'  $den: list()
#'
#'  $num: list()
#'
#'  $domain: [1] 0
#'
#'  $weight: [1] 0
#'
#'  $attr(,"class"): [1] "probability"}
#'
#'
#' This long list structure can be converted into a string formatted in LaTeX syntax by the \code{get_expression} function. For example:
#'
#'
#' \preformatted{string_expression <- simplify(P, topo, G_unobs, G, G_obs)
#' get_expression(string_expression)
#'
#' The resulting string should look like (from example below): "\\sum_{w}P(y|w,x)P(w)"}
#'
#' @references Tikka, S., & Karvanen, J. (2017). Simplifying probabilistic expressions in causal inference. Journal of Machine Learning Research, 18(36), 1-30.
#'
#' @author Haley Hummel,
#' Psychology PhD student at Oregon State University
#'
#' @seealso \code{\link{causal_effect}}, \code{\link{parse_expression}}, \code{\link{get_expression}}, \code{\link{probability}}
#'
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
#' # run causal_effect. simplify = TRUE vs. simplify = FALSE matters — as a simplification
#' # procedure is applied to the resulting probability object if simplify = TRUE.
#' # d-separation and the rules of do-calculus are applied repeatedly to simplify
#' # the expression. The procedure is NOT applied if simplify = FALSE.
#' causal_effect("y", "x", G = G_1, expr = FALSE, simplify = TRUE)
#'
#' # causal_effect generates a probability structure, which can then be applied to be the
#' # input of the function parse_expression.
#' parse_expression(causal_effect_output, topo_1, G_1_unobs, G_1, G_1_obs)
#'
#' # parse_expression generates a list structure, which can then be applied to be the
#' # input of the simplify function.
#' # call simplify function, which will print out the simplified list structure
#' simplify(parse_expression_output, topo_1, G_1_unobs, G_1, G_1_obs)
#' }
#'
#' @keywords models manip math utilities
#' @concept probabilistic expressions
#' @concept graph theory
#' @concept causal inference
#' @noRd
simplify <- function(P, topo, G_unobs, G, G_obs) {
  # initialize j to 0
  j <- 0
  # WHILE loop runs until all elements in P['sumset'] are processed
  while (j < length(P$sumset)) {
    # make a copy of original expression P (P_orig) used to go back to original
    # expression if simplification does not work
    P_orig <- P
    irl_len <- 0
    irrel <- NULL
    terms <- list()
    vars <- sapply(P$children, "[[", "var")
    # initialize all other variables
    j <- j + 1
    i <- which(vars == P$sumset[j])
    # The procedure needs a single term headed by the summed variable.
    if (length(i) != 1) {
      next
    }
    k <- 1
    R_var <- character()
    R_var <- character()
    R_cond <- list()
    J <- character()
    D <- character()
    # remove irrelevant terms from expression to reduce complexity
    if (i > 1) {
      irrel <- irrelevant(P$children[1:(i-1)], P$sumset[j], P$sumset, G_unobs)
      irl_len <- length(irrel)
      if (irl_len > 0) {
        i <- i - irl_len
        # An irrelevant term does not depend on the summed variable given
        # its other conditioning variables, so the variable is removed from
        # its conditioning set as the term leaves the summation.
        terms <- lapply(P$children[irrel], function(term) {
          term$cond <- setdiff(term$cond, P$sumset[j])
          term
        })
        P$children[irrel] <- NULL
        vars <- vars[-irrel]
      }
    }
    # topological sorting - separate variables into Missing (M) and Observed (O)
    M <- topo[!(topo %in% vars)]
    O <- topo[(topo %in% vars)]
    # perform join operation (join components of expression to simplify). If successful,
    # update the components accordingly. If fails, break loop & reset expression.
    while (k <= i) {
      joint <- join(J, D, P$children[[k]]$var, P$children[[k]]$cond, P$sumset[j], M, O, G_unobs, G, G_obs, topo)
      if (length(joint[[1]]) <= length(J)) {
        J <- character()
        D <- character()
        k <- 1
        break
      } else {
        J <- joint[[1]]
        D <- joint[[2]]
        if (length(joint) > 2) {
          R_var <- union(R_var, joint[[3]])
          R_cond <- c(R_cond, list(joint[[4]]))
          M <- setdiff(M, R_var)
        } else {
          k <- k + 1
        }
      }
    }
    # if simplification possible, factorize expression using intermediate sets and
    # update sumset.Check for further elimination of redundant terms using cancel().
    if (k == i + 1) {
      P <- factorize(J, D, P, topo, i)
      S <- P$sumset[j]
      P$sumset <- P$sumset[-j]
      reverted <- FALSE
      if (length(R_var) > 0) {
        P_cancel <- cancel(P, R_var, R_cond, S)
        if (identical(P_cancel, P)) {
          # P_orig still contains the irrelevant terms.
          P <- P_orig
          reverted <- TRUE
        } else {
          P <- P_cancel
          j <- 0
        }
      } else j <- 0
      if (irl_len > 0 && !reverted) P$children <- c(terms, P$children)
    } else P <- P_orig
  }
  # return simplified expression, or the original if simplification was not possible.
  return(P)
}
