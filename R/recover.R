#' Recover a causal effect from selection bias
#'
#' @description
#' Derives an expression for the interventional distribution of `y` under the
#' intervention `do(x)` in the whole population when the data come from a
#' subpopulation selected by a selection mechanism, with the RC algorithm of
#' Bareinboim and Tian (2015). Only the distribution of the variables in the
#' selected subpopulation is assumed to be available.
#'
#' @details
#' The graph `G` contains a single selection variable, named by `selection`
#' or, in an `igraph` graph, marked by the vertex attribute
#' `description = "S"`. Its parents are the variables that affect the
#' selection, and it cannot have children. In the resulting expression, the
#' selection is shown as the conditioning event `S = 1`, where `S` is the name
#' of the selection variable. The graph can be given in the forms accepted by
#' [causal_effect()]: a character string in the syntax of the dosearch
#' package, a `caugi` ADMG, or an `igraph` graph in which bidirected edges are
#' pairs of reciprocal directed edges with the edge attribute
#' `description = "U"`.
#'
#' @param y A character vector of the variables of interest, that is, the
#'   outcome variables of the interventional distribution. At least one
#'   variable is required.
#' @param x A character vector of the variables that are intervened on.
#'   `x` and `y` must be disjoint.
#' @param G The causal diagram with a single selection variable: a
#'   character string in the syntax of the dosearch package, a `caugi` ADMG,
#'   or an `igraph` graph in the syntax of the package.
#' @param expr A logical value. If `TRUE` (the default), the result is
#'   returned as a character string in LaTeX syntax. Otherwise, an object of
#'   class `probability` is returned, which can be converted into a string
#'   with [get_expression()].
#' @param steps A logical value. If `TRUE`, a list is returned that also
#'   contains the derivation steps of the algorithm; see the Value section.
#' @param primes A logical value. If `TRUE`, prime symbols are appended to
#'   summation variables to distinguish them from other instantiations of
#'   the same variables. Only used when `expr = TRUE`.
#' @param stop_on_nonid A logical value. If `TRUE` (the default), an error
#'   is signalled when the effect is found not to be recoverable. Otherwise the
#'   algorithm runs to completion and the result tells that the effect is
#'   not recoverable; see the Value section.
#' @param selection The name of the selection variable. Needed when `G` is a
#'   character string or a `caugi` graph. In an `igraph` graph, a vertex with
#'   the vertex attribute `description = "S"` is the selection variable.
#' @returns
#' If `steps = FALSE` and `expr = TRUE`, a character string containing the
#' expression in LaTeX syntax, or an empty string if the effect is not
#' recoverable and `stop_on_nonid = FALSE`.
#'
#' If `steps = FALSE` and `expr = FALSE`, an object of class `probability`
#' that describes the expression, with the attributes `algorithm` (`"rc"`)
#' and `query` (a list with the elements `y`, `x` and `s`), or `NULL` if the
#' effect is not recoverable and `stop_on_nonid = FALSE`.
#'
#' If `steps = TRUE`, a list with the elements
#' * `P`: the expression as described above, as a character string if
#'   `expr = TRUE` and as a `probability` object otherwise.
#' * `steps`: the derivation steps as a tree of nested lists. Each node has
#'   an element `call`, which records the arguments of the recursive call of
#'   the algorithm, the `line` of the algorithm that was applied and a logical
#'   `id` telling whether the call succeeded, and an element `branch`, which
#'   is the list of the nodes of the recursive calls made at that line.
#' * `id`: `TRUE` if the effect was recovered and `FALSE` otherwise.
#' @references
#' Bareinboim E., Tian J. 2015 Recovering Causal Effects From Selection Bias.
#' *Proceedings of the 29th AAAI Conference on Artificial Intelligence*,
#' 3475--3481.
#' @author Santtu Tikka
#' @seealso [causal_effect()], [generalize()], [get_expression()],
#'   [parse_graphml()]
#' @examples
#' # The selection depends on W_2, a parent of X that is confounded with W_1
#' g <- "W_1 -> X; W_2 -> X; X -> Y; W_2 -> S; W_1 <-> W_2; W_1 <-> Y"
#' recover(y = "Y", x = "X", G = g, selection = "S")
#'
#' # The same graph as an igraph graph, where the selection variable has the
#' # description "S"
#' if (requireNamespace("igraph", quietly = TRUE)) {
#'   h <- igraph::graph_from_literal(
#'     W_1 -+ X, W_2 -+ X, X -+ Y, W_2 -+ S,
#'     W_1 -+ W_2, W_2 -+ W_1, W_1 -+ Y, Y -+ W_1,
#'     simplify = FALSE
#'   )
#'   h <- igraph::set_edge_attr(h, "description", index = 5:8, value = "U")
#'   h <- igraph::set_vertex_attr(h, "description", index = "S", value = "S")
#'   recover(y = "Y", x = "X", G = h)
#' }
#' @export
recover <- function(y, x, G, expr = TRUE, steps = FALSE, primes = FALSE,
                    stop_on_nonid = TRUE, selection = NULL) {
  check_variables(y, "y", empty = FALSE)
  check_variables(x, "x", null = TRUE)
  check_flags(
    expr = expr,
    steps = steps,
    primes = primes,
    stop_on_nonid = stop_on_nonid
  )
  selection <- selection_names(selection)
  input <- prepare_graph(G, "G", selection)
  G <- input$graph
  check_present(selection, "selection", graph_nodes(G))
  s <- selection_variables(G)
  if (length(s) == 0) {
    stop("No selection variables present in the diagram.", call. = FALSE)
  }
  if (length(s) > 1) {
    stop("Multiple selection variables are not supported.", call. = FALSE)
  }
  G_obs <- observed_graph(G)
  topo <- topological_order(G)
  v_s <- graph_nodes(G)
  if (length(setdiff(children(s, G_obs, topo), s)) > 0) {
    stop("The selection variable in 'G' cannot have children.", call. = FALSE)
  }
  check_not_selection(y, "y", s)
  check_not_selection(x, "x", s)
  check_present(y, "y", topo)
  check_present(x, "x", topo)
  check_disjoint(x, y, "x", "y")
  G_causal <- causal_subgraph(G, setdiff(v_s, s))
  v <- topo[topo %in% graph_nodes(G_causal)]
  T_prime <- setdiff(v, x)
  G_T_prime <- causal_subgraph(G_causal, T_prime)
  G_T_prime_obs <- observed_graph(G_T_prime)
  D <- ancestors(y, G_T_prime_obs, topo)
  G_D <- causal_subgraph(G_causal, D)
  cc <- c_components(G_D, topo)
  cg <- length(cc)
  res <- probability()
  tree <- list()
  tree$call <- list(
    y = y,
    x = x,
    d = D,
    T.prime = T_prime,
    P = probability(var = v, cond = paste0(s, " = 1")),
    G = G,
    line = 1,
    v = v,
    id = FALSE
  )
  product_list <- vector(mode = "list", length = cg)
  nxt_list <- vector(mode = "list", length = cg)
  id_list <- logical(cg)
  for (i in seq_len(cg)) {
    nxt_list[[i]] <- rc(cc[[i]], probability(var = v, cond = s), G, topo, tree)
    product_list[[i]] <- nxt_list[[i]]$P
    tree$branch[[i]] <- nxt_list[[i]]$tree
    id_list[i] <- nxt_list[[i]]$tree$call$id
  }
  tree$call$id <- all(id_list)
  if (steps) {
    tree <- export_steps(tree, input$format)
  }
  if (all(id_list)) {
    if (length(product_list) > 1) {
      res$sumset <- setdiff(D, y)
      res$product <- TRUE
      res$children <- product_list
    } else {
      res <- product_list[[1]]
      res$sumset <- union(res$sumset, setdiff(D, y))
    }
    res <- activate_selection_variable(res, s)
    attr(res, "algorithm") <- "rc"
    attr(res, "query") <- list(y = y, x = x, s = s)
    if (expr) {
      res <- get_expression(res, primes)
    }
    if (steps) {
      return(list(P = res, steps = tree, id = TRUE))
    }
    return(res)
  }
  if (stop_on_nonid) {
    stop("Not recoverable.", call. = FALSE)
  }
  res <- probability()
  attr(res, "algorithm") <- "rc"
  attr(res, "query") <- list(y = y, x = x, s = s)
  if (steps) {
    return(list(P = res, steps = tree, id = FALSE))
  }
  if (expr) {
    return("")
  }
  NULL
}
