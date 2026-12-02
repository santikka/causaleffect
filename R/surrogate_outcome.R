#' Identify a causal effect using surrogate outcomes
#'
#' @description
#' Derives an expression for the interventional distribution of `y` under the
#' intervention `do(x)` from the observational distribution and from
#' experiments in which the variables of interest were not necessarily
#' measured, but some other variables, the surrogate outcomes, were (Tikka
#' and Karvanen, 2019). The effect is derived with a variant of the
#' transportability algorithm of Bareinboim and Pearl (2014) in which each
#' experiment is treated as a source domain. The criterion is sufficient but
#' not necessary: an effect for which no expression is found may still be
#' identifiable.
#'
#' `surrogate.outcome()` is an alias of `surrogate_outcome()`, kept for backward
#' compatibility.
#'
#' @details
#' Each element of `S` describes one experiment as a list with two character
#' vectors: `Z`, the variables that were intervened on, and `W`, the
#' surrogate outcomes that were measured. The selection diagrams that describe
#' the experiments are constructed from `G` and `S` automatically. In the
#' resulting expression, an experimental term is a distribution of surrogate
#' outcomes of one experiment and shows all the variables intervened on in
#' that experiment as a subscript, also when the derivation needs only some
#' of them and the rules of do-calculus allow adding the others.
#' The causal diagram `G` can be given in the forms accepted by
#' [causal_effect()].
#'
#' @param y A character vector of the variables of interest, that is, the
#'   outcome variables of the interventional distribution. At least one
#'   variable is required.
#' @param x A character vector of the variables that are intervened on.
#'   `x` and `y` must be disjoint.
#' @param S A nonempty list of the available experiments. Each element is a
#'   list with the elements `Z` and `W`, which must be nonempty and disjoint;
#'   see Details.
#' @param G The causal diagram: a character string in the syntax of the
#'   dosearch package, a `caugi` DAG or ADMG, or an `igraph` graph in the
#'   syntax of the package, as in [causal_effect()].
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
#'   is signalled when the effect is found not to be identifiable. Otherwise the
#'   algorithm runs to completion and the result tells that the effect is
#'   not identifiable; see the Value section.
#' @returns
#' If `steps = FALSE` and `expr = TRUE`, a character string containing the
#' expression in LaTeX syntax, or an empty string if no expression is found
#' and `stop_on_nonid = FALSE`.
#'
#' If `steps = FALSE` and `expr = FALSE`, an object of class `probability`
#' that describes the expression, with the attributes `algorithm` (`"trso"`),
#' `query` and `sources`, or `NULL` if no expression is found and
#' `stop_on_nonid = FALSE`.
#'
#' If `steps = TRUE`, a list with the elements
#' * `P`: the expression as described above, as a character string if
#'   `expr = TRUE` and as a `probability` object otherwise.
#' * `steps`: the derivation steps as a tree of nested lists. Each node has
#'   an element `call`, which records the arguments of the recursive call of
#'   the algorithm, the `line` of the algorithm that was applied and a logical
#'   `id` telling whether the call succeeded, and an element `branch`, which
#'   is the list of the nodes of the recursive calls made at that line.
#' * `id`: `TRUE` if the effect was identified and `FALSE` otherwise.
#' @references
#' Bareinboim E., Pearl J. 2014 Transportability from Multiple Environments
#' with Limited Experiments: Completeness Results. *Proceedings of the 27th
#' Annual Conference on Neural Information Processing Systems*, 280--288.
#'
#' Tikka S., Karvanen J. 2019 Surrogate Outcomes and Transportability.
#' *International Journal of Approximate Reasoning*, **108**.
#' \doi{10.1016/j.ijar.2019.02.007}
#' @author Santtu Tikka
#' @seealso [aux_effect()], [generalize()], [causal_effect()],
#'   [get_expression()]
#' @examples
#' g <- "W -> X; W -> Z; X -> Z; Z -> Y; X <-> Z"
#'
#' # An experiment on X in which Z was measured
#' s <- list(
#'   list(Z = c("X"), W = c("Z"))
#' )
#'
#' surrogate_outcome(y = "Y", x = "X", S = s, G = g)
#' @export
surrogate_outcome <- function(y, x, S, G, expr = TRUE, steps = FALSE,
                              primes = FALSE, stop_on_nonid = TRUE) {
  check_variables(y, "y", empty = FALSE)
  check_variables(x, "x", null = TRUE)
  check_flags(
    expr = expr,
    steps = steps,
    primes = primes,
    stop_on_nonid = stop_on_nonid
  )
  input <- prepare_graph(G, "G")
  G <- input$graph
  check_no_selection(G, "G")
  v <- graph_nodes(G)
  check_present(y, "y", v)
  check_present(x, "x", v)
  check_disjoint(x, y, "x", "y")
  if (!is.list(S) || length(S) == 0L) {
    stop("Argument 'S' must be a nonempty list of experiments.", call. = FALSE)
  }
  for (i in seq_along(S)) {
    if (!is.list(S[[i]]) || !all(c("Z", "W") %in% names(S[[i]]))) {
      stop(
        "Each element of 'S' must be a list with the elements 'Z' and 'W'.",
        call. = FALSE
      )
    }
    for (el in c("Z", "W")) {
      arg <- paste0("S[[", i, "]]$", el)
      check_variables(S[[i]][[el]], arg, empty = FALSE)
      check_present(S[[i]][[el]], arg, v)
    }
    check_disjoint(
      S[[i]]$Z,
      S[[i]]$W,
      paste0("S[[", i, "]]$Z"),
      paste0("S[[", i, "]]$W")
    )
  }
  d <- length(S) + 1
  D <- vector(mode = "list", length = d)
  Z <- vector(mode = "list", length = d)
  D[[1]] <- G
  G_obs <- observed_graph(G)
  topo_obs <- topological_order(G)
  Z[[1]] <- character(0)
  for (i in seq_len(d - 1)) {
    Di <- G
    Zi <- S[[i]]$Z
    Wi <- S[[i]]$W
    target <- tr_target(Zi, Wi, G_obs, G, topo_obs)
    for (j in seq_along(target)) {
      tr_node <- paste0("S_{", i, ",", j, "}")
      Di <- add_selection_variable(Di, tr_node, target[j])
    }
    D[[i + 1]] <- Di
    Z[[i + 1]] <- Zi
  }
  topo <- lapply(D, topological_order)
  res <- trso(y, x, probability(var = v, domain = 1), c(), 1, D, Z, topo, list())
  tree <- res$tree
  if (steps) {
    tree <- export_steps(tree, formats = rep(list(input$format), d))
  }
  if (res$tree$call$id) {
    res_prob <- so_factorize(res$P, S, G, topo_obs)
    attr(res_prob, "algorithm") <- "trso"
    attr(res_prob, "query") <- list(y = y, x = x)
    attr(res_prob, "sources") <- d - 1
    if (expr) {
      res_prob <- get_expression(res_prob, primes)
    }
    if (steps) {
      return(list(P = res_prob, steps = tree, id = TRUE))
    }
    return(res_prob)
  }
  if (stop_on_nonid) {
    stop("Not surrogate outcome identifiable.", call. = FALSE)
  }
  res_prob <- probability()
  attr(res_prob, "algorithm") <- "trso"
  attr(res_prob, "query") <- list(y = y, x = x)
  attr(res_prob, "sources") <- d - 1
  if (steps) {
    return(list(P = res_prob, steps = tree, id = FALSE))
  }
  if (expr) {
    return("")
  }
  NULL
}

#' @rdname surrogate_outcome
#' @usage NULL
#' @export
surrogate.outcome <- surrogate_outcome
