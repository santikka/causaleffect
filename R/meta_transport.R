#' Derive a transport formula from multiple source domains
#'
#' @description
#' Derives a transport formula for the interventional distribution of `y`
#' under the intervention `do(x)` in a target domain by combining
#' experimental data from multiple source domains, each described by a
#' selection diagram in `D` (meta-transportability; Bareinboim and Pearl,
#' 2013b). The formula is derived with [generalize()].
#'
#' `meta.transport()` is an alias of `meta_transport()`, kept for backward
#' compatibility.
#'
#' @details
#' Each element of `D` is the selection diagram of one source domain with
#' respect to the target domain.
#' A selection diagram is a causal diagram with additional selection
#' variables. A selection variable points to a variable whose causal
#' mechanism may differ between the source domain and the target domain.
#' Selection variables cannot have incoming edges. They are named by
#' `selection` or, in `igraph` graphs, marked by the vertex attribute
#' `description = "S"`. The causal diagram of the target domain is `D[[1]]`
#' without its selection variables. The diagrams can be given in the forms
#' accepted by [causal_effect()]: character strings in the syntax of the
#' dosearch package, `caugi` ADMGs, or `igraph` graphs in which bidirected
#' edges are pairs of reciprocal directed edges with the edge attribute
#' `description = "U"`.
#'
#' Only observational data are assumed to be available in the target domain.
#' In each source domain, all variables except `y` and the selection
#' variables can be intervened on.
#'
#' In the resulting formula, terms of the target domain carry an asterisk
#' superscript, experimental distributions show the intervened variables as
#' a subscript, and terms of different source domains are distinguished by a
#' superscript index; see [get_expression()].
#' When several source domains can provide the same term, the formula is a
#' weighted sum over the alternatives.
#'
#' @param y A character vector of the variables of interest, that is, the
#'   outcome variables of the interventional distribution. At least one
#'   variable is required.
#' @param x A character vector of the variables that are intervened on.
#'   `x` and `y` must be disjoint.
#' @param D A list of graphs (character strings, `caugi` ADMGs or `igraph`
#'   graphs) describing the selection diagrams of the source domains, each
#'   obtained by adding selection variables to the same causal diagram.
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
#'   is signalled when the effect is found not to be transportable. Otherwise the
#'   algorithm runs to completion and the result tells that the effect is
#'   not transportable; see the Value section.
#' @param selection A character vector of the names of the selection
#'   variables, or a single string that lists them separated by commas, as in
#'   the dosearch package. Needed when the diagrams are character strings or
#'   `caugi` graphs. In `igraph` graphs, the vertices with the vertex attribute
#'   `description = "S"` are selection variables in addition to these.
#' @returns
#' If the effect is transportable, the transport formula as a character
#' string in LaTeX syntax (`expr = TRUE`) or as an object of class
#' `probability` (`expr = FALSE`) with the attributes `algorithm` (`"usid"`),
#' `query` and `sources`. If `steps = TRUE`, the value is instead a list with
#' the elements
#' * `P`: the transport formula as described above, as a character string if
#'   `expr = TRUE` and as a `probability` object otherwise.
#' * `steps`: the derivation steps as a tree of nested lists. Each node has
#'   an element `call`, which records the arguments of the recursive call of
#'   the algorithm, the `line` of the algorithm that was applied and a logical
#'   `id` telling whether the call succeeded, and an element `branch`, which
#'   is the list of the nodes of the recursive calls made at that line.
#' * `id`: `TRUE` if the effect is transportable and `FALSE` otherwise.
#'
#' If the effect is not transportable and `stop_on_nonid = FALSE`, the value
#' is the list above with an empty `probability` object as `P` and
#' `id = FALSE` when `steps = TRUE`, an empty string when `expr = TRUE`, and
#' `NULL` otherwise, as in [causal_effect()].
#' @references
#' Bareinboim E., Pearl J. 2013b Meta-Transportability of Causal Effects: A
#' Formal Approach. *Proceedings of the 16th International Conference on
#' Artificial Intelligence and Statistics*, 135--143.
#' @author Santtu Tikka
#' @seealso [generalize()], [transport()], [get_expression()],
#'   [parse_graphml()]
#' @examples
#' # The causal diagram shared by the domains
#' g <- "
#'   X -> Z; W_1 -> W_2; W_2 -> Z; W_3 -> Z; X -> W_3; W_2 -> X; Z -> Y
#'   X <-> W_3; X <-> W_2; X <-> W_1; W_1 <-> Z
#' "
#'
#' # Selection diagrams of two source domains
#' d1 <- paste(g, "S_1 -> X; S_2 -> W_2; S_3 -> W_3; S_4 -> Y", sep = ";")
#' d2 <- paste(g, "S_1 -> X; S_2 -> W_2; S_3 -> W_1; S_4 -> Y; S_5 -> Z", sep = ";")
#'
#' meta_transport(
#'   y = "Y", x = "X", D = list(d1, d2),
#'   selection = "S_1, S_2, S_3, S_4, S_5"
#' )
#' @export
meta_transport <- function(y, x, D, expr = TRUE, steps = FALSE,
                           primes = FALSE, stop_on_nonid = TRUE,
                           selection = NULL) {
  check_variables(y, "y", empty = FALSE)
  check_variables(x, "x", null = TRUE)
  check_flags(
    expr = expr,
    steps = steps,
    primes = primes,
    stop_on_nonid = stop_on_nonid
  )
  selection <- selection_names(selection)
  inputs <- prepare_graph_list(D, "D", selection)
  D <- inputs$graphs
  v <- graph_nodes(D[[1]])
  s <- selection_variables(D[[1]])
  check_present(
    selection,
    "selection",
    unique(unlist(lapply(D, graph_nodes))),
    "the selection diagrams 'D'"
  )
  for (i in seq_along(D)) {
    check_selection_diagram(D[[i]], paste0("D[[", i, "]]"), setdiff(v, s))
  }
  check_not_selection(y, "y", s)
  check_not_selection(x, "x", s)
  check_present(y, "y", v, "the selection diagrams 'D'")
  check_present(x, "x", v, "the selection diagrams 'D'")
  check_disjoint(x, y, "x", "y")
  interventions <- setdiff(v, union(y, s))
  D_causal <- causal_subgraph(D[[1]], setdiff(v, s))
  res <- generalize_internal(
    y = y,
    x = x,
    Z = c(list(character(0)), rep(list(interventions), length(D))),
    D = c(list(D_causal), D),
    formats = c(inputs$formats[1], inputs$formats),
    expr = FALSE,
    steps = TRUE,
    primes = primes,
    stop_on_nonid = stop_on_nonid
  )
  res_prob <- res$P
  attr(res_prob, "algorithm") <- "usid"
  if (res$id) {
    if (expr) {
      res_prob <- get_expression(res_prob, primes)
    }
    if (steps) {
      return(list(P = res_prob, steps = res$steps, id = TRUE))
    }
    return(res_prob)
  }
  if (steps) {
    return(list(P = res_prob, steps = res$steps, id = FALSE))
  }
  if (expr) {
    return("")
  }
  NULL
}

#' @rdname meta_transport
#' @usage NULL
#' @export
meta.transport <- meta_transport
