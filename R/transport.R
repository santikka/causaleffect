#' Derive a transport formula for a causal effect between two domains
#'
#' @description
#' Derives a transport formula for the interventional distribution of `y`
#' under the intervention `do(x)` in a target domain, using observational
#' data from the target domain and experimental data from a source domain, as
#' described by the selection diagram `D` (Bareinboim and Pearl, 2013a). If
#' only the variables `z` can be intervened on in the source domain, a formula
#' for z-transportability is derived (Bareinboim and Pearl, 2013c). The
#' formula is derived with [generalize()].
#'
#' @details
#' A selection diagram is a causal diagram with additional selection
#' variables. A selection variable points to a variable whose causal mechanism
#' may differ between the source domain and the target domain. Selection
#' variables cannot have incoming edges. They are named by `selection` or,
#' in `igraph` graphs, marked by the vertex attribute `description = "S"`.
#' The causal diagram of the target domain is `D` without its selection
#' variables. The diagram can be given in the forms accepted by
#' [causal_effect()]: a character string in the syntax of the dosearch
#' package, a `caugi` ADMG, or an `igraph` graph in which bidirected edges are
#' pairs of reciprocal directed edges with the edge attribute
#' `description = "U"`.
#'
#' Only observational data are assumed to be available in the target domain.
#' In the source domain, the variables of `z` can be intervened on.
#'
#' In the resulting formula, terms of the target domain carry an asterisk
#' superscript, experimental distributions show the intervened variables as
#' a subscript, and terms of different source domains are distinguished by a
#' superscript index; see [get_expression()].
#'
#' @param y A character vector of the variables of interest, that is, the
#'   outcome variables of the interventional distribution. At least one
#'   variable is required.
#' @param x A character vector of the variables that are intervened on.
#'   `x` and `y` must be disjoint.
#' @param z A character vector of the variables that can be intervened on in
#'   the source domain. `NULL` (the default) means all variables except `y`
#'   and the selection variables, which corresponds to ordinary
#'   transportability.
#' @param D The selection diagram: a character string in the syntax of the
#'   dosearch package, a `caugi` ADMG, or an `igraph` graph in the syntax of
#'   the package.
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
#' `probability` (`expr = FALSE`) with the attributes `algorithm` (`"trz"`),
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
#' Bareinboim E., Pearl J. 2013a A General Algorithm for Deciding
#' Transportability of Experimental Results. *Journal of Causal Inference*,
#' **1**, 107--134.
#'
#' Bareinboim E., Pearl J. 2013c Causal Transportability with Limited
#' Experiments. *Proceedings of the 27th AAAI Conference on Artificial
#' Intelligence*, 95--101.
#' @author Santtu Tikka
#' @seealso [generalize()], [meta_transport()], [get_expression()],
#'   [parse_graphml()]
#' @examples
#' # A selection diagram in which the selection variable S points to V: the
#' # mechanism of V may differ between the domains
#' d <- "
#'   X -> Z; Z -> W; W -> V; V -> Y; S -> V
#'   X <-> Z; V <-> Y; X <-> Y
#' "
#' transport(y = "Y", x = "X", D = d, selection = "S")
#'
#' # The same diagram as an igraph graph, where the selection variable has
#' # the description "S" and the bidirected edges are pairs of edges with the
#' # description "U"
#' if (requireNamespace("igraph", quietly = TRUE)) {
#'   g <- igraph::graph_from_literal(
#'     X -+ Z, Z -+ W, W -+ V, V -+ Y, S -+ V,
#'     X -+ Z, Z -+ X, V -+ Y, Y -+ V, X -+ Y, Y -+ X,
#'     simplify = FALSE
#'   )
#'   g <- igraph::set_edge_attr(g, "description", index = 6:11, value = "U")
#'   g <- igraph::set_vertex_attr(g, "description", index = "S", value = "S")
#'   transport(y = "Y", x = "X", D = g)
#' }
#' @export
transport <- function(y, x, z = NULL, D, expr = TRUE, steps = FALSE,
                      primes = FALSE, stop_on_nonid = TRUE, selection = NULL) {
  check_variables(y, "y", empty = FALSE)
  check_variables(x, "x", null = TRUE)
  check_variables(z, "z", null = TRUE)
  check_flags(
    expr = expr,
    steps = steps,
    primes = primes,
    stop_on_nonid = stop_on_nonid
  )
  selection <- selection_names(selection)
  input <- prepare_graph(D, "D", selection)
  D <- input$graph
  v <- graph_nodes(D)
  check_present(selection, "selection", v, "the selection diagram 'D'")
  s <- selection_variables(D)
  check_selection_diagram(D, "D", setdiff(v, s))
  check_not_selection(y, "y", s)
  check_not_selection(x, "x", s)
  check_not_selection(z, "z", s)
  check_present(y, "y", v, "the selection diagram 'D'")
  check_present(x, "x", v, "the selection diagram 'D'")
  check_present(z, "z", v, "the selection diagram 'D'")
  check_disjoint(x, y, "x", "y")
  if (is.null(z)) {
    z <- setdiff(v, union(y, s))
  }
  D_causal <- causal_subgraph(D, setdiff(v, s))
  res <- generalize_internal(
    y = y,
    x = x,
    Z = list(character(0), z),
    D = list(D_causal, D),
    formats = list(input$format, input$format),
    expr = FALSE,
    steps = TRUE,
    primes = primes,
    stop_on_nonid = stop_on_nonid
  )
  res_prob <- res$P
  attr(res_prob, "algorithm") <- "trz"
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
