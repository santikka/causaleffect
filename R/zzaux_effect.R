#' Identify a causal effect using surrogate experiments
#'
#' @description
#' Derives an expression for the interventional distribution of `y` under the
#' intervention `do(x)` from the observational distribution together with
#' experimental distributions obtained by intervening on the variables of `z`
#' (z-identifiability; Bareinboim and Pearl, 2012). The expression is derived
#' with [generalize()] using a single domain.
#'
#' `aux.effect()` is an alias of `aux_effect()`, kept for backward
#' compatibility.
#'
#' @details
#' The causal diagram `G` can be given in the forms accepted by
#' [causal_effect()]. In the resulting expression, experimental distributions
#' show the intervened variables as a subscript; see [get_expression()].
#'
#' @param y A character vector of the variables of interest, that is, the
#'   outcome variables of the interventional distribution. At least one
#'   variable is required.
#' @param x A character vector of the variables that are intervened on.
#'   `x` and `y` must be disjoint.
#' @param z A character vector of the variables that can be intervened on,
#'   that is, the available surrogate experiments.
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
#' If the effect is identifiable, the expression as a character string in
#' LaTeX syntax (`expr = TRUE`) or as an object of class `probability`
#' (`expr = FALSE`) with the attributes `algorithm` (`"zid"`), `query` and
#' `sources`. If `steps = TRUE`, the value is instead a list with the elements
#' * `P`: the expression as described above, as a character string if
#'   `expr = TRUE` and as a `probability` object otherwise.
#' * `steps`: the derivation steps as a tree of nested lists. Each node has
#'   an element `call`, which records the arguments of the recursive call of
#'   the algorithm, the `line` of the algorithm that was applied and a logical
#'   `id` telling whether the call succeeded, and an element `branch`, which
#'   is the list of the nodes of the recursive calls made at that line.
#' * `id`: `TRUE` if the effect is identifiable and `FALSE` otherwise.
#'
#' If the effect is not identifiable, an error with the message
#' `"Not identifiable."` is signalled when `stop_on_nonid = TRUE`. Otherwise,
#' the value is the list above with an empty `probability` object as `P` and
#' `id = FALSE` when `steps = TRUE`, an empty string when `expr = TRUE`, and
#' `NULL` otherwise, as in [causal_effect()].
#' @references
#' Bareinboim E., Pearl J. 2012 Causal Inference by Surrogate Experiments:
#' z-identifiability. *Proceedings of the 28th Conference on Uncertainty in
#' Artificial Intelligence*, 113--120.
#' @author Santtu Tikka
#' @seealso [causal_effect()], [generalize()], [surrogate_outcome()],
#'   [get_expression()]
#' @examples
#' g <- "W -> Z; Z -> X; X -> Y; W -> Y; W <-> Y; Z <-> Y; Z <-> X"
#' aux_effect(y = "Y", x = "X", z = "Z", G = g)
#' @export
aux_effect <- function(y, x, z, G, expr = TRUE, steps = FALSE, primes = FALSE,
                       stop_on_nonid = TRUE) {
  check_variables(y, "y", empty = FALSE)
  check_variables(x, "x", null = TRUE)
  check_variables(z, "z", null = TRUE)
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
  check_present(z, "z", v)
  check_disjoint(x, y, "x", "y")
  res <- generalize_internal(
    y = y,
    x = x,
    Z = list(z),
    D = list(G),
    formats = list(input$format),
    expr = FALSE,
    steps = TRUE,
    primes = primes,
    stop_on_nonid = FALSE
  )
  if (!res$id && stop_on_nonid) {
    stop("Not identifiable.", call. = FALSE)
  }
  res_prob <- res$P
  attr(res_prob, "algorithm") <- "zid"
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

#' @rdname aux_effect
#' @usage NULL
#' @export
aux.effect <- aux_effect
