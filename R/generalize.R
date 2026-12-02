#' Derive a transport formula from multiple domains with limited experiments
#'
#' @description
#' Derives a transport formula for the interventional distribution of `y`
#' under the intervention `do(x)` in a target domain by combining
#' observational and experimental data from the target domain and from one or
#' more source domains, with the algorithm of Bareinboim and Pearl (2014).
#' The algorithm is complete for mz-transportability: if no formula is found,
#' the effect cannot be computed from the available data.
#'
#' @details
#' The domains are described by the list `D`. Its first element is the causal
#' diagram of the target domain, which must not contain selection variables,
#' and the other elements are the selection diagrams of the source domains.
#' A selection diagram is a causal diagram with additional selection
#' variables. A selection variable points to a variable whose causal
#' mechanism may differ between the source domain and the target domain.
#' Selection variables cannot have incoming edges. They are named by
#' `selection`, which applies to the selection diagrams `D[[2]]`, `D[[3]]`,
#' ..., or, in `igraph` graphs, marked by the vertex attribute
#' `description = "S"`. The diagrams can be given in the forms accepted by
#' [causal_effect()]: character strings in the syntax of the dosearch
#' package, `caugi` ADMGs, or `igraph` graphs in which bidirected edges are
#' pairs of reciprocal directed edges with the edge attribute
#' `description = "U"`.
#'
#' The list `Z` has the same length as `D` and gives, for each domain, the
#' variables that can be intervened on, that is, the experiments that are
#' available in that domain. An empty character vector means that only
#' observational data are available in the domain.
#'
#' In the resulting formula, terms of the target domain carry an asterisk
#' superscript, experimental distributions show the intervened variables as
#' a subscript, and terms of different source domains are distinguished by a
#' superscript index; see [get_expression()].
#' When several source domains can provide the same term, the formula is a
#' weighted sum over the alternatives.
#'
#' The factors of a c-component condition on the minimal sets of Lemma 1 of
#' Tian and Pearl (2003), as in [causal_effect()]. An experimental term is
#' then reduced by rules 1 and 3 of do-calculus to the conditioning variables
#' and the interventions that it depends on, since every subset of the
#' experiments of a domain is available (Bareinboim and Pearl, 2014). A
#' variable that is not part of the query can still appear in the formula
#' when the effect does not depend on its value by a Verma constraint, as in
#' the napkin graph; the formula then holds for every value of it.
#'
#' @param y A character vector of the variables of interest, that is, the
#'   outcome variables of the interventional distribution. At least one
#'   variable is required.
#' @param x A character vector of the variables that are intervened on.
#'   `x` and `y` must be disjoint.
#' @param Z A list of character vectors with the same length as `D`. The
#'   element `Z[[i]]` gives the variables that can be intervened on in the
#'   domain described by `D[[i]]`. Selection variables cannot be intervened
#'   on.
#' @param D A list of graphs (character strings, `caugi` ADMGs or `igraph`
#'   graphs). The first element is the causal diagram of the target domain
#'   and the other elements are the selection diagrams of the source domains,
#'   each obtained by adding selection variables to the causal diagram of the
#'   target domain.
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
#' If `steps = FALSE` and `expr = TRUE`, a character string containing the
#' transport formula in LaTeX syntax, or an empty string if the effect is not
#' transportable and `stop_on_nonid = FALSE`.
#'
#' If `steps = FALSE` and `expr = FALSE`, an object of class `probability`
#' that describes the formula, with the attributes `algorithm` (`"trmz"`),
#' `query` (a list with the elements `y` and `x`) and `sources` (the number of
#' source domains), or `NULL` if the effect is not transportable and
#' `stop_on_nonid = FALSE`.
#'
#' If `steps = TRUE`, a list with the elements
#' * `P`: the transport formula as described above, as a character string if
#'   `expr = TRUE` and as a `probability` object otherwise.
#' * `steps`: the derivation steps as a tree of nested lists. Each node has
#'   an element `call`, which records the arguments of the recursive call of
#'   the algorithm, the `line` of the algorithm that was applied and a logical
#'   `id` telling whether the call succeeded, and an element `branch`, which
#'   is the list of the nodes of the recursive calls made at that line.
#' * `id`: `TRUE` if the effect is transportable and `FALSE` otherwise.
#'
#' If the effect is not transportable, `P` is an empty `probability` object.
#' @references
#' Bareinboim E., Pearl J. 2014 Transportability from Multiple Environments
#' with Limited Experiments: Completeness Results. *Proceedings of the 27th
#' Annual Conference on Neural Information Processing Systems*, 280--288.
#'
#' Tian J., Pearl J. 2003 On the Identification of Causal Effects. Technical
#' Report R-290-L, Cognitive Systems Laboratory, University of California,
#' Los Angeles.
#' @author Santtu Tikka
#' @seealso [transport()] and [meta_transport()] for special cases,
#'   [causal_effect()], [get_expression()], [parse_graphml()]
#' @examples
#' # The causal diagram of the target domain
#' d1 <- "
#'   Z_1 -> X; Z_2 -> X; X -> Z_3; Z_3 -> W; Z_3 -> U; U -> Y; W -> U
#'   Z_1 -> Z_3; Z_1 <-> Z_2; Z_1 <-> X; Z_2 <-> Z_3; Z_2 <-> U; W <-> Y
#' "
#'
#' # Selection diagrams of two source domains, a and b, where the selection
#' # variables S_1, S_2 and S_3 point to the variables whose mechanisms
#' # differ from the target domain
#' d1a <- paste(d1, "S_1 -> Z_2; S_2 -> Z_3; S_3 -> W", sep = ";")
#' d1b <- paste(d1, "S_1 -> Z_1; S_2 -> W; S_3 -> U", sep = ";")
#'
#' # The variable Z_1 can be intervened on in the target domain and in the
#' # second source domain, and Z_2 in the first source domain
#' z <- list(c("Z_1"), c("Z_2"), c("Z_1"))
#'
#' generalize(
#'   y = "Y", x = "X", Z = z, D = list(d1, d1a, d1b),
#'   selection = c("S_1", "S_2", "S_3")
#' )
#' @export
generalize <- function(y, x, Z, D, expr = TRUE, steps = FALSE, primes = FALSE,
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
  inputs <- prepare_graph_list(D, "D", selection, marked = seq_along(D)[-1])
  if (!is.list(Z) || length(Z) != length(D)) {
    stop(
      "Argument 'Z' must be a list with one set of variables for each ",
      "element of 'D'.",
      call. = FALSE
    )
  }
  D <- inputs$graphs
  check_no_selection(D[[1]], "D[[1]]")
  v <- graph_nodes(D[[1]])
  check_present(
    selection,
    "selection",
    unique(unlist(lapply(D[-1], graph_nodes))),
    "the selection diagrams"
  )
  for (i in seq_along(D)) {
    arg <- paste0("Z[[", i, "]]")
    check_variables(Z[[i]], arg, null = TRUE)
    if (i > 1) {
      check_selection_diagram(D[[i]], paste0("D[[", i, "]]"), v)
      check_not_selection(Z[[i]], arg, selection_variables(D[[i]]))
    }
    check_present(Z[[i]], arg, v, "the causal diagram 'D[[1]]'")
  }
  check_present(y, "y", v, "the causal diagram 'D[[1]]'")
  check_present(x, "x", v, "the causal diagram 'D[[1]]'")
  check_disjoint(x, y, "x", "y")
  generalize_internal(
    y, x, Z, D, inputs$formats, expr, steps, primes, stop_on_nonid
  )
}

#' Transport formula from internal graphs
#'
#' Runs the TRmz algorithm ([trmz()]) on the list `D` of internal graphs,
#' whose first element is the causal diagram of the target domain, with the
#' experiments `Z`, and returns the result as [generalize()] does. `formats`
#' gives the format of each graph of `D` for the graphs of the derivation
#' steps (see [export_steps()]). Called by [generalize()], [transport()],
#' [meta_transport()] and [aux_effect()] after they have checked their
#' arguments.
#'
#' @noRd
generalize_internal <- function(y, x, Z, D, formats, expr = TRUE,
                                steps = FALSE, primes = FALSE,
                                stop_on_nonid = TRUE) {
  d <- length(D)
  topo <- lapply(D, topological_order)
  res <- trmz(y, x, probability(domain = 1), c(), 1, 1, D, Z, topo, list())
  tree <- res$tree
  if (steps) {
    tree <- export_steps(tree, formats = formats)
  }
  if (res$tree$call$id) {
    res_prob <- minimize_experiments(res$P, D[[1]], topo[[1]])
    attr(res_prob, "algorithm") <- "trmz"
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
    stop("Not transportable.", call. = FALSE)
  }
  res_prob <- probability()
  attr(res_prob, "algorithm") <- "trmz"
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
