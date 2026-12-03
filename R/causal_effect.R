#' Identify a causal effect
#'
#' @description
#' Derives an expression for the interventional distribution of `y` under the
#' intervention `do(x)` or, when `z` is given, for the conditional
#' interventional distribution of `y` given `z` under `do(x)`, in terms of the
#' joint distribution of the observed variables of a semi-Markovian causal
#' model whose causal diagram is `G`. Joint effects are identified with the ID
#' algorithm of Shpitser and Pearl (2006a) and conditional effects with the
#' IDC algorithm of Shpitser and Pearl (2006b). Both algorithms are complete:
#' if an effect is not identified, it is not identifiable from the
#' observational distribution.
#'
#' `causal.effect()` is an alias of `causal_effect()`, kept for backward
#' compatibility.
#'
#' @details
#' The causal diagram `G` can be given in three forms (see the section Graphs
#' in [causaleffect-package]):
#' * a character string in the syntax of the dosearch package, with one edge
#'   on each line or separated by semicolons: `X -> Y` for a directed edge and
#'   `X <-> Y` or `X -- Y` for a bidirected edge, which stands for an
#'   unobserved confounder;
#' * a `caugi` DAG or ADMG, whose `<->` edges are bidirected. A directed edge
#'   and a bidirected edge can connect the same pair of vertices; construct
#'   these graphs with `simple = FALSE`;
#' * an `igraph` graph, in which each bidirected edge is represented by two
#'   reciprocal directed edges, both with the edge attribute
#'   `description = "U"`. Other edges are ordinary directed edges.
#'
#' All vertices are treated as observed variables. To use a DAG with explicit
#' latent vertices, first project them out, for example with
#' `caugi::latent_project()`. Graphs with undirected or partially oriented
#' edges are not supported.
#'
#' The vertices of a character string are ordered by their first appearance,
#' and a line with a single name adds a vertex without edges or fixes its
#' position. The order of the vertices breaks the ties of the topological
#' order. The topological order is selected by `order_strategy`. The graph
#' computations use caugi if it is installed and base R otherwise, unless the
#' option `causaleffect.backend` selects a backend; see the section Graph
#' computations in [causaleffect-package]. Graphs returned in `steps` have the
#' form of `G`. Input graphs are not modified.
#'
#' @section Algorithms:
#' If `z` is empty, the effect is identified with the ID algorithm, or with
#' the pruning algorithm of Tikka and Karvanen (2018) when `prune = TRUE`. The
#' pruning algorithm removes vertices that are not needed for identification,
#' which can give simpler expressions. If `z` is given, the IDC algorithm first
#' uses the second rule of do-calculus to move the variables of `z` into the
#' intervention whenever possible, and then identifies the joint distribution
#' of `y` and the remaining variables of `z`. The conditional distribution is
#' returned as a fraction whose denominator is the numerator summed over `y`.
#'
#' If the effect is not identifiable, the ID algorithm finds a hedge at its
#' line 5 (line 8 of the pruning algorithm). With `steps = TRUE` and
#' `stop_on_nonid = FALSE`, the call at that line in the derivation steps
#' records the two c-forests that form the hedge: the vertices of its graph
#' `G` and the c-component `s`.
#'
#' @section Expressions:
#' Lines 6 and 7 of the ID algorithm write the joint distribution of a
#' c-component as a product of factors, one for each of its vertices
#' \eqn{V_i} in the topological order. When the distribution at hand is the
#' observational one, the factor is the term \eqn{P(v_i \mid C_i)}, where
#' \eqn{C_i} consists of the other vertices of the c-component of
#' \eqn{V_i} among the vertices up to \eqn{V_i} and of the parents of the
#' vertices of that c-component. By Lemma 1 of Tian and Pearl (2003), this
#' set can replace all the preceding vertices, and it is minimal under
#' faithfulness. Line 3 adds the vertices that reach `y` only through `x` to
#' the interventions, where they are not summed out, and the minimal sets
#' keep them out of the terms that do not depend on them. Such a vertex can
#' still appear in the expression when the effect does not depend on its
#' value by a Verma constraint, as the vertex `W2` of the napkin graph; the
#' expression then holds for every value of it.
#'
#' The output has a single outer summation, written at line 4 or at the line
#' that ends the recursion, and every other summation is created along the
#' tail of the recursion, in which line 7 rebuilds a distribution as a
#' product of factors and line 2 then sums out the vertices that are not
#' ancestors of `y` (Lodato, Hiranandani and Iyer, 2026b). A call of line 6 or
#' 7 that follows such a summation is a round. Its factors are formed from
#' the factors of the previous line 7 by Lemma 4 of Tian and Pearl (2003) and
#' are ratios of two truncations of the same product, the summations that
#' are trivial being carried out. A factor is a quotient with a summation in
#' its denominator only if the round is entangled, that is, if a summed
#' vertex precedes the last but one vertex of the round in the topological
#' order. Otherwise the factors of the previous call are kept, and the
#' summation is merged into the factor of the last vertex. Whether an order
#' that avoids the entanglement of a round exists is decided by a test of
#' ancestry in `G`, which `order_strategy = "simplify"` applies to every round.
#' The pruning algorithm forms its factors in the same way.
#'
#' In every expression, each variable of `y` is the head of one more term
#' than the number of summations over it, counting terms in a denominator
#' negatively, and every other variable is the head of as many terms as
#' there are summations over it.
#'
#' @section Simplification:
#' With `simplify = TRUE`, the summations of the identified expression are
#' removed with the summation simplifier of Lodato, Hiranandani and Iyer
#' (2026a, Algorithms 1--5). It removes a summation by assembling the terms
#' that contain the summed variable into a joint distribution, using a fixed
#' number of separation tests for each summation, and the conditioning sets
#' of all terms are made minimal. Setting
#' `options(causaleffect.simplify = "tk")` selects instead the procedure of
#' Tikka and Karvanen (2017a), the default of earlier versions, which
#' combines terms with d-separation by searching over subsets of variables
#' and can be slow for large graphs. The option
#' `causaleffect.simplify = "sums"` selects the default.
#'
#' Before the summations are simplified, every quotient whose denominator is a
#' summed product of terms of its numerator is simplified as in Theorem 4.1 of
#' Lodato, Hiranandani and Iyer (2026b). The summations of the denominator are
#' removed one at a time with the summation simplifier, the chain-rule term of
#' each removed variable is set aside, and in the numerator the terms set
#' aside replace those of the denominator. A quotient whose denominator loses
#' all its summations becomes a summation over a product of terms.
#'
#' @param y A character vector of the variables of interest, that is, the
#'   outcome variables of the interventional distribution. At least one
#'   variable is required.
#' @param x A character vector of the variables that are intervened on.
#'   `x` and `y` must be disjoint.
#' @param z A character vector of the conditioning variables, or `NULL` (the
#'   default) for a joint interventional distribution. `z` must be disjoint
#'   from `x` and `y`.
#' @param G The causal diagram: a character string in the syntax of the
#'   dosearch package, a `caugi` DAG or ADMG, or an `igraph` graph in the
#'   syntax of the package; see Details. Vertices must have unique, nonempty
#'   names. Directed edges must be acyclic.
#' @param expr A logical value. If `TRUE` (the default), the result is
#'   returned as a character string in LaTeX syntax. Otherwise, an object of
#'   class `probability` is returned, which can be converted into a string
#'   with [get_expression()].
#' @param simplify A logical value. If `TRUE`, the resulting expression is
#'   simplified; see the Simplification section. The default is `FALSE`.
#' @param steps A logical value. If `TRUE`, a list is returned that also
#'   contains the derivation steps of the algorithm; see the Value section.
#' @param primes A logical value. If `TRUE`, prime symbols are appended to
#'   summation variables to distinguish them from other instantiations of
#'   the same variables. Only used when `expr = TRUE`.
#' @param prune A logical value. If `TRUE`, the pruning algorithm of Tikka
#'   and Karvanen (2018) is used instead of the ID algorithm, also for the
#'   joint distribution identified by the IDC algorithm.
#' @param stop_on_nonid A logical value. If `TRUE` (the default), an error
#'   is signalled when the effect is found not to be identifiable. Otherwise the
#'   algorithm runs to completion and the result tells that the effect is
#'   not identifiable; see the Value section.
#' @param order_strategy A character string that selects the topological
#'   order of the vertices, which determines the conditioning sets and the
#'   form of the expression; see the Expressions section. `"simplify"` (the
#'   default) starts from the order of `"igraph"` and changes it, when
#'   possible, so that no round of the algorithm is entangled. `"igraph"`
#'   uses the order of earlier versions of the package, that of
#'   `igraph::topo_sort()`, which is computed without igraph when it is not
#'   installed. `"user"` uses the order given by `order`.
#' @param order A character vector that contains every vertex of `G` once, in
#'   a topological order of the directed edges. Used only when
#'   `order_strategy = "user"`.
#' @returns
#' If `steps = FALSE` and `expr = TRUE`, a character string containing the
#' expression of the interventional distribution in LaTeX syntax. If the
#' effect is not identifiable and `stop_on_nonid = FALSE`, the string is empty.
#'
#' If `steps = FALSE` and `expr = FALSE`, an object of class `probability`
#' that describes the expression, with the attributes `algorithm` (`"id"`,
#' `"pid"` or `"idc"`) and `query` (a list with the elements `y`, `x` and
#' `z`). If the effect is not identifiable and `stop_on_nonid = FALSE`, the
#' value is `NULL`.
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
#'
#' If the effect is not identifiable, `P` is an empty `probability` object.
#' Graphs in `steps` have the form of `G`: character strings, `caugi` ADMGs
#' or `igraph` graphs in the syntax of the package.
#' @references
#' Lodato I., Hiranandani S., Iyer A. V. 2026a A Fast and Sound Algorithm to
#' Simplify Summations in Interventional Queries Expressions.
#' arXiv:2611.18416.
#'
#' Lodato I., Hiranandani S., Iyer A. V. 2026b On the Trajectories of the ID
#' Algorithm. arXiv:2611.25877.
#'
#' Shpitser I., Pearl J. 2006a Identification of Joint Interventional
#' Distributions in Recursive semi-Markovian Causal Models. *Proceedings of the
#' 21st National Conference on Artificial Intelligence*, **2**, 1219--1226.
#'
#' Shpitser I., Pearl J. 2006b Identification of Conditional Interventional
#' Distributions. *Proceedings of the 22nd Conference on Uncertainty in
#' Artificial Intelligence*, 437--444.
#'
#' Tian J., Pearl J. 2003 On the Identification of Causal Effects. Technical
#' Report R-290-L, Cognitive Systems Laboratory, University of California,
#' Los Angeles.
#'
#' Tikka S., Karvanen J. 2017a Simplifying Probabilistic Expressions in Causal
#' Inference. *Journal of Machine Learning Research*, **18(36)**, 1--30.
#'
#' Tikka S., Karvanen J. 2017b Identifying Causal Effects with the R Package
#' causaleffect. *Journal of Statistical Software*, **76(12)**, 1--30.
#'
#' Tikka S., Karvanen J. 2018 Enhancing Identification of Causal Effects by
#' Pruning. *Journal of Machine Learning Research*, **18(194)**, 1--23.
#' @author Santtu Tikka
#' @seealso [get_expression()] for converting the result into a string,
#'   [parse_graphml()] for reading graphs from files, [generalize()],
#'   [transport()] and [recover()] for related identification problems.
#' @examples
#' # Graphs as character strings: a directed edge is written x -> y, and a
#' # bidirected edge between x and z, an unobserved confounder, x <-> z
#' causal_effect("y", "x", G = "x -> y; z -> x; z -> y; x <-> z")
#'
#' # The front-door graph
#' frontdoor <- "x -> m; m -> y; x <-> y"
#' causal_effect("y", "x", G = frontdoor)
#'
#' # Pruning example
#' p <- "
#'   x -> z_4; z_4 -> y; z_1 -> x; z_2 -> z_1; z_3 -> z_2; z_3 -> x
#'   z_5 -> z_1; z_5 -> z_4; x <-> z_2; z_2 <-> z_3; z_2 <-> y
#'   z_4 <-> y; z_4 <-> z_5
#' "
#' causal_effect("y", "x", G = p, primes = TRUE, prune = TRUE)
#'
#' # Simplification example
#' s <- "x -> y; w -> x; w -> z; z -> y"
#' causal_effect("y", "x", G = s, simplify = FALSE)
#' causal_effect("y", "x", G = s, simplify = TRUE)
#'
#' # A conditional causal effect
#' causal_effect("y", "x", z = "w", G = s)
#'
#' # Order strategies: in the order a < x < c < b < y, the summation over x
#' # precedes c and the expression contains a quotient, which the default
#' # strategy avoids by placing c before x
#' e <- "a -> c; c -> y; a -> x; x -> b; b -> y; a <-> y; x <-> c; x <-> y"
#' causal_effect(
#'   "y", c("a", "x", "c"), G = e,
#'   order_strategy = "user", order = c("a", "x", "c", "b", "y")
#' )
#' causal_effect("y", c("a", "x", "c"), G = e)
#'
#' # A non-identifiable effect: the bow arc graph
#' b <- "x -> y; x <-> y"
#' causal_effect("y", "x", G = b, stop_on_nonid = FALSE)
#' res <- causal_effect("y", "x", G = b, steps = TRUE, stop_on_nonid = FALSE)
#' res$id
#' res$steps$call$line
#'
#' # The same front-door graph as an igraph graph, where the bidirected edge
#' # is a pair of edges with the description "U"
#' if (requireNamespace("igraph", quietly = TRUE)) {
#'   g <- igraph::graph_from_literal(
#'     x -+ m, m -+ y, x -+ y, y -+ x,
#'     simplify = FALSE
#'   )
#'   g <- igraph::set_edge_attr(g, "description", index = 3:4, value = "U")
#'   causal_effect("y", "x", G = g)
#' }
#'
#' # The same graph as a caugi ADMG
#' if (requireNamespace("caugi", quietly = TRUE)) {
#'   cg <- caugi::caugi(
#'     from = c("x", "m", "x"),
#'     edge = c("-->", "-->", "<->"),
#'     to = c("m", "y", "y"),
#'     class = "ADMG",
#'     simple = FALSE
#'   )
#'   causal_effect("y", "x", G = cg)
#' }
#' @export
causal_effect <- function(
  y,
  x,
  z = NULL,
  G,
  expr = TRUE,
  simplify = FALSE,
  steps = FALSE,
  primes = FALSE,
  prune = FALSE,
  stop_on_nonid = TRUE,
  order_strategy = c("simplify", "igraph", "user"),
  order = NULL
) {
  check_variables(y, "y", empty = FALSE)
  check_variables(x, "x", null = TRUE)
  # An empty string is accepted for no conditioning variables.
  if (!identical(z, "")) {
    check_variables(z, "z", null = TRUE)
  }
  check_flags(
    expr = expr,
    simplify = simplify,
    steps = steps,
    primes = primes,
    prune = prune,
    stop_on_nonid = stop_on_nonid
  )
  input <- prepare_causal_graph(G)
  G <- input$graph
  topo <- input$topo
  G_obs <- observed_graph(G)
  check_present(y, "y", topo)
  check_present(x, "x", topo)
  if (!identical(z, "")) {
    check_present(z, "z", topo)
  }
  check_disjoint(x, y, "x", "y")
  check_disjoint(y, z, "y", "z")
  check_disjoint(x, z, "x", "z")
  order_strategy <- match.arg(order_strategy)
  if (!is.null(order) && order_strategy != "user") {
    stop(
      "Argument 'order' is only used with order_strategy = \"user\".",
      call. = FALSE
    )
  }
  if (order_strategy == "user") {
    if (is.null(order)) {
      stop(
        "Argument 'order' must be given when order_strategy = \"user\".",
        call. = FALSE
      )
    }
    check_order(order, G, topo)
    topo <- order
  }
  conditional <- !(is.null(z) || identical(z, "") || identical(z, character(0)))
  run <- function(topo) {
    if (conditional) {
      return(idc(y, x, z, probability(), G, G_obs, topo, topo, list(), prune))
    }
    if (prune) {
      return(pid(y, x, probability(), G, G_obs, topo, topo, list()))
    }
    id(y, x, probability(), G, G_obs, topo, topo, list())
  }
  res <- run(topo)
  if (order_strategy == "simplify" && res$tree$call$id) {
    tian_lines <- if (prune) c(9, 10) else c(6, 7)
    rounds <- tree_rounds(res$tree, tian_lines)
    if (length(rounds) > 0) {
      topo_new <- simplify_order(G, topo, rounds)
      if (!identical(topo_new, topo)) {
        topo <- topo_new
        res <- run(topo)
      }
    }
  }
  algo <- if (conditional) "idc" else if (prune) "pid" else "id"
  res_prob <- res$P
  if (conditional) {
    res_den <- res$P
    res_den$sumset <- union(res_den$sumset, y)
    res_prob <- probability(fraction = TRUE, num = res$P, den = res_den)
  }
  res_tree <- res$tree
  if (steps) {
    res_tree <- export_steps(res_tree, input$format)
  }
  if (res$tree$call$id) {
    if (simplify) {
      res_prob <- replay_ratios(res_prob, topo, G)
      res_prob <- deconstruct(res_prob, probability(), topo)
      # The summation simplifier of Lodato, Hiranandani and Iyer needs minimal
      # terms; see simplify_sums().
      if (identical(simplifier_method(), "sums")) {
        res_prob <- minimize_terms(res_prob, topo, G)
      }
      res_prob <- parse_expression(res_prob, topo, G, G, G_obs)
    }
    attr(res_prob, "algorithm") <- algo
    attr(res_prob, "query") <- list(y = y, x = x, z = z)
    if (expr) {
      res_prob <- get_expression(res_prob, primes)
    }
    if (steps) {
      return(list(P = res_prob, steps = res_tree, id = TRUE))
    }
    return(res_prob)
  } else {
    if (stop_on_nonid) {
      stop("Not identifiable.", call. = FALSE)
    }
    res_prob <- probability()
    attr(res_prob, "algorithm") <- algo
    attr(res_prob, "query") <- list(y = y, x = x, z = z)
    if (steps) {
      return(list(P = res_prob, steps = res_tree, id = FALSE))
    }
    if (expr) {
      return("")
    }
    return(NULL)
  }
}

#' @rdname causal_effect
#' @usage NULL
#' @export
causal.effect <- causal_effect
