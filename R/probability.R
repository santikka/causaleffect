#' Create a probability object
#'
#' Constructor of the internal class `probability` used to represent the
#' expressions derived by the algorithms of the package. An object is a node
#' of one of four kinds:
#' * a term (none of `product`, `fraction` and `sum` set): the distribution of
#'   `var` given `cond` under the intervention `do` in `domain`;
#' * a product (`product = TRUE`) of the nodes in `children`;
#' * a quotient (`fraction = TRUE`) of the nodes `num` and `den`;
#' * a weighted sum (`sum = TRUE`) of the nodes in `children`, with weight
#'   index `weight`, used by the transportability algorithms.
#'
#' Every node is summed over the variables of `sumset`, so quotients can be
#' nested inside summations and products to any depth. Domain 0 means that no
#' domain is shown, 1 is the target domain and larger values are the source
#' domains of the transportability algorithms.
#'
#' A product whose `children` are named is a factorization: each child is the
#' factor of the variable that names it (its head), the factor sums to one
#' over its head and involves only variables that precede the head in the
#' topological order. The identification algorithms of [causal_effect()] pass
#' such factorizations, summed over `sumset`, as the distribution argument of
#' their recursive calls; see [tian_factor()]. The children of the expressions
#' that they return are not named.
#'
#' @noRd
probability <- function(
    var = character(),
    cond = character(),
    sumset = character(),
    do = character(),
    product = FALSE,
    children = list(),
    fraction = FALSE,
    den = list(),
    num = list(),
    domain = 0,
    sum = FALSE,
    weight = numeric(1)
) {
  p <- list(
    var = var,
    cond = cond,
    sumset = sumset,
    do = do,
    product = product,
    fraction = fraction,
    sum = sum,
    children = children,
    den = den,
    num = num,
    domain = domain,
    weight = weight
  )
  class(p) <- "probability"
  return(p)
}

#' Test whether a probability object is a factorization
#'
#' Returns `TRUE` if `P` is a product whose children are named by their
#' heads; see [probability()].
#'
#' @noRd
is_factorization <- function(P) {
  isTRUE(P$product) &&
    length(P$children) > 0 &&
    !is.null(names(P$children)) &&
    all(nzchar(names(P$children)))
}

#' Create a factorization
#'
#' Returns the product of the factors in the list `factors`, named by their
#' heads, summed over `sumset`. The factors are stored in the reverse
#' topological order `topo` of their heads, the order in which products are
#' written.
#'
#' @noRd
factorization <- function(factors, sumset, topo) {
  heads <- names(factors)
  factors <- factors[order(match(heads, topo), decreasing = TRUE)]
  probability(product = TRUE, children = factors, sumset = sumset %ts% topo)
}
