#' Factorize a joint term by the chain rule
#'
#' Replaces the first `i` factors of the product `P` by the chain rule
#' factorization of the joint distribution of `J` given `D`, after removing
#' the variable of the `i`th factor from `J`, and keeps the remaining factors
#' of `P`. Used by the simplification procedure when a joint distribution
#' cannot be simplified further.
#'
#' @noRd
factorize <- function(J, D, P, topo, i) {
  P_factorize <- probability(sumset = P$sumset, product = TRUE, children = list())
  vars <- unlist(lapply(P$children, FUN = function(x) x$var))
  r <- which(J == vars[i])
  J <- J[-r]
  elems <- length(J)
  if (elems > 1) {
    for (k in 1:(elems-1)) {
      P_factorize$children[[k]] <- probability(var = J[k], cond = union(D, J[(k+1):elems]))
    }
  }
  if (elems > 0) {
    P_factorize$children[[elems]] <- probability(var = J[elems], cond = D)
  }
  l <- length(P$children)
  if (i < l) {
    P_factorize$children <- c(P_factorize$children, P$children[(i+1):l])
  }
  return(P_factorize)
}
