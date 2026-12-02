#' Compute a c-factor from a probability expression
#'
#' Expresses the c-factor of the vertex set `cc` in terms of the probability
#' object `P` over the variables `v` (in topological order) as the product of
#' the conditional distributions of each vertex of `cc` given its
#' predecessors in `v` (Tian and Pearl, 2002). Denominators that cancel are
#' removed with `cancel_rc()`.
#'
#' @noRd
compute_c_factor <- function(cc, v, P, topo) {
  v_len <- length(v)
  cc_len <- length(cc)
  product_list <- list()
  ind <- which(v %in% cc)
  add <- 1
  for (i in cc_len:1) {
    sum_new <- v[ind[i]:v_len]
    P_prod <- P
    P_prod$sumset <- union(P$sumset, setdiff(sum_new, v[ind[i]]))
    if (P$product | P$fraction) {
      P_num <- P_prod
      P_den <- P_prod
      P_den$sumset <- union(P$sumset, sum_new) %ts% topo
      P_prod <- probability(fraction = TRUE, num = P_num, den = P_den)
    }
    else {
      P_prod$var <- setdiff(P_prod$var, P_prod$sumset)
      P_prod$sumset <- character(0)
      if (!identical(P_prod$var, sum_new)) {
        P_prod$cond <- union(P_prod$cond, setdiff(P_prod$var, v[ind[i]])) %ts% topo
        P_prod$var <- v[ind[i]]
      }
    }
    product_list[[cc_len - i + 1]] <- P_prod
  }
  if (length(product_list) > 1) {
    return(cancel_rc(product_list))
  } else {
    return(product_list[[1]])
  }
}
