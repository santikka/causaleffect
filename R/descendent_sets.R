#' Descendant sets for the Verma constraint search
#'
#' Finds the vertices of `s` that have no parents in the observed graph
#' `G_s_obs`, takes the descendant set of each such vertex that does not
#' contain `node`, and returns the unions of all nonempty collections of
#' these descendant sets. Used by `q_constraints()` to enumerate the sets
#' that can be removed from a c-component.
#'
#' @noRd
descendent_sets <- function(node, s, G_s_obs, topo) {
  n_s <- length(s)
  roots <- vapply(s, function(x) {
    pa <- parents(x, G_s_obs, topo)
    if (length(pa) == 1) return(TRUE)
    return(FALSE)
  }, logical(1))
  n_roots <- sum(roots)
  # if (n_roots == 0) return(list())
  desc <- lapply(which(roots), function(i) {
    de <- descendants(s[i], G_s_obs, topo)
    if (node %in% de) return(NULL)
    return(de)
  })
  desc <- desc[!vapply(desc, is.null, logical(1))]
  n_desc <- length(desc)
  if (n_desc > 0) {
    desc_pow <- powerset(1:n_desc)[-1]
    n_sets <- 2^n_desc - 1
    D <- vector(mode = "list", length = n_sets)
    for (i in 1:n_sets) {
      D[[i]] <- Reduce(union, desc[desc_pow[[i]]])
    }
    return(unique(D))
  }
  return(list())
}
