#' Find terms that are irrelevant for a summation variable
#'
#' Returns the indices of the terms in `children` whose variable is not a
#' summation variable in `sumset` and which are d-separated from `vari` given
#' their own conditioning set (without `vari`) in the graph `G_unobs` with
#' explicit latent vertices. Such terms do not depend on `vari` and can be
#' moved outside the summation over `vari`, without `vari` in their
#' conditioning sets.
#'
#' @noRd
irrelevant <- function(children, vari, sumset, G_unobs) {
  n <- length(children)
  irrel <- NULL
  for (i in 1:n) {
    ch <- children[[i]]
    if (!(ch$var %in% sumset)) {
      if (wrap_dsep(G_unobs, ch$var, vari, setdiff(ch$cond, vari))) irrel <- c(irrel, i)
    }
  }
  return(irrel)
}
