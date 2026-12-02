#' Cancel terms of a product
#'
#' Removes from the product `P` the factors over the variables `R_var` whose
#' conditioning sets differ from the corresponding sets in `R_cond` exactly by
#' `S`. If any matching variable does not satisfy this condition, nothing is
#' removed. Used by the simplification procedure.
#'
#' @noRd
cancel <- function(P, R_var, R_cond, S) {
  ind <- c()
  for (i in seq_along(P$children)) {
    ch <- P$children[[i]]
    if (ch$var %in% R_var) {
      mis <- which(R_var == ch$var)
      if (identical(setdiff(R_cond[[mis]], ch$cond), S)) {
        ind <- c(ind, i)
      } else {
        ind <- c()
        break
      }
    }
  }
  if (length(ind) > 0) P$children <- P$children[-ind]
  return (P)
}
