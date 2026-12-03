#' Variables of a probability expression
#'
#' Returns all variables that appear in the probability object `P`, whether
#' as variables, conditioning variables or intervened variables, including
#' those of every nested term.
#'
#' @noRd
dependencies <- function(P) {
  dep <- c()
  if (P$fraction) return(union(dependencies(P$num), dependencies(P$den)))
  # if (P$sum) {
  #   for (i in seq_along(P$children)) {
  #     dep <- union(dep, dependencies(P$children[[i]]))
  #   }
  #   return(dep)
  # }
  if (P$product) {
    for (i in seq_along(P$children)) {
      dep <- union(dep, dependencies(P$children[[i]]))
    }
    return(dep)
  }
  return(unique(c(P$var, P$cond, P$do)))
}
