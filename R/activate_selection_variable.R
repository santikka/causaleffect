#' Activate a selection variable in a probability expression
#'
#' Recursively replaces the selection variable `s` in the conditioning sets of
#' the probability object `P` with the event `s = 1`, so that the expression
#' refers to the selected subpopulation. Used by [recover()].
#'
#' @noRd
activate_selection_variable <- function(P, s) {
  if (P$fraction) {
    P$num <- activate_selection_variable(P$num, s)
    P$den <- activate_selection_variable(P$den, s)
    return(P)
  }
  if (P$product) {
    for (i in seq_along(P$children)) {
      P$children[[i]] <- activate_selection_variable(P$children[[i]], s)
    }
    return(P)
  }
  pos <- Position(function(x) x == s, P$cond, nomatch = 0)
  if (pos > 0) {
    P$cond <- c(P$cond[-pos], paste0(s, " = 1"))
  }
  return(P)
}
