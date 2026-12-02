#' Conditional distribution from a joint expression
#'
#' Returns the conditional distribution of `v` given `cond` computed from the
#' probability object `P` over the variables `var`, as the marginal of
#' `v` and `cond` divided by the marginal of `cond` (or the marginal of `v`
#' alone when `cond` is empty). Used by the transportability algorithms when
#' `P` is not an atomic term.
#'
#' @noRd
parse_joint <- function(P, v, cond, var, topo) {
  P_new <- probability()
  P_num <- P
  P_num$sumset <- union(P$sumset, setdiff(var, union(v, cond))) %ts% topo
  if (length(cond) > 0) {
    P_den <- P
    P_den$sumset <- union(P$sumset, setdiff(var, cond)) %ts% topo
    P_new$fraction <- TRUE
    P_new$num <- P_num
    P_new$den <- P_den
  } else P_new <- P_num
  return(P_new)
}
