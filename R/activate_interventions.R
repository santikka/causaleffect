#' Activate interventions in a probability expression
#'
#' Recursively assigns the atomic terms of the probability object `P` to the
#' given `domain` and marks the variables in `active` as intervened on: they
#' are moved from the conditioning sets into the `do` part of each term, and
#' factors of a product whose variable is itself intervened on are dropped.
#' Used by the transportability algorithms when an experiment is available.
#'
#' @noRd
activate_interventions <- function(P, domain, active) {
  if (P$fraction) {
    P$num <- activate_interventions(P$num, domain, active)
    P$den <- activate_interventions(P$den, domain, active)
    return(P)
  }
  if (P$product) {
    const <- c()
    for (i in seq_along(P$children)) {
      P$children[[i]] <- activate_interventions(P$children[[i]], domain, active)
      if (!P$children[[i]]$product & !P$children[[i]]$fraction) {
        if (P$children[[i]]$var %in% active) {
          const <- c(const, i)
        }
      }
    }
    if (length(const) > 0) {
      P$children <- P$children[-const]
      if (length(P$children) == 1) {
        ss <- P$sumset
        P <- P$children[[1]]
        P$sumset <- union(P$sumset, ss)
      }
    }
    return(P)
  }
  P$domain <- domain
  P$cond <- setdiff(P$cond, active)
  P$do <- active
  return(P)
}
