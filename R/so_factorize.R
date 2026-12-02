#' Express a surrogate outcome formula in terms of the available data
#'
#' Recursively rewrites the terms of the probability object `P` derived by
#' `trso()` so that each experimental term refers to the experiment of `S`
#' that it was derived from, which is given by the domain index of the term
#' (domain `i` is the experiment `S[[i - 1]]`; the other experiments are tried
#' if the term has no surrogate outcome of its own experiment). A term over
#' both surrogate outcomes `W` and other variables is split into the
#' experimental distribution of the surrogate outcomes and the observational
#' distribution of the remaining variables. The experimental term is then
#' written with all the interventions `Z` of the experiment by
#' [full_intervention()]. Domain indices are removed. `G` is the causal
#' diagram as an internal graph. Used by [surrogate_outcome()].
#'
#' @noRd
so_factorize <- function(P, S, G, topo) {
  if (P$fraction) {
    P$num <- so_factorize(P$num, S, G, topo)
    P$den <- so_factorize(P$den, S, G, topo)
  }
  if (P$product) {
    for (i in seq_along(P$children)) {
      P$children[[i]] <- so_factorize(P$children[[i]], S, G, topo)
    }
  }
  own <- P$domain - 1
  P$domain <- 0
  if (length(P$do) > 0) {
    experiments <- seq_along(S)
    if (own >= 1 && own <= length(S)) {
      experiments <- c(own, setdiff(experiments, own))
    }
    for (k in experiments) {
      s <- S[[k]]
      vars <- intersect(s$W, P$var)
      nvars <- length(vars)
      if (nvars > 0) {
        if (nvars < length(P$var)) {
          newcond <- setdiff(P$var, vars) %ts% topo
          Pw <- probability(
            var = vars,
            cond = union(P$cond, newcond) %ts% topo,
            do = P$do
          )
          Pw <- full_intervention(Pw, s$Z, G, topo)
          Pc <- probability(var = newcond, cond = P$cond)
          return(probability(product = TRUE, children = list(Pw, Pc)))
        }
        return(full_intervention(P, s$Z, G, topo))
      }
    }
    P$do <- character(0)
  }
  return(P)
}

#' Write an experimental term with all the interventions of its experiment
#'
#' `trso()` derives experimental terms \eqn{P_J(A \mid C)} in which `J` is only
#' the part of the interventions `z` of the experiment that the derivation
#' needs. The experiment intervened on all of `z`, so the term is rewritten as
#' \eqn{P_z(A \mid C \setminus z)} when the rules of do-calculus allow it in
#' the graph `G`: rule 2 exchanges conditioning on the variables of
#' `z` in `C` for intervening on them, and rule 3 adds the remaining
#' interventions, which then have no effect on `A`. If either rule does not
#' apply, or `J` is not a subset of `z`, the term is returned as it is.
#'
#' @noRd
full_intervention <- function(term, z, G, topo) {
  j <- term$do
  if (!all(j %in% z)) {
    return(term)
  }
  r <- setdiff(z, j)
  if (length(r) == 0) {
    return(term)
  }
  a <- term$var
  cond <- term$cond
  r_cond <- intersect(r, cond)
  r_new <- setdiff(r, cond)
  if (length(r_cond) > 0) {
    G_2 <- intervene_graph(G, incoming = j, outgoing = r_cond)
    if (!wrap_dsep(G_2, a, r_cond, union(j, setdiff(cond, r_cond)))) {
      return(term)
    }
    j <- union(j, r_cond)
    cond <- setdiff(cond, r_cond)
  }
  if (length(r_new) > 0) {
    G_j <- intervene_graph(G, incoming = j)
    an_cond <- ancestors(cond, observed_graph(G_j), topo)
    G_3 <- intervene_graph(G, incoming = union(j, setdiff(r_new, an_cond)))
    if (!wrap_dsep(G_3, a, r_new, union(j, cond))) {
      return(term)
    }
  }
  term$do <- z %ts% topo
  term$cond <- setdiff(cond, z) %ts% topo
  term
}
