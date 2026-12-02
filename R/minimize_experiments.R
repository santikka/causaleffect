#' Minimize the experimental terms of a transport formula
#'
#' Removes from every term of the probability object `P` that has
#' interventions the interventions and the conditioning variables that the
#' term does not depend on, by rules 3 and 1 of do-calculus in the
#' graph `G`. Terms without interventions are left as they are. Used by
#' [generalize()].
#'
#' Line 3 of TRmz adds the variables that reach the outcome only through the
#' interventions to the interventions, and line 10 then intervenes on them in
#' the experiments of a domain, although the terms do not depend on them.
#' Line 10 also turns the factors of a c-component, whose conditioning sets
#' are minimal in `G`, into experimental terms, where some conditioning
#' variables can be independent of the outcome of the term. Every domain has
#' the causal diagram `G`, and any subset of the experiments of a domain is
#' available (Bareinboim and Pearl, 2014), so the terms remain available.
#'
#' @noRd
minimize_experiments <- function(P, G, topo) {
  if (P$fraction) {
    P$num <- minimize_experiments(P$num, G, topo)
    P$den <- minimize_experiments(P$den, G, topo)
    return(P)
  }
  if (P$product || P$sum) {
    P$children <- lapply(P$children, minimize_experiments, G = G, topo = topo)
    return(P)
  }
  if (length(P$do) == 0) {
    return(P)
  }
  repeat {
    before <- list(P$do, P$cond)
    P$cond <- experiment_cond(P, G, topo)
    P$do <- experiment_do(P, G, topo)
    if (identical(before, list(P$do, P$cond))) {
      break
    }
  }
  P
}

#' Conditioning variables that an experimental term depends on
#'
#' Rule 1 of do-calculus: the variable `w` can be removed from the
#' conditioning set of the term \eqn{P_{j}(a \mid c)} when \eqn{a} and
#' \eqn{w} are d-separated given \eqn{j} and \eqn{c \setminus \{w\}} in `G`
#' with the edges into \eqn{j} removed. Variables that can each be removed
#' can be removed together, since d-separation has the intersection
#' property.
#'
#' @noRd
experiment_cond <- function(P, G, topo) {
  if (length(P$cond) == 0) {
    return(P$cond)
  }
  G_j <- intervene_graph(G, incoming = P$do)
  idle <- vapply(
    P$cond,
    function(w) {
      wrap_dsep(G_j, P$var, w, union(P$do, setdiff(P$cond, w)))
    },
    logical(1)
  )
  P$cond[!idle] %ts% topo
}

#' Interventions that an experimental term depends on
#'
#' Rule 3 of do-calculus: the intervention on `r` can be removed from the
#' term \eqn{P_{j}(a \mid c)} when \eqn{a} and \eqn{r} are d-separated given
#' \eqn{j \setminus \{r\}} and \eqn{c} in `G` with the edges into
#' \eqn{j \setminus \{r\}} removed, and also the edges into \eqn{r} unless
#' \eqn{r} is an ancestor of \eqn{c} in that graph. The interventions are
#' tried one at a time in the reverse of the topological order `topo`.
#'
#' @noRd
experiment_do <- function(P, G, topo) {
  do <- P$do %ts% topo
  for (r in rev(do)) {
    j <- setdiff(do, r)
    G_j <- intervene_graph(G, incoming = j)
    an_cond <- ancestors(P$cond, observed_graph(G_j), topo)
    incoming <- if (r %in% an_cond) j else union(j, r)
    G_3 <- intervene_graph(G, incoming = incoming)
    if (wrap_dsep(G_3, P$var, r, union(j, P$cond))) {
      do <- j
    }
  }
  do
}
