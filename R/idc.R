#' The IDC algorithm
#'
#' Recursive implementation of the IDC algorithm of Shpitser and Pearl
#' (2006b) for identifying the conditional interventional distribution of `y`
#' given `z` under the intervention `do(x)`. Variables of `z` that satisfy the
#' second rule of do-calculus are moved into the intervention (line 9);
#' otherwise the joint distribution of `y` and `z` is identified with `id()`,
#' or with `pid()` when `prune = TRUE` (line 10). The remaining arguments and
#' the returned list are as in `id()`; the caller forms the conditional
#' distribution from the identified joint distribution.
#'
#' @noRd
idc <- function(y, x, z, P, G, G_obs, v, topo, tree, prune) {
  if (length(P$var) == 0) {
    tree$call <- list(
      y = y,
      x = x,
      z = z,
      P = probability(var = v),
      G = G,
      line = "",
      v = v,
      id = FALSE
    )
  } else {
    tree$call <- list(
      y = y,
      x = x,
      z = z,
      P = P,
      G = G,
      line = "",
      v = v,
      id = FALSE
    )
  }
  tree$branch <- list()
  offset <- (prune) * 2
  G_xbar <- intervene_graph(G, incoming = x)
  nxt <- list()
  for (node in z) {
    cond <- setdiff(z, node)
    G_xz <- intervene_graph(G_xbar, outgoing = node)
    if (wrap_dsep(G_xz, y, node, union(x, cond))) {
      tree$call$line <- 9 + offset
      tree$call$z.prime <- node
      nxt <- idc(
        y,
        union(x, node) %ts% topo,
        cond,
        P,
        G,
        G_obs,
        v,
        topo,
        list(),
        prune
      )
      tree$branch[[1]] <- nxt$tree
      tree$call$id <- nxt$tree$call$id
      return(list(P = nxt$P, tree = tree))
    }
  }
  if (prune) {
    nxt <- pid(union(y, z) %ts% topo, x, P, G, G_obs, v, topo, list())
  } else {
    nxt <- id(union(y, z) %ts% topo, x, P, G, G_obs, v, topo, list())
  }
  tree$call$line <- 10 + offset
  tree$call$id <- nxt$tree$call$id
  tree$branch[[1]] <- nxt$tree
  return(list(P = nxt$P, tree = tree))
}
