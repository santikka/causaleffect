#' Rounds of a derivation
#'
#' Returns the rounds of the derivation tree `tree`: the calls that form
#' Tian factors (the lines `tian_lines`, lines 6 and 7 of ID or lines 9 and 10
#' of the pruning algorithm) of a distribution argument that is a summed
#' factorization, that is, the calls that follow a line 7 and the removal of
#' the vertices summed out after it. Each round is a list with the summed
#' vertices `u`, the vertices `v` and the outcomes `y` of the call.
#'
#' @noRd
tree_rounds <- function(tree, tian_lines) {
  out <- list()
  call <- tree$call
  if (
    isTRUE(call$line %in% tian_lines) &&
    is_factorization(call$P) &&
    length(call$P$sumset) > 0
  ) {
    out[[1]] <- list(u = call$P$sumset, v = call$v, y = call$y)
  }
  for (branch in tree$branch) {
    out <- c(out, tree_rounds(branch, tian_lines))
  }
  out
}

#' Test whether a round is entangled
#'
#' A round with the summed vertices `r$u` and the vertices `r$v` is entangled
#' in the topological order `topo` when a summed vertex precedes the last but
#' one vertex of `r$v`. Only then can it form quotients whose denominators
#' carry summations (Lodato, Hiranandani and Iyer, 2026, "On the trajectories
#' of the ID algorithm", arXiv:2611.25877, Section 3), although the
#' summations of an entangled
#' round can still be trivial.
#'
#' @noRd
round_entangled <- function(r, topo) {
  v <- r$v %ts% topo
  n <- length(v)
  n >= 2 && any(match(r$u, topo) < match(v[n - 1], topo))
}

#' Topological order that avoids entangled rounds
#'
#' Returns a topological order of the graph `G` in which as many of the
#' rounds `rounds` (see [tree_rounds()]) as possible are not entangled. A round
#' is not entangled, with the outcome `z` last among its vertices, when every
#' other vertex of the round precedes `z` and the summed vertices. By Theorem
#' 3.6 of Lodato, Hiranandani and Iyer (2026, "On the trajectories of the ID
#' algorithm", arXiv:2611.25877), such an order exists if and only if
#' neither `z` nor a summed
#' vertex is an ancestor of another vertex of the round. The requirements are
#' added to the directed part of `G` as edges, round by round and trying the
#' outcomes from the last one in `topo` first, whenever the graph remains
#' acyclic, and the order is a topological order of the result. If no round
#' is entangled in `topo`, `topo` is returned.
#'
#' @noRd
simplify_order <- function(G, topo, rounds) {
  if (!any(vapply(rounds, round_entangled, logical(1), topo = topo))) {
    return(topo)
  }
  H <- observed_graph(G)
  for (r in rounds) {
    for (z in rev(r$y %ts% topo)) {
      pairs <- expand.grid(
        from = setdiff(r$v, z),
        to = union(r$u, z),
        stringsAsFactors = FALSE
      )
      H_new <- add_directed_edges(H, pairs$from, pairs$to)
      if (is_acyclic(H_new)) {
        H <- H_new
        break
      }
    }
  }
  topological_order(H)
}
