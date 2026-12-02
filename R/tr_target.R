#' Targets of the selection variables for a surrogate experiment
#'
#' For an experiment on `Z` with surrogate outcomes `W`, returns the vertices
#' that the selection variables of the corresponding selection diagram should
#' point to: the descendants of `Z` other than `W` together with the
#' c-components of the vertices of `W`, excluding the ancestors of `W` that are
#' not descendants of `Z` after the intervention. The result is sorted
#' according to `topo_obs`. Used by [surrogate_outcome()].
#'
#' @noRd
tr_target <- function(Z, W, G_obs, G, topo_obs) {
  target <- setdiff(descendants(Z, G_obs, topo_obs), W)
  G_xbar <- intervene_graph(G, incoming = Z)
  G_xbar_obs <- observed_graph(G_xbar)
  nontarget <- setdiff(ancestors(W, G_xbar_obs, topo_obs), target)
  cc <- c_components(G, topo_obs)
  for (Wi in W) {
    target <- union(target, Find(function(x) Wi %in% x, cc))
  }
  target <- setdiff(target, nontarget)
  return(target %ts% topo_obs)
}
