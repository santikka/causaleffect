#' Sort vertices topologically
#'
#' Infix operator that returns `nodes` sorted according to their positions in
#' the topological order `topo_order`.
#'
#' @noRd
"%ts%" <- function(nodes, topo_order) {
  nodes[order(match(nodes, topo_order))]
}
