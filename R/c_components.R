#' C-components of a graph
#'
#' Returns the c-components (districts) of the graph `G`, that is, the sets of
#' vertices connected by bidirected paths. Each component is sorted according
#' to `topo`, and the components are ordered so that those containing
#' vertices that come later in `topo` come first. For `igraph` inputs, a
#' bidirected edge is a pair of reciprocal edges.
#'
#' @noRd
c_components <- function(G, topo) {
  if (caugi::is_caugi(G)) {
    cc <- lapply(caugi::districts(G), function(x) x %ts% topo)
    # Component ties follow vertex order, as in igraph::decompose().
    v <- caugi::nodes(G)$name
    cc <- cc[order(vapply(cc, function(x) min(match(x, v)), numeric(1)))]
    rank <- vapply(cc, function(x) sum(which(topo %in% x)), numeric(1))
    return(cc[order(rank, decreasing = TRUE)])
  }
  # A bidirected edge is a pair of reciprocal edges, so the c-components are
  # the components of the reciprocal edges.
  v <- igraph::vertex_attr(G, "name")
  cc <- edge_components(G, igraph::which_mutual(G), v)
  cc <- lapply(cc, function(x) x %ts% topo)
  cc_rank <- order(
    vapply(cc, function(x) sum(which(topo %in% x)), numeric(1)),
    decreasing = TRUE
  )
  cc[cc_rank]
}

#' Components of a set of edges
#'
#' Returns the vertex names of the weak components of the `igraph` graph `G`
#' restricted to the edges selected by the logical vector `keep`, one
#' character vector per component in the order of `igraph::components()`,
#' which is the order of `igraph::decompose()`. Every vertex is kept.
#'
#' @noRd
edge_components <- function(G, keep, v) {
  kept <- igraph::delete_edges(G, which(!keep))
  membership <- igraph::components(kept)$membership
  unname(split(v, membership))
}

#' C-components that are known without computing them
#'
#' Returns the c-components of the subgraph induced by `rest` when they are
#' known: a single vertex is a c-component, and so is `rest` when it equals
#' `y` and `y_district` tells that `y` is a single c-component of the graph
#' it induces. Returns NULL otherwise. Used by the identification and
#' transportability algorithms at their line 4, where `rest` is the set of
#' vertices that are not intervened on.
#'
#' @noRd
known_components <- function(rest, y, y_district, topo) {
  if (length(rest) == 1 || (y_district && setequal(rest, y))) {
    return(list(rest %ts% topo))
  }
  NULL
}
