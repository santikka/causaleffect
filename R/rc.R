#' The RC algorithm for recovering from selection bias
#'
#' Recursive implementation of the RC algorithm of Bareinboim and Tian (2015),
#' which tries to recover the c-factor of `D` from the distribution `P` of the
#' selected subpopulation in the graph `G` that contains a single
#' selection variable (a vertex with `description = "S"`). Returns a list
#' with the resulting probability object `P` and the derivation tree `tree`;
#' `tree$call$id` is `FALSE` when the c-factor cannot be recovered. Called by
#' [recover()] for each c-component.
#'
#' @noRd
rc <- function(D, P, G, topo, tree) {
  v_s <- graph_nodes(G)
  s <- selection_variables(G)
  G_causal <- causal_subgraph(G, v_s[!(v_s %in% s)])
  v <- graph_nodes(G_causal) %ts% topo
  G_obs <- observed_graph(G_causal)
  G_s_obs <- observed_graph(G)
  anc_d_obs <- ancestors(D, G_obs, topo)
  anc_d <- ancestors(D, G_s_obs, topo)
  tree$call <- list(y = D, x = setdiff(v, D), P = activate_selection_variable(P, s), G = G, line = "", v = v_s, alg = "RC", id = FALSE)
  
  # line 1
  anc_s <- ancestors(s, G_s_obs, topo)
  anc_union <- union(anc_s, anc_d) %ts% topo
  if (length(setdiff(v_s, anc_union)) != 0) {
    if (P$product | P$fraction) {
      P$sumset <- union(P$sumset, setdiff(v_s, anc_union)) %ts% topo
    } else {
      P$var <- anc_union
    }
    nxt <- rc(D, P, causal_subgraph(G, anc_union), topo, list())
    tree$call$line <- 2
    tree$call$id <- nxt$tree$call$id
    tree$call$anc.d <- anc_d
    tree$call$an.s <- anc_s
    tree$branch[[1]] <- nxt$tree
    return(list(P = nxt$P, tree = tree))
  }
  
  # line 2
  cc <- c_components(G_causal, topo)
  cg <- length(cc)
  c_set <- c()
  c_ind <- c()
  for (i in seq_len(cg)) {
    if (length(intersect(anc_s, cc[[i]])) == 0) {
      c_set <- union(c_set, cc[[i]]) %ts% topo
      c_ind <- c(c_ind, i)
      # line 4
      if (all(D %in% cc[[i]])) {
        nxt <- identify(D, cc[[i]], compute_c_factor(cc[[i]], v, P, topo), G, topo, list())
        tree$call$line <- 5
        tree$call$id <- nxt$tree$call$id
        tree$call$c.i <- cc[[i]]
        tree$branch[[1]] <- nxt$tree
        return(list(P = nxt$P, tree = tree))
      }
    }
  }
  
  # line 3
  if (length(c_set) == 0) {
    tree$call$line <- 4
    tree$call$id <- FALSE
    tree$root <- P
    return(list(P = P, tree = tree))
  }
  
  # line 5
  c_len <- length(c_ind)
  product_list <- vector(mode = "list", length = c_len)
  ind <- 1
  for (i in c_ind) {
    product_list[[ind]] <- compute_c_factor(cc[[i]], v, P, topo)
    ind <- ind + 1
  }
  P_new <- probability(fraction = TRUE)
  P_new$num <- P
  if (c_len > 1) {
    P_new$den <- probability(product = TRUE, children = product_list)
  } else {
    P_new$den <- product_list[[1]]
  }
  nxt <- rc(D, P_new, causal_subgraph(G, setdiff(v_s, c_set)), topo, list())
  tree$call$line <- 6
  tree$call$id <- nxt$tree$call$id
  tree$call$c.set <- c_set
  tree$branch[[1]] <- nxt$tree
  return(list(P = nxt$P, tree = tree))
}
