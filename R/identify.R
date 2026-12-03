#' The Identify algorithm of Tian and Pearl
#'
#' Recursive implementation of the Identify(C, T, Q) procedure of Tian and
#' Pearl (2002) as used by the transportability and selection bias recovery
#' algorithms: tries to compute the c-factor of `C` from the c-factor `Q` of
#' `T`, where `C` is a subset of `T`, in the graph `G`. Returns a
#' list with the resulting probability object `P` and the derivation tree
#' `tree`; `tree$call$id` is `FALSE` when the c-factor is not identifiable.
#'
#' @noRd
identify <- function(C, T, Q, G, topo, tree) {
  v <- graph_nodes(G) %ts% topo
  s <- selection_variables(G)
  G_obs <- observed_graph(G)
  G_T <- causal_subgraph(G, T)
  G_T_obs <- observed_graph(G_T)
  tree$call <- list(
    y = C, 
    x = setdiff(v, C), 
    C = C, 
    T = T, 
    P = activate_selection_variable(Q, s), 
    G = G_T, 
    line = "", 
    v = v, 
    alg = "Identify", 
    id = FALSE
  )
  anc_c <- ancestors(C, G_T_obs, topo)
  A <- intersect(anc_c, T)
  tree$call$A <- A
  
  # i)
  if (setequal(A, C)) {
    if (Q$product | Q$fraction) {
      Q$sumset <- union(setdiff(T, C), Q$sumset) %ts% topo
    } else {
      Q$var <- C
    }
    tree$call$line <- 9
    tree$call$id <- TRUE
    tree$call$anc.c <- anc_c
    tree$root <- Q
    return(list(P = Q, tree = tree))
  }
  
  # ii)
  if (setequal(A, T)) {
    tree$call$line <- 10
    tree$call$id <- FALSE
    return(list(P = Q, tree = tree))
  }
  
  # iii)
  if (all(C %in% A) && all(A %in% T)) {
    G_A <- causal_subgraph(G, A)
    cc <- c_components(G_A, topo)
    T_prime <- Find(function(x) all(C %in% x), cc)
    T_one <- intersect(T_prime, A)
    Q_A <- Q
    if (Q_A$product | Q_A$fraction) {
      Q_A$sumset <- union(setdiff(T, A), Q_A$sumset) %ts% topo
    } else {
      Q_A$var <- A
    }
    Q_T_one <- compute_c_factor(T_one, A, Q_A, topo)
    nxt <- identify(C, T_one, Q_T_one, G, topo, list())
    tree$call$line <- 11
    tree$call$id <- nxt$tree$call$id
    tree$call$T.prime <- T_prime
    tree$call$T.one <- T_one
    tree$branch[[1]] <- nxt$tree
    return(list(P = nxt$P, tree = tree))
  }
  # stop("Identify() requires 'C' to be a subset of 'T'.", call. = FALSE)
}
