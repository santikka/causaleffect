#' The ID algorithm
#'
#' Recursive implementation of the ID algorithm of Shpitser and Pearl (2006a)
#' for identifying the joint interventional distribution of `y` under the
#' intervention `do(x)` from the probability object `P` over the vertices `v`
#' in the graph `G` (an internal graph, see graph.R) with observed part `G_obs`. `topo` is the
#' topological order of all vertices and `tree` collects the derivation.
#' Returns a list with the resulting probability object `P` and the
#' derivation tree `tree`, whose `call$id` tells whether the effect was
#' identified and `call$line` which line of the algorithm was applied.
#'
#' The distribution argument `P` is a term that stands for the joint
#' distribution of `v` until line 6 or 7 is executed. These lines form the
#' Tian factors of `P` with [tian_factors()], with minimal conditioning sets
#' (Tian and Pearl, 2003, Lemma 1), and line 7 passes them on as a
#' factorization (see [probability()]). Along the tail of alternating lines 7
#' and 2 that follows, line 2 adds summations to the factorization and line
#' 1 returns it summed over the remaining non-outcome variables.
#'
#' `y_district` and `g_district` save c-component computations whose result
#' is known: `y_district = TRUE` tells that `y` is a single c-component of
#' `G[y]`, which line 4 passes to its calls and which lines 2, 3 and 7 keep,
#' and `g_district = TRUE` tells that `G` is a single c-component, which line
#' 7 passes to its call and which lines 3 and 4 keep. See
#' [known_components()].
#'
#' @noRd
id <- function(y, x, P, G, G_obs, v, topo, tree, y_district = FALSE,
               g_district = FALSE) {
  if (length(P$var) == 0 && !(P$product || P$fraction)) {
    tree$call <- list(
      y = y,
      x = x,
      P = probability(var = v),
      G = G,
      line = "",
      v = v,
      id = FALSE
    )
  } else {
    tree$call <- list(y = y, x = x, P = P, G = G, line = "", v = v, id = FALSE)
  }
  
  # line 1
  if (length(x) == 0) {
    if (P$product) {
      P <- factor_product(P$children, union(setdiff(v, y), P$sumset), topo)
    } else {
      P$var <- y
    }
    tree$call$line <- 1
    tree$call$id <- TRUE
    tree$root <- P
    return(list(P = P, tree = tree))
  }
  
  an <- ancestors(y, G_obs, topo)
  
  # line 2
  if (length(setdiff(v, an)) != 0) {
    G_an <- causal_subgraph(G, an)
    G_an_obs <- observed_graph(G_an)
    if (P$product) {
      P$sumset <- union(setdiff(v, an), P$sumset) %ts% topo
    } else {
      P$var <- an
    }
    nxt <- id(
      y, intersect(x, an), P, G_an, G_an_obs, an, topo, list(),
      y_district = y_district
    )
    tree$branch[[1]] <- nxt$tree
    tree$call$line <- 2
    tree$call$id <- nxt$tree$call$id
    tree$call$an <- an
    return(list(P = nxt$P, tree = tree))
  }
  
  # line 3
  G_xbar <- intervene_graph(G, incoming = x)
  an_xbar <- ancestors(y, observed_graph(G_xbar), topo)
  w <- setdiff(setdiff(v, x), an_xbar)
  w_len <- length(w)
  if (w_len != 0) {
    nxt <- id(
      y, union(x, w) %ts% topo, P, G, G_obs, v, topo, list(),
      y_district = y_district, g_district = g_district
    )
    tree$branch[[1]] <- nxt$tree
    tree$call$line <- 3
    tree$call$id <- nxt$tree$call$id
    tree$call$w <- w
    tree$call$an.xbar <- an_xbar
    return(list(P = nxt$P, tree = tree))
  }
  
  # line 4
  s <- known_components(setdiff(v, x), y, y_district, topo)
  if (is.null(s)) {
    s <- c_components(causal_subgraph(G, setdiff(v, x)), topo)
  }
  if (length(s) > 1) {
    tree$call$line <- 4
    # Each component is a single c-component of the graph it induces.
    nxt <- lapply(s, function(t) {
      id(
        t, setdiff(v, t), P, G, G_obs, v, topo, list(),
        y_district = TRUE, g_district = g_district
      )
    })
    product_list <- lapply(nxt, "[[", "P")
    tree$branch <- lapply(nxt, "[[", "tree")
    tree$call$id <- all(sapply(nxt, function(x) x$tree$call$id))
    return(list(
      P = probability(
        sumset = setdiff(v, union(y, x)),
        product = TRUE,
        children = product_list
      ),
      tree = tree
    ))
  } else {
    s <- s[[1]]
    
    # line 5
    cc <- if (g_district) list(v %ts% topo) else c_components(G, topo)
    if (identical(cc[[1]], v)) {
      tree$call$s <- s
      tree$call$line <- 5
      tree$call$id <- FALSE
      tree$root <- P
      return(list(P = P, tree = tree))
    }
    
    # line 6
    pos <- Position(function(x) identical(s, x), cc, nomatch = 0)
    if (pos > 0) {
      tree$call$line <- 6
      tree$call$s <- s
      factors <- tian_factors(s, P, G, v, topo)
      P_new <- factor_product(factors, setdiff(s, y), topo)
      tree$root <- P_new
      tree$call$id <- TRUE
      return(list(P = P_new, tree = tree))
    }
    
    # line 7
    tree$call$s <- s
    s <- Find(function(x) all(s %in% x), cc)
    tree$call$line <- 7
    tree$call$s.prime <- s
    G_s <- causal_subgraph(G, s)
    G_s_obs <- observed_graph(G_s)
    P_new <- factorization(tian_factors(s, P, G, v, topo), character(0), topo)
    x_new <- intersect(x, s)
    # G[S'] is a single c-component.
    nxt <- id(
      y, x_new, P_new, G_s, G_s_obs, s, topo, list(),
      y_district = y_district, g_district = TRUE
    )
    tree$branch[[1]] <- nxt$tree
    tree$call$id <- nxt$tree$call$id
    return(list(P = nxt$P, tree = tree))
  }
}
