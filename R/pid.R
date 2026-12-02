#' The pruning ID algorithm
#'
#' Recursive implementation of the identification algorithm of Tikka and
#' Karvanen (2018), which extends the ID algorithm with additional lines that
#' remove (lines 3 and 4) or project out (line 5) vertices that are not needed
#' for identification, which can make the resulting expressions simpler. The
#' set removed at line 4 is kept disjoint from both `x` and `y`, which
#' corrects Corollary 13 of the paper. Arguments and the returned list are
#' as in `id()`. Used when `causal_effect(prune = TRUE)`. Lines 9 and 10 form
#' Tian factors with [tian_factors()] as lines 6 and 7 of `id()` do, and the
#' lines that remove vertices add summations to the factorization in the
#' distribution argument.
#'
#' `y_district` and `g_district` are as in `id()`: line 7 passes
#' `y_district = TRUE` to its calls and line 10 passes `g_district = TRUE`.
#' The lines that remove vertices keep `y_district` and reset `g_district`,
#' and the projection of line 5 resets both.
#'
#' @noRd
pid <- function(y, x, P, G, G_obs, v, topo, tree, y_district = FALSE,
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
    nxt <- pid(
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
  co <- connected(y, G_xbar, topo)
  z <- setdiff(an, co)
  if (length(z) > 0) {
    v_new <- setdiff(v, z) %ts% topo
    G_z <- causal_subgraph(G, v_new)
    G_z_obs <- observed_graph(G_z)
    G_z_l <- latent_projection(G, z)
    if (compare_graphs(G_z, G_z_l)) {
      if (P$product) {
        P$sumset <- union(z, P$sumset) %ts% topo
      } else {
        P$var <- v_new
      }
      nxt <- pid(
        y, setdiff(x, z), P, G_z, G_z_obs, v_new, topo, list(),
        y_district = y_district
      )
      tree$branch[[1]] <- nxt$tree
      tree$call$line <- 3
      tree$call$id <- nxt$tree$call$id
      tree$call$z <- z
      return(list(P = nxt$P, tree = tree))
    }
  }
  
  # line 4
  v_x <- setdiff(v, x)
  G_xbar_obs <- observed_graph(G_xbar)
  de <- descendants(x, G_obs, topo)
  t <- c()
  for (i in seq_along(v_x)) {
    # y is excluded from r before the connectivity check, not from t after
    # it: the removed set must be disjoint from x and y and connected to the
    # rest only through v_x[i] (Tikka and Karvanen, 2018, Theorem 12).
    # Corollary 13 of the paper omits y here. Counterexample: the DAG
    # v1 -> v3 -> v4 <- v2, v2 -> v5 <- v4 with y = (v1, v4, v5) and x = v2,
    # where removing only y from t afterwards would prune v3 and cut v1 from v4
    # (see the pruning regression test in test-random-scm.R).
    r <- setdiff(ancestors(v_x[i], G_xbar_obs, topo), union(de, y))
    G_vbar <- intervene_graph(G, incoming = v_x[i])
    co_vi <- connected(setdiff(v, r), G_vbar, topo)
    t <- union(t, setdiff(r, co_vi))
  }
  t <- setdiff(t, union(x, y))
  if (length(t) > 0) {
    v_new <- setdiff(v, t) %ts% topo
    G_t <- causal_subgraph(G, v_new)
    G_t_obs <- observed_graph(G_t)
    if (P$product) {
      P$sumset <- union(t, P$sumset) %ts% topo
    } else {
      P$var <- v_new
    }
    nxt <- pid(
      y, x, P, G_t, G_t_obs, v_new, topo, list(),
      y_district = y_district
    )
    tree$branch[[1]] <- nxt$tree
    tree$call$line <- 4
    tree$call$id <- nxt$tree$call$id
    tree$call$t <- t
    return(list(P = nxt$P, tree = tree))
  }
  
  # line 5
  if (length(x) == 1) {
    cc <- if (g_district) list(v %ts% topo) else c_components(G, topo)
    s <- Find(function(z) x %in% z, cc)
    G_s <- causal_subgraph(G, s)
    G_s_obs <- observed_graph(G_s)
    ch <- setdiff(children(x, G_s_obs, topo), x)
    if (length(ch) == 0) {
      v_xy <- setdiff(v, c(x, y)) %ts% topo
      v_xy_len <- length(v_xy)
      projected <- character(0)
      if (v_xy_len > 0) {
        for (i in seq_len(v_xy_len)) {
          G_prime <- latent_projection(G, v_xy[i])
          cc_prime <- c_components(G_prime, topo)
          s_prime <- Find(function(z) x %in% z, cc_prime)
          G_s_prime <- causal_subgraph(G_prime, s_prime)
          G_s_prime_obs <- observed_graph(G_s_prime)
          ch_prime <- setdiff(children(x, G_s_prime_obs, topo), x)
          if (length(ch_prime) == 0) {
            G_prime_obs <- observed_graph(G_prime)
            v_new <- setdiff(v, v_xy[i])
            if (P$product) {
              P$sumset <- union(v_xy[i], P$sumset) %ts% topo
            } else {
              P$var <- v_new
            }
            G <- G_prime
            G_obs <- G_prime_obs
            v <- v_new
            projected <- c(projected, v_xy[i])
          }
        }
        if (length(projected) > 0) {
          nxt <- pid(y, x, P, G, G_obs, v, topo, list())
          tree$branch[[1]] <- nxt$tree
          tree$call$line <- 5
          tree$call$id <- nxt$tree$call$id
          # Record every vertex projected out, not the last one examined.
          tree$call$vi <- projected
          return(list(P = nxt$P, tree = tree))
        }
      }
    }
  }
  
  # line 6
  an_xbar <- ancestors(y, observed_graph(G_xbar), topo)
  w <- setdiff(setdiff(v, x), an_xbar)
  w_len <- length(w)
  if (w_len != 0) {
    nxt <- pid(
      y, union(x, w) %ts% topo, P, G, G_obs, v, topo, list(),
      y_district = y_district, g_district = g_district
    )
    tree$branch[[1]] <- nxt$tree
    tree$call$line <- 6
    tree$call$id <- nxt$tree$call$id
    tree$call$w <- w
    tree$call$an.xbar <- an_xbar
    return(list(P = nxt$P, tree = tree))
  }
  
  # line 7
  s <- known_components(setdiff(v, x), y, y_district, topo)
  if (is.null(s)) {
    s <- c_components(causal_subgraph(G, setdiff(v, x)), topo)
  }
  if (length(s) > 1) {
    tree$call$line <- 7
    nxt <- lapply(s, function(t) {
      pid(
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
    
    # line 8
    cc <- if (g_district) list(v %ts% topo) else c_components(G, topo)
    if (identical(cc[[1]], v)) {
      tree$call$s <- s
      tree$call$line <- 8
      tree$call$id <- FALSE
      tree$root <- P
      return(list(P = P, tree = tree))
    }
    
    # line 9
    pos <- Position(function(x) identical(s, x), cc, nomatch = 0)
    if (pos > 0) {
      tree$call$line <- 9
      tree$call$s <- s
      factors <- tian_factors(s, P, G, v, topo)
      P_new <- factor_product(factors, setdiff(s, y), topo)
      tree$root <- P_new
      tree$call$id <- TRUE
      return(list(P = P_new, tree = tree))
    }
    
    # line 10
    tree$call$s <- s
    s <- Find(function(x) all(s %in% x), cc)
    tree$call$line <- 10
    tree$call$s.prime <- s
    G_s <- causal_subgraph(G, s)
    G_s_obs <- observed_graph(G_s)
    P_new <- factorization(tian_factors(s, P, G, v, topo), character(0), topo)
    x_new <- intersect(x, s)
    nxt <- pid(
      y, x_new, P_new, G_s, G_s_obs, s, topo, list(),
      y_district = y_district, g_district = TRUE
    )
    tree$branch[[1]] <- nxt$tree
    tree$call$id <- nxt$tree$call$id
    return(list(P = nxt$P, tree = tree))
  }
}
