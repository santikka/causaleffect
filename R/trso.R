#' Transportability with surrogate outcomes
#'
#' Recursive implementation of the identification algorithm for causal
#' effects with surrogate outcomes (Tikka and Karvanen, 2019). It
#' follows the structure of the transportability algorithm `trmz()`, where
#' each surrogate experiment is a source domain in `D` whose selection
#' variables are placed by `tr_target()`. `J` holds the variables already
#' intervened on and `domain` the index of the current domain. Returns a list
#' with the resulting probability object `P` and the derivation tree `tree`.
#' Called by [surrogate_outcome()].
#'
#' `y_district` and `g_district` save c-component computations whose result
#' is known, as in `id()`: line 4 passes `y_district = TRUE` to its calls,
#' and the call on the s-component of the line that forms its factors passes
#' `g_district = TRUE`, which tells that the causal diagram `D[[1]]` is a
#' single component and that its s-components need not be computed. Calls on
#' smaller graphs keep `y_district` and reset `g_district`.
#'
#' @noRd
trso <- function(y, x, P, J, domain, D, Z, topo, tree, y_district = FALSE,
                 g_district = FALSE) {
  d <- length(D)
  v_s <- lapply(D, graph_nodes)
  s <- lapply(seq_len(d), function(i) {
    topo[[i]][topo[[i]] %in% selection_variables(D[[i]])]
  })
  D_causal <- D[[1]]
  v <- topo[[1]][topo[[1]] %in% graph_nodes(D_causal)]
  D_obs <- observed_graph(D_causal)
  D_s_obs <- lapply(D, function(x) observed_graph(x))
  anc <- ancestors(y, D_obs, topo[[1]])
  anc_s <- lapply(1:d, function(x) ancestors(y, D_s_obs[[x]], topo[[x]]))
  G_export <- D[[domain]]
  if (length(P$var) == 0 & !P$product & !P$fraction) tree$call <- list(y = y, x = x, P = probability(var = v, domain = domain),
                                                                       I = J, S = domain-1, G = G_export, line = "", v = v, Z = Z, id = FALSE)
  else tree$call <- list(y = y, x = x, P = P, I = J, S = domain-1, G = G_export, line = "", v = v, Z = Z, id = FALSE)
  
  # line 1
  if (length(x) == 0) {
    if (P$product | P$fraction | P$sum) {
      P$sumset <- union(setdiff(v, y), P$sumset)
      P <- simplify_expression(P, NULL)
    } else {
      P$var <- y
    }
    tree$call$line <- 1
    tree$call$id <- TRUE
    tree$root <- P
    return(list(P = P, tree = tree))
  }
  
  # line 2
  if (length(setdiff(v, anc)) != 0) {
    anc_graph <- lapply(seq_len(d), function(i) {
      causal_subgraph(D[[i]], anc_s[[i]])
    })
    if (P$product | P$fraction | P$sum) {
      P$sumset <- union(setdiff(v, anc), P$sumset)
      P <- simplify_expression(P, NULL)
    } else {
      P$var <- anc
    }
    nxt <- trso(y, intersect(x, anc), P, J, domain, anc_graph, Z, topo, list(),
                y_district = y_district)
    tree$branch[[1]] <- nxt$tree
    tree$call$line <- 2
    tree$call$id <- nxt$tree$call$id
    tree$call$anc <- anc
    return(list(P = nxt$P, tree = tree))
  }
  
  # line 3
  D_x_overbar <- intervene_graph(D_causal, incoming = x)
  anc_xbar <- ancestors(y, observed_graph(D_x_overbar), topo[[1]])
  w <- setdiff(setdiff(v, x), anc_xbar)
  if (length(w) != 0) {
    nxt <- trso(y, union(x, w), P, J, domain, D, Z, topo, list(),
                y_district = y_district, g_district = g_district)
    tree$branch[[1]] <- nxt$tree
    tree$call$line <- 3
    tree$call$id <- nxt$tree$call$id
    tree$call$w <- w
    tree$call$anc.xbar <- anc_xbar
    return(list(P = nxt$P, tree = tree))
  }
  
  # line 4
  cc <- known_components(v[!(v %in% x)], y, y_district, topo[[1]])
  if (is.null(cc)) {
    D_remove_x <- causal_subgraph(D_causal, v[!(v %in% x)])
    cc <- c_components(D_remove_x, topo[[1]])
  }
  cc_len <- length(cc)
  if (cc_len > 1) {
    tree$call$line <- 4
    product_list <- vector(mode = "list", length = cc_len)
    nxt_list <- vector(mode = "list", length = cc_len)
    id_list <- logical(length = cc_len)
    for (i in 1:cc_len) {
      nxt_list[[i]] <- trso(cc[[i]], setdiff(v, cc[[i]]), P, J, domain, D, Z, topo, list(),
                            y_district = TRUE, g_district = g_district)
      product_list[[i]] <- nxt_list[[i]]$P
      tree$branch[[i]] <- nxt_list[[i]]$tree
      id_list[i] <- nxt_list[[i]]$tree$call$id
    }
    tree$call$id <- all(id_list)
    return(list(P = probability(sumset = setdiff(v, union(y, x)), product = TRUE, children = product_list), tree = tree))
  }
  
  # line 5
  else {
    
    # line 6
    E_tr <- list()
    if (length(J) == 0) {
      tree$call$line <- 6
      ind <- 0
      for (i in 2:length(D)) {
        # m-separation in D[[i]] without the edges into x is d-separation in
        # the graph with explicit latent vertices without those edges.
        D_xbar <- intervene_graph(D[[i]], incoming = x)
        if (wrap_dsep(D_xbar, s[[i]], y, x) & (length(intersect(Z[[i]], x)) > 0)) {
          P_new <- P
          P_new$domain <- i
          xcapz <- intersect(Z[[i]], x)
          D_remove_xcapz <- lapply(seq_len(d), function(k) {
            causal_subgraph(D[[k]], v_s[[k]][!(v_s[[k]] %in% xcapz)])
          })
          nxt <- trso(y, setdiff(x, Z[[i]]), P_new, xcapz, i, D_remove_xcapz, Z, topo, list(),
                      y_district = y_district)
          if (nxt$tree$call$id) {
            ind <- ind + 1
            tree$branch[[ind]] <- nxt$tree
            E_new <- nxt$P
            E_new <- activate_interventions(E_new, i, xcapz)
            E_tr[[ind]] <- E_new
          }
        }
      }
      
      # line 7
      if (length(E_tr) >= 1) {
        tree$root <- E_tr[[1]]
        tree$call$id <- TRUE
        return(list(P = E_tr[[1]], tree = tree))
      }
    }
    
    cc <- cc[[1]]
    if (g_district) {
      # The s-components of the other domains are needed only at line 10,
      # which is not reached when the causal diagram is a single component.
      cG <- list(v)
    } else {
      cG_s <- lapply(1:d, function(x) sc_components(D[[x]], topo[[x]]))
      cG <- cG_s[[1]]
    }
    
    # line 8
    if (!identical(cG[[1]], v)) {
      pos <- Position(function(x) identical(cc, x), cG, nomatch = 0)
      
      # line 9
      if (pos > 0) {
        ind <- which(v %in% cc)
        cc_len <- length(cc)
        product_list <- vector(mode = "list", length = cc_len)
        tree$call$line <- 9
        # Minimal conditioning sets (Tian and Pearl, 2003, Lemma 1).
        cond_sets <- tian_sets(D_causal, v, cc, topo[[1]])
        tree$call$czero <- cc
        for (i in 1:cc_len) {
          P_num <- P
          P_den <- P
          if (P$product) {
            P_num$sumset <- union(P_num$sumset, setdiff(v, v[0:ind[i]]))
            P_den$sumset <- union(P_den$sumset, setdiff(v, v[0:(ind[i]-1)]))
            P_prod <- simplify_expression(P_num, P_den)
          } else {
            P_prod <- P
            P_prod$var <- v[ind[i]]
            P_prod$cond <- cond_sets[[v[ind[i]]]]
          }
          product_list[[cc_len - i + 1]] <- P_prod
        }
        if (cc_len > 1) P_new <- probability(sumset = setdiff(cc, y), product = TRUE, children = product_list)
        else {
          P_new <- product_list[[1]]
          P_new$sumset <- union(P_new$sumset, setdiff(cc, y))
        }
        tree$root <- P_new
        tree$call$id <- TRUE
        return(list(P = P_new, tree = tree))
      }
      
      # line 10
      tree$call$czero <- cc
      cc_s <- lapply(cG_s, function(x) {
        x[[which(unlist(lapply(x, function(y) all(cc %in% y))))]]
      })
      cc <- cc_s[[1]]
      cc_len <- length(cc)
      product_list <- vector(mode = "list", length = cc_len)
      tree$call$line <- 10
      tree$call$c.prime <- cc
      ind <- which(v %in% cc)
      cond_sets <- tian_sets(D_causal, v, cc, topo[[1]])
      cc_graph <- lapply(seq_len(d), function(i) {
        causal_subgraph(D[[i]], cc_s[[i]])
      })
      Z_prime <- NULL
      s_cc <- lapply(1:d, function(x) intersect(s[[x]], cc_s[[x]]))
      if (length(J) != 0) {
        if (length(s_cc[[domain]]) == 0) Z_prime <- Z
        else {
          tree$call$line <- 10
          tree$call$czero <- cc
          tree$call$id <- FALSE
          tree$root <- P
          return(list(P = P, tree = tree))
        }
      } else {
        Z_prime <- vector(mode = "list", length = d)
      }
      if (cc_len > 1) {
        for (i in 1:cc_len) {
          if (P$product) {
            P_prod <- parse_joint(P, cc[i], cond_sets[[cc[i]]], v, topo)
            product_list[[cc_len - i + 1]] <- P_prod
          } else {
            P_prod <- P
            P_prod$var <- cc[i]
            P_prod$cond <- cond_sets[[cc[i]]]
            product_list[[cc_len - i + 1]] <- P_prod
          }
        }
        nxt <- trso(y, intersect(x, cc), probability(product = TRUE, children = product_list), J, domain, cc_graph, Z_prime, topo, list(),
                    y_district = y_district, g_district = TRUE)
        tree$branch[[1]] <- nxt$tree
        tree$call$id <- nxt$tree$call$id
        return(list(P = nxt$P, tree = tree))
      } else {
        # if (P$product) {
        #   P_prod <- parse_joint(P, cc, cond_sets[[cc]], v, topo)
        #   nxt <- trso(y, intersect(x, cc), P_prod, J, domain, cc_graph, Z_prime, topo, list(),
        #               y_district = y_district, g_district = TRUE)
        #   tree$branch[[1]] <- nxt$tree
        #   tree$call$id <- nxt$tree$call$id
        #   return(list(P = nxt$P, tree = tree))
        # } else {
        #   P_prod <- P
        #   P_prod$var <- cc
        #   P_prod$cond <- cond_sets[[cc]]
        #   nxt <- trso(y, intersect(x, cc), P_prod, J, domain, cc_graph, Z_prime, topo, list(),
        #               y_district = y_district, g_district = TRUE)
        #   tree$branch[[1]] <- nxt$tree
        #   tree$call$id <- nxt$tree$call$id
        #   return(list(P = nxt$P, tree = tree))
        # }
      }
      # line 11
    } else {
      tree$call$line <- 11
      tree$call$czero <- cc
      tree$call$id <- FALSE
      tree$root <- P
      return(list(P = P, tree = tree))
    }
  }
}
