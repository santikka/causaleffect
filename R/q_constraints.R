#' Verma constraints of a c-component
#'
#' Recursively derives the Verma constraints associated with the vertex
#' `node` and the c-component `s` that contains it, following Tian and Pearl
#' (2002): for each set `d` returned by `descendent_sets()`, compares the
#' c-factor of `s` summed over `d` with the c-factor of `s` without `d`, and
#' then repeats the search within the c-component of `node` in the remaining
#' subgraph. `G_unobs` and `topo_u` are the graph with explicit latent
#' vertices and its topological order. Returns `constraints` with the new
#' constraints appended, in the format described in [verma_constraints()].
#'
#' @noRd
q_constraints <- function(s, node, G, G_obs, G_unobs, topo, topo_u, constraints) {
  G_s <- causal_subgraph(G, s)
  v <- graph_nodes(G) %ts% topo
  G_s_obs <- observed_graph(G_s)
  desc_sets <- descendent_sets(node, s, G_s_obs, topo)
  e <- NULL
  if (length(desc_sets) > 0) {
    for (d in desc_sets) {
      s_d <- setdiff(s, d)
      s_pa <- parents(s, G_obs, topo)
      eff_d <- setdiff(s_pa, d)
      eff_s_d <- parents(s_d, G_obs, topo)
      prod <- probability()
      
      # C factor of the left hand side
      ind <- which(topo %in% s)
      s_len <- length(s)
      product_list <- vector(mode = "list", length = s_len)
      for (i in s_len:1) {
        prod$var <- s[i]
        prod$cond <- topo[0:(ind[i]-1)]
        product_list[[s_len - i + 1]] <- prod
      }
      q_factor <- probability(sumset = d, product = TRUE, children = product_list)
      q_factor_rhs <- NULL
      
      # C factor of the right hand side
      u <- latent_variables(G_unobs)
      u_pa <- NULL
      s_d_len <- length(s_d)
      product_list_rhs <- vector(mode = "list", length = s_d_len)
      for (i in s_d_len:1) {
        prod$var <- s_d[i]
        pa <- setdiff(parents(s_d[i], G_unobs, topo_u), s_d[i])
        cond_unobs <- intersect(u, pa)
        cond_obs <- setdiff(pa, cond_unobs)
        prod$cond <- c(cond_obs, cond_unobs)
        u_pa <- c(u_pa, cond_unobs)
        product_list_rhs[[s_d_len - i + 1]] <- prod
      }
      u_pa <- unique(u_pa)
      u_pa_len <- length(u_pa)
      prod <- probability()
      if (u_pa_len > 0) {
        for (i in u_pa_len:1) {
          prod$var <- u_pa[i]
          product_list_rhs[[s_d_len + u_pa_len - i + 1]] <- prod
        }
        q_factor_rhs <- probability(product = TRUE, sumset = u_pa, children = product_list_rhs)
      } else {
        # q_factor_rhs <- probability(product = TRUE, children = product_list_rhs)
      }
      rhs_text <- paste0("Q[\\{", paste0(s_d, collapse = ","), "\\}](", paste0(eff_s_d, collapse = ","), ")", collapse = "")
      
      eff_diff <- setdiff(eff_d, eff_s_d)
      if (length(eff_diff) > 0) {
        constraints <- c(constraints, list(list(
          "rhs.cfactor" = rhs_text,
          "rhs.expr" = get_expression(q_factor_rhs),
          "lhs.cfactor" = paste0("\\sum_{", paste0(d, collapse = ","), "}Q[\\{", paste0(s, collapse = ","), "\\}](",
                                 paste0(s_pa, collapse = ","), ")", collapse = ""),
          "lhs.expr" = get_expression(q_factor),
          "vars" = eff_diff
        )))
      }
      d_prime <- s_d
      G_d <- causal_subgraph(G_s, d_prime)
      v <- graph_nodes(G_d) %ts% topo
      cc_d <- c_components(G_d, topo)
      if (length(cc_d) > 1) e <- Find(function(x) node %in% x, cc_d)
      else e <- cc_d[[1]]
      
      # C factor of the left hand side
      
      q_d_factor <- probability(fraction = TRUE)
      q_d_factor$num <- q_factor
      q_factor$sumset <- union(q_factor$sumset, node) %ts% topo
      q_d_factor$den <- q_factor
      q_factor_lhs <- NULL
      
      # C factor of the right hand side
      u_pa <- NULL
      e_len <- length(e)
      product_list_rhs <- vector(mode = "list", length = e_len)
      for (i in e_len:1) {
        prod$var <- e[i]
        pa <- setdiff(parents(e[i], G_unobs, topo_u), e[i])
        cond_unobs <- intersect(u, pa)
        cond_obs <- setdiff(pa, cond_unobs)
        prod$cond <- c(cond_obs, cond_unobs)
        u_pa <- c(u_pa, cond_unobs)
        product_list_rhs[[e_len - i + 1]] <- prod
      }
      u_pa <- unique(u_pa)
      u_pa_len <- length(u_pa)
      prod <- probability()
      if (u_pa_len > 0) {
        for (i in u_pa_len:1) {
          prod$var <- u_pa[i]
          product_list_rhs[[e_len + u_pa_len - i + 1]] <- prod
        }
        q_factor_rhs <- probability(product = TRUE, sumset = u_pa, children = product_list_rhs)
      } else {
        # q_factor_rhs <- probability(product = TRUE, children = product_list_rhs)
      }
      
      eff_e <- parents(e, G_obs, topo)
      eff_diff <- setdiff(eff_s_d, eff_e)
      if (length(eff_diff) > 0) {
        constraints <- c(constraints, list(list(
          "rhs.cfactor" = paste0("Q[\\{", paste0(e, collapse = ","), "\\}](", paste0(eff_e, collapse = ","), ")", collapse = ""),
          "rhs.expr" = get_expression(q_factor_rhs),
          "lhs.cfactor" = paste0("\\frac{", rhs_text, "}{\\sum_{", node, "}", rhs_text, "}", collapse = ""),
          "lhs.expr" = get_expression(q_d_factor),
          "vars" = eff_diff
        )))
      }
      constraints <- c(constraints, q_constraints(e, node, G, G_obs, G_unobs, topo, topo_u, list()))
    }
  }
  return(constraints)
}
