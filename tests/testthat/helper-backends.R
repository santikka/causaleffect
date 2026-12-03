# Graph backends and graph formats for the tests.

# The backends available in this installation, in the order of preference:
# caugi, base R and igraph. The first one is the backend that the option
# causaleffect.backend = "auto" selects.
test_backends <- function() {
  c(
    if (backend_installed("caugi")) "caugi",
    "base",
    if (backend_installed("igraph")) "igraph"
  )
}

# Run `code` with the graph backend `backend`.
with_backend <- function(backend, code) {
  old <- options(causaleffect.backend = backend)
  on.exit(options(old), add = TRUE)
  code
}

# The ADMG `g` of random_admg() as a character string in the syntax of
# dosearch, with the edges `s_from` -> `s_to` of the selection variables
# `s_nodes`. The vertices are listed first, so that their order is that of
# `g$nodes`, as in admg_to_igraph().
admg_to_string <- function(g, s_from = character(0), s_to = character(0),
                           s_nodes = unique(s_from)) {
  paste(
    c(
      g$nodes,
      s_nodes,
      paste(g$from, "->", g$to, recycle0 = TRUE),
      paste(g$bi_from, "<->", g$bi_to, recycle0 = TRUE),
      paste(s_from, "->", s_to, recycle0 = TRUE)
    ),
    collapse = "\n"
  )
}

# The ADMG `g` as a caugi ADMG, with the edges `s_from` -> `s_to` of the
# selection variables `s_nodes`.
admg_to_caugi <- function(g, s_from = character(0), s_to = character(0),
                          s_nodes = unique(s_from)) {
  caugi::caugi(
    from = c(g$from, g$bi_from, s_from),
    edge = c(
      rep("-->", length(g$from)),
      rep("<->", length(g$bi_from)),
      rep("-->", length(s_from))
    ),
    to = c(g$to, g$bi_to, s_to),
    nodes = c(g$nodes, s_nodes),
    class = "ADMG",
    simple = FALSE
  )
}

# The formats in which the ADMG `g` can be given in this installation, as a
# named list of functions of `g` and the selection edges.
test_formats <- function() {
  out <- list(string = admg_to_string)
  if (requireNamespace("igraph", quietly = TRUE)) {
    out$igraph <- function(g, s_from = character(0), s_to = character(0),
                           s_nodes = unique(s_from)) {
      G <- admg_to_igraph(g)
      if (length(s_nodes) == 0L) {
        return(G)
      }
      G <- G + igraph::vertices(s_nodes, description = rep("S", length(s_nodes)))
      G + igraph::edges(as.vector(rbind(s_from, s_to)), description = NA)
    }
  }
  if (backend_installed("caugi")) {
    out$caugi <- admg_to_caugi
  }
  out
}
