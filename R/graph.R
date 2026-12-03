# Graph layer of the package.
#
# Every graph inside the package is an object of class `ce_graph`, a pure R
# list that holds the vertex names, the directed and bidirected edges and the
# role of each vertex. Input graphs (igraph, caugi or character strings in the
# syntax of dosearch) are converted to it once, at the entry points, and graphs
# returned in derivation steps are converted back to the format of the input.
#
# The queries whose cost grows with the graph (ancestors, descendants,
# connected vertices, c-components, separation, latent projection,
# topological order) are delegated to a backend: caugi if it is installed,
# otherwise base R. The option `causaleffect.backend` ("auto", "caugi",
# "base" or "igraph") selects a backend explicitly, and the igraph backend is
# used only when the option selects it. Every backend gives the same results,
# and the results never depend on the order of the edges, so the expressions
# are identical for every backend.
#
# All the code of the package that touches the representation of a graph, or
# calls caugi or igraph, is in this file.

# Backends ---------------------------------------------------------------

#' Installed backend packages
#'
#' Environment that caches whether each backend package is installed in a
#' usable version, so that the check is made once per session.
#'
#' @noRd
backend_state <- new.env(parent = emptyenv())

#' Test whether a backend package is installed
#'
#' Returns `TRUE` if the package `pkg` ("caugi" or "igraph") can be loaded,
#' for caugi in version 1.4.0 or later.
#'
#' @noRd
backend_installed <- function(pkg) {
  known <- backend_state[[pkg]]
  if (!is.null(known)) {
    return(known)
  }
  ok <- requireNamespace(pkg, quietly = TRUE)
  if (ok && pkg == "caugi") {
    ok <- utils::packageVersion("caugi") >= "1.4.0"
  }
  backend_state[[pkg]] <- ok
  ok
}

#' Select the graph backend
#'
#' Returns the backend for the graph computations: the value of the option
#' `causaleffect.backend` if it names one, and otherwise ("auto", the
#' default) "caugi" if caugi is installed and "base" if it is not. The order
#' of preference is caugi, base R and igraph. As base R is always available,
#' the igraph backend is used only when the option selects it, because base R
#' is faster than igraph for the graphs of typical causal models.
#'
#' @noRd
graph_backend <- function() {
  backend <- getOption("causaleffect.backend", "auto")
  choices <- c("auto", "caugi", "base", "igraph")
  if (!is.character(backend) || length(backend) != 1L || !(backend %in% choices)) {
    stop(
      "Option 'causaleffect.backend' must be one of ",
      "\"auto\", \"caugi\", \"base\" and \"igraph\".",
      call. = FALSE
    )
  }
  if (backend == "auto") {
    return(if (backend_installed("caugi")) "caugi" else "base")
  }
  if (backend != "base" && !backend_installed(backend)) {
    stop(
      "The package '", backend, "' selected by the option ",
      "'causaleffect.backend' is not installed.",
      call. = FALSE
    )
  }
  backend
}

# The internal structure -------------------------------------------------

#' Create an internal graph
#'
#' Returns an object of class `ce_graph`: a list with the vertex names
#' `nodes`, the directed edges `from` -> `to`, the bidirected edges
#' `bi_from` <-> `bi_to`, the `role` of each vertex ("" for an observed
#' variable, "S" for a selection variable and "U" for an explicit latent
#' variable), the `backend` of the queries and an environment `cache` for the
#' adjacency lists and the backend objects. The edges are given as vertex
#' names and are assumed to be unique; see [make_graph()].
#'
#' @noRd
new_graph <- function(
  nodes,
  from = character(0),
  to = character(0),
  bi_from = character(0),
  bi_to = character(0),
  role = NULL,
  backend = "base"
) {
  if (is.null(role)) {
    role <- rep("", length(nodes))
  }
  structure(
    list(
      nodes = nodes,
      from = from,
      to = to,
      bi_from = bi_from,
      bi_to = bi_to,
      role = role,
      backend = backend,
      cache = new.env(parent = emptyenv())
    ),
    class = "ce_graph"
  )
}

#' Create an internal graph from edge lists
#'
#' As [new_graph()], but removes duplicated directed edges and duplicated
#' bidirected edges (in either direction), keeping the first occurrence.
#'
#' @noRd
make_graph <- function(
  nodes,
  from = character(0),
  to = character(0),
  bi_from = character(0),
  bi_to = character(0),
  role = NULL,
  backend = "base"
) {
  keep <- !duplicated(paste(from, to, sep = "\r"))
  i <- match(bi_from, nodes)
  j <- match(bi_to, nodes)
  keep_bi <- !duplicated(paste(pmin(i, j), pmax(i, j)))
  new_graph(
    nodes,
    from[keep],
    to[keep],
    bi_from[keep_bi],
    bi_to[keep_bi],
    role,
    backend
  )
}

#' Test whether an object is an internal graph
#'
#' @noRd
is_ce_graph <- function(G) {
  inherits(G, "ce_graph")
}

#' Vertices of a graph
#'
#' Returns the names of the vertices of `G` in the order of the graph.
#'
#' @noRd
graph_nodes <- function(G) {
  G$nodes
}

#' Selection variables of a graph
#'
#' Returns the names of the selection variables (vertices with role "S") of
#' `G`.
#'
#' @noRd
selection_variables <- function(G) {
  G$nodes[G$role == "S"]
}

#' Latent variables of a graph
#'
#' Returns the names of the explicit latent vertices (role "U") that
#' [unobserved_graph()] adds to a graph.
#'
#' @noRd
latent_variables <- function(G) {
  G$nodes[G$role == "U"]
}

#' Directed edges of a graph
#'
#' Returns a list with the vectors `from` and `to` of the directed edges of
#' `G`.
#'
#' @noRd
directed_edges <- function(G) {
  list(from = G$from, to = G$to)
}

#' Cached value of a graph
#'
#' Returns the value stored in the cache of `G` under `key`, computing it with
#' `compute()` on the first call. The cache belongs to the graph object, and
#' every operation that changes a graph creates a new object.
#'
#' @noRd
graph_cache <- function(G, key, compute) {
  value <- G$cache[[key]]
  if (is.null(value)) {
    value <- compute()
    G$cache[[key]] <- value
  }
  value
}

#' Adjacency lists of a graph
#'
#' `parent_list()` and `child_list()` return the lists of the parents and
#' children of each vertex of `G` along its directed edges, named by the
#' vertices. `neighbor_list()` returns the neighbors along all edges, ignoring
#' their direction and type.
#'
#' @noRd
parent_list <- function(G) {
  graph_cache(G, "pa", function() {
    split(G$from, factor(G$to, levels = G$nodes))
  })
}

#' @rdname parent_list
#' @noRd
child_list <- function(G) {
  graph_cache(G, "ch", function() {
    split(G$to, factor(G$from, levels = G$nodes))
  })
}

#' @rdname parent_list
#' @noRd
neighbor_list <- function(G) {
  graph_cache(G, "nb", function() {
    a <- c(G$from, G$to, G$bi_from, G$bi_to)
    b <- c(G$to, G$from, G$bi_to, G$bi_from)
    split(b, factor(a, levels = G$nodes))
  })
}

#' Vertices reachable along an adjacency list
#'
#' Returns `start` and every vertex reachable from it in the adjacency list
#' `adj`, in breadth-first order.
#'
#' @noRd
reachable <- function(adj, start) {
  seen <- unique(start)
  frontier <- seen
  while (length(frontier) > 0L) {
    nxt <- unlist(adj[frontier], use.names = FALSE)
    nxt <- unique(nxt[!(nxt %in% seen)])
    seen <- c(seen, nxt)
    frontier <- nxt
  }
  seen
}

# Input ------------------------------------------------------------------

#' Convert and validate an input graph
#'
#' Converts the graph `G`, named `arg` in error messages, into the internal
#' structure. `G` can be an `igraph` graph in the syntax of the package, a
#' `caugi` DAG or ADMG, or a character string in the syntax of the dosearch
#' package (see [parse_graph_string()]). The vertices named in `selection`
#' that are in the graph are marked as selection variables, in addition to the
#' vertices of an `igraph` graph with `description = "S"`. Signals an error if
#' the vertex names are not unique and nonempty, if the graph has self-loops or
#' if its directed edges have a cycle.
#'
#' Returns a list with the internal `graph` and the `format` of the input, a
#' list with the `type` ("igraph", "caugi" or "string") and the `original`
#' igraph input (or `NULL`), which [export_graph()] uses for the graphs of the
#' derivation steps.
#'
#' @noRd
prepare_graph <- function(G, arg, selection = character(0),
                          backend = graph_backend()) {
  if (inherits(G, "igraph")) {
    graph <- graph_from_igraph(G, arg, backend)
    format <- list(type = "igraph", original = G)
  } else if (is_caugi_graph(G)) {
    graph <- graph_from_caugi(G, arg, backend)
    format <- list(type = "caugi", original = NULL)
  } else if (is.character(G) && !anyNA(G)) {
    graph <- parse_graph_string(G, arg, backend)
    format <- list(type = "string", original = NULL)
  } else {
    stop(
      "Argument '", arg, "' must be an igraph graph, a caugi graph or a ",
      "character string that describes a graph.",
      call. = FALSE
    )
  }
  if (length(selection) > 0L) {
    graph$role[graph$nodes %in% selection] <- "S"
  }
  if (is.null(kahn_order(graph$nodes, graph$from, graph$to))) {
    stop("Graph '", arg, "' is not a DAG.", call. = FALSE)
  }
  list(graph = graph, format = format)
}

#' Convert and validate the graph of a causal effect
#'
#' Converts the causal diagram `G` with [prepare_graph()] and returns a list
#' with the internal `graph`, the topological order `topo` of its vertices and
#' the `format` of the input.
#'
#' @noRd
prepare_causal_graph <- function(G, arg = "G") {
  input <- prepare_graph(G, arg)
  input$topo <- topological_order(input$graph)
  input
}

#' Convert and validate a list of graphs
#'
#' Converts each graph of the nonempty list `D`, named `arg`, with
#' [prepare_graph()], marking the vertices of `selection` as selection
#' variables in the graphs whose indices are in `marked`. Returns a list with
#' the internal `graphs` and their `formats`.
#'
#' @noRd
prepare_graph_list <- function(D, arg, selection = character(0),
                               marked = seq_along(D)) {
  if (!is.list(D) || inherits(D, "igraph") || length(D) == 0L) {
    stop(
      "Argument '", arg, "' must be a nonempty list of graphs.",
      call. = FALSE
    )
  }
  backend <- graph_backend()
  inputs <- lapply(seq_along(D), function(i) {
    sel <- if (i %in% marked) selection else character(0)
    prepare_graph(D[[i]], paste0(arg, "[[", i, "]]"), sel, backend)
  })
  list(
    graphs = lapply(inputs, "[[", "graph"),
    formats = lapply(inputs, "[[", "format")
  )
}

#' Check vertex names
#'
#' Signals an error unless `v`, the vertex names of the graph named `arg`,
#' are unique and nonempty.
#'
#' @noRd
check_vertex_names <- function(v, arg) {
  if (is.null(v) || anyNA(v) || any(v == "") || anyDuplicated(v) > 0L) {
    stop(
      "Graph '", arg, "' must have unique, nonempty vertex names.",
      call. = FALSE
    )
  }
  invisible(TRUE)
}

#' Convert an igraph graph
#'
#' Converts the `igraph` graph `G` in the syntax of the package: each pair of
#' reciprocal edges with `description = "U"` is a bidirected edge, the other
#' edges are directed, and the vertices with `description = "S"` are
#' selection variables. The bidirected edges are kept in the order of their
#' copies that point to the earlier vertex, which names the latent vertices of
#' [unobserved_graph()] as in earlier versions.
#'
#' @noRd
graph_from_igraph <- function(G, arg, backend) {
  v <- igraph::V(G)$name
  if (igraph::vcount(G) == 0L) {
    v <- character(0)
  }
  check_vertex_names(v, arg)
  v <- as.character(v)
  if (!igraph::is_directed(G)) {
    stop("Graph '", arg, "' must be directed.", call. = FALSE)
  }
  ends <- igraph::ends(G, igraph::E(G), names = FALSE)
  if (any(ends[, 1] == ends[, 2])) {
    stop("Graph '", arg, "' cannot contain self-loops.", call. = FALSE)
  }
  unobserved <- igraph::edge_attr(G, "description") %in% "U"
  if (length(unobserved) == 0L) {
    unobserved <- rep(FALSE, nrow(ends))
  }
  u <- ends[unobserved, , drop = FALSE]
  if (!all(paste(u[, 1], u[, 2]) %in% paste(u[, 2], u[, 1]))) {
    stop(
      "Bidirected edges in '", arg,
      "' must be reciprocal edges with description 'U'.",
      call. = FALSE
    )
  }
  directed <- ends[!unobserved, , drop = FALSE]
  bidirected <- u[u[, 1] > u[, 2], , drop = FALSE]
  role <- rep("", length(v))
  role[igraph::vertex_attr(G, "description") %in% "S"] <- "S"
  make_graph(
    v,
    v[directed[, 1]],
    v[directed[, 2]],
    v[bidirected[, 1]],
    v[bidirected[, 2]],
    role,
    backend
  )
}

#' Test whether an object is a caugi graph
#'
#' @noRd
is_caugi_graph <- function(G) {
  any(grepl("caugi", class(G), fixed = TRUE)) &&
    requireNamespace("caugi", quietly = TRUE) &&
    caugi::is_caugi(G)
}

#' Convert a caugi graph
#'
#' Converts the `caugi` DAG or ADMG `G`. Its `-->` edges are directed and its
#' `<->` edges bidirected.
#'
#' @noRd
graph_from_caugi <- function(G, arg, backend) {
  if (!caugi::is_admg(G, force_check = TRUE)) {
    stop("Graph '", arg, "' must be a caugi DAG or ADMG.", call. = FALSE)
  }
  v <- as.character(caugi::nodes(G)$name)
  check_vertex_names(v, arg)
  e <- as.data.frame(caugi::edges(G))
  directed <- e$edge == "-->"
  bidirected <- e$edge == "<->"
  make_graph(
    v,
    as.character(e$from[directed]),
    as.character(e$to[directed]),
    as.character(e$from[bidirected]),
    as.character(e$to[bidirected]),
    backend = backend
  )
}

#' Parse a graph in the syntax of dosearch
#'
#' Parses the character vector `x`, named `arg`, in which each element or
#' line (or each part separated by a semicolon) is a directed edge `X -> Y`, a
#' bidirected edge `X <-> Y` or `X -- Y`, or a single vertex name for a vertex
#' without edges. Whitespace around names and empty lines are ignored, and
#' vertex names cannot contain whitespace. The vertices are ordered by their
#' first appearance.
#'
#' @noRd
parse_graph_string <- function(x, arg, backend = "base") {
  parts <- trimws(unlist(strsplit(x, "[\n;]")))
  parts <- parts[nzchar(parts)]
  m <- regmatches(
    parts,
    regexec("^(.+?)\\s*(<->|->|--)\\s*(.+)$", parts, perl = TRUE)
  )
  is_edge <- lengths(m) == 4L
  lhs <- parts
  rhs <- rep(NA_character_, length(parts))
  type <- rep(NA_character_, length(parts))
  lhs[is_edge] <- vapply(m[is_edge], "[[", character(1), 2L)
  type[is_edge] <- vapply(m[is_edge], "[[", character(1), 3L)
  rhs[is_edge] <- vapply(m[is_edge], "[[", character(1), 4L)
  pattern <- "\\s|->|<-|--"
  invalid <- grepl(pattern, lhs) | (is_edge & grepl(pattern, rhs))
  if (any(invalid)) {
    stop(
      "Graph '", arg, "' has an invalid edge or vertex: '",
      parts[which(invalid)[1]], "'. Use 'X -> Y' for directed edges and ",
      "'X <-> Y' or 'X -- Y' for bidirected edges.",
      call. = FALSE
    )
  }
  nodes <- as.vector(rbind(lhs, rhs))
  nodes <- unique(nodes[!is.na(nodes)])
  if (any(lhs[is_edge] == rhs[is_edge])) {
    stop("Graph '", arg, "' cannot contain self-loops.", call. = FALSE)
  }
  directed <- is_edge & type == "->"
  bidirected <- is_edge & type != "->"
  make_graph(
    nodes,
    lhs[directed],
    rhs[directed],
    lhs[bidirected],
    rhs[bidirected],
    backend = backend
  )
}

#' Names of selection variables
#'
#' Checks the argument `selection` of the transportability and recovery
#' functions and returns it as a character vector. A single string can list
#' the names separated by commas, as in dosearch.
#'
#' @noRd
selection_names <- function(selection) {
  if (is.null(selection)) {
    return(character(0))
  }
  if (!is.character(selection) || anyNA(selection)) {
    stop(
      "Argument 'selection' must be a character vector of variable names.",
      call. = FALSE
    )
  }
  selection <- trimws(unlist(strsplit(selection, ",", fixed = TRUE)))
  selection[nzchar(selection)]
}

# Output -----------------------------------------------------------------

#' Convert a graph into the format of an input
#'
#' Converts the internal graph `G` into the format described by `format` (see
#' [prepare_graph()]): an `igraph` graph in the syntax of the package (see
#' [legacy_graph()]), a `caugi` ADMG, or a character string in the syntax of
#' dosearch.
#'
#' @noRd
export_graph <- function(G, format) {
  switch(
    format$type,
    igraph = legacy_graph(G, format$original),
    caugi = caugi_graph(G),
    string = graph_to_string(G)
  )
}

#' Convert the graphs of a derivation tree
#'
#' Recursively replaces the internal graphs in the element `call$G` of the
#' nodes of the derivation tree `tree` with graphs in the format `format`, or,
#' when `formats` is given, in the format of the domain of each call
#' (`formats[[call$S + 1]]`), as in the trees of the transportability
#' algorithms.
#'
#' @noRd
export_steps <- function(tree, format = NULL, formats = NULL) {
  if (is_ce_graph(tree$call$G)) {
    f <- if (is.null(formats)) format else formats[[tree$call$S + 1]]
    tree$call$G <- export_graph(tree$call$G, f)
  }
  if (length(tree$branch) > 0L) {
    tree$branch <- lapply(
      tree$branch,
      export_steps,
      format = format,
      formats = formats
    )
  }
  tree
}

#' Write a graph in the syntax of dosearch
#'
#' Returns a single string with one line for each edge of `G` (`X -> Y` or
#' `X <-> Y`) and for each vertex without edges.
#'
#' @noRd
graph_to_string <- function(G) {
  isolated <- setdiff(G$nodes, c(G$from, G$to, G$bi_from, G$bi_to))
  lines <- c(
    paste(G$from, "->", G$to, recycle0 = TRUE),
    paste(G$bi_from, "<->", G$bi_to, recycle0 = TRUE),
    isolated
  )
  paste(lines, collapse = "\n")
}

#' Convert a graph into a caugi ADMG
#'
#' @noRd
caugi_graph <- function(G) {
  n_dir <- length(G$from)
  n_bi <- length(G$bi_from)
  caugi::caugi(
    from = c(G$from, G$bi_from),
    edge = c(rep("-->", n_dir), rep("<->", n_bi)),
    to = c(G$to, G$bi_to),
    nodes = G$nodes,
    class = "ADMG",
    simple = FALSE
  )
}

#' Convert a graph into the igraph syntax of the package
#'
#' Converts the internal graph `G` into an `igraph` graph in which each
#' bidirected edge is a pair of reciprocal edges with `description = "U"` and
#' each selection variable has `description = "S"`. When the `original`
#' `igraph` input is given, its graph, vertex and edge attributes are copied
#' to the matching vertices and edges of the result.
#'
#' @noRd
legacy_graph <- function(G, original = NULL) {
  v <- G$nodes
  n_bi <- length(G$bi_from)
  edges <- data.frame(
    from = c(G$from, G$bi_from, G$bi_to),
    to = c(G$to, G$bi_to, G$bi_from),
    description = c(rep(NA_character_, length(G$from)), rep("U", 2L * n_bi))
  )
  out <- igraph::graph_from_data_frame(edges, directed = TRUE, vertices = v)
  if (!is.null(original)) {
    for (name in igraph::graph_attr_names(original)) {
      out <- igraph::set_graph_attr(
        out,
        name,
        value = igraph::graph_attr(original, name)
      )
    }
    vertex_index <- match(v, igraph::V(original)$name)
    for (name in setdiff(igraph::vertex_attr_names(original), "name")) {
      out <- igraph::set_vertex_attr(
        out,
        name,
        value = igraph::vertex_attr(original, name)[vertex_index]
      )
    }
    old_ends <- igraph::ends(original, igraph::E(original), names = FALSE)
    old_u <- igraph::edge_attr(original, "description") %in% "U"
    if (length(old_u) == 0L) {
      old_u <- rep(FALSE, nrow(old_ends))
    }
    old_key <- paste(old_ends[, 1], old_ends[, 2], old_u)
    new_key <- paste(
      match(edges$from, igraph::V(original)$name),
      match(edges$to, igraph::V(original)$name),
      edges$description %in% "U"
    )
    edge_index <- match(new_key, old_key)
    for (name in igraph::edge_attr_names(original)) {
      value <- igraph::edge_attr(original, name)[edge_index]
      if (name == "description") {
        value <- as.character(value)
        value[is.na(edge_index)] <- edges$description[is.na(edge_index)]
      }
      out <- igraph::set_edge_attr(out, name, value = value)
    }
  }
  selected <- G$role == "S"
  if (any(selected)) {
    description <- igraph::vertex_attr(out, "description")
    if (is.null(description)) {
      description <- rep(NA_character_, length(v))
    }
    description[selected] <- "S"
    out <- igraph::set_vertex_attr(out, "description", value = description)
  }
  out
}

# Structural operations --------------------------------------------------

#' Induced subgraph
#'
#' Returns the subgraph of `G` induced by `nodes`, keeping the vertices in
#' the order of `G`.
#'
#' @noRd
causal_subgraph <- function(G, nodes) {
  keep <- G$nodes %in% nodes
  v <- G$nodes[keep]
  d <- G$from %in% v & G$to %in% v
  b <- G$bi_from %in% v & G$bi_to %in% v
  new_graph(
    v,
    G$from[d],
    G$to[d],
    G$bi_from[b],
    G$bi_to[b],
    G$role[keep],
    G$backend
  )
}

#' Remove edges to represent an intervention
#'
#' Returns `G` with the edges into the vertices of `incoming` (directed and
#' bidirected) and the directed edges out of the vertices of `outgoing`
#' removed, that is, the graphs \eqn{G_{\overline{X}}},
#' \eqn{G_{\underline{Z}}} and their combinations used in the rules of
#' do-calculus.
#'
#' @noRd
intervene_graph <- function(G, incoming = character(0),
                            outgoing = character(0)) {
  d <- !(G$to %in% incoming | G$from %in% outgoing)
  b <- !(G$bi_from %in% incoming | G$bi_to %in% incoming)
  if (all(d) && all(b)) {
    return(G)
  }
  new_graph(
    G$nodes,
    G$from[d],
    G$to[d],
    G$bi_from[b],
    G$bi_to[b],
    G$role,
    G$backend
  )
}

#' Observed part of a graph
#'
#' Returns `G` without its bidirected edges.
#'
#' @noRd
observed_graph <- function(G) {
  if (length(G$bi_from) == 0L) {
    return(G)
  }
  new_graph(G$nodes, G$from, G$to, role = G$role, backend = G$backend)
}

#' Graph with explicit latent vertices
#'
#' Returns `G` with each bidirected edge replaced by a new latent vertex
#' (named `u_{1}`, `u_{2}`, ..., with role "U") that is a parent of both
#' endpoints. d-separation in this DAG corresponds to m-separation in `G`.
#'
#' @noRd
unobserved_graph <- function(G) {
  k <- length(G$bi_from)
  if (k == 0L) {
    return(G)
  }
  u <- paste0("u_{", seq_len(k), "}")
  new_graph(
    c(G$nodes, u),
    c(G$from, u, u),
    c(G$to, G$bi_from, G$bi_to),
    role = c(G$role, rep("U", k)),
    backend = G$backend
  )
}

#' Add a selection variable
#'
#' Returns `G` with a new selection variable `s` and a directed edge from it
#' to each vertex of `targets`.
#'
#' @noRd
add_selection_variable <- function(G, s, targets) {
  new_graph(
    c(G$nodes, s),
    c(G$from, rep(s, length(targets))),
    c(G$to, targets),
    G$bi_from,
    G$bi_to,
    c(G$role, "S"),
    G$backend
  )
}

#' Add directed edges
#'
#' Returns `G` with the directed edges `from` -> `to` added. Duplicated edges
#' and self-loops are kept, so that [is_acyclic()] detects the cycles they
#' create.
#'
#' @noRd
add_directed_edges <- function(G, from, to) {
  new_graph(
    G$nodes,
    c(G$from, from),
    c(G$to, to),
    G$bi_from,
    G$bi_to,
    G$role,
    G$backend
  )
}

# Backend objects --------------------------------------------------------

#' caugi object of a graph
#'
#' Returns the `caugi` ADMG of `G`, built once and cached.
#'
#' @noRd
native_caugi <- function(G) {
  graph_cache(G, "caugi", function() caugi_graph(G))
}

#' igraph objects of a graph
#'
#' Returns an `igraph` graph with the vertices of `G` and, for `type =
#' "directed"`, its directed edges, for `type = "skeleton"`, all its edges
#' without direction, and for `type = "bidirected"`, its bidirected edges
#' without direction. The graphs are built once and cached.
#'
#' @noRd
native_igraph <- function(G, type) {
  graph_cache(G, paste0("igraph_", type), function() {
    from <- switch(
      type,
      directed = G$from,
      skeleton = c(G$from, G$bi_from),
      bidirected = G$bi_from
    )
    to <- switch(
      type,
      directed = G$to,
      skeleton = c(G$to, G$bi_to),
      bidirected = G$bi_to
    )
    g <- igraph::make_empty_graph(
      n = length(G$nodes),
      directed = identical(type, "directed")
    )
    edges <- as.vector(rbind(match(from, G$nodes), match(to, G$nodes)))
    if (length(edges) > 0L) {
      g <- igraph::add_edges(g, edges)
    }
    igraph::set_vertex_attr(g, "name", value = G$nodes)
  })
}

# Queries ----------------------------------------------------------------

#' Neighborhoods of vertices
#'
#' `ancestors()`, `descendants()`, `parents()` and `children()` return the
#' vertices of `node` together with their ancestors, descendants, parents or
#' children along the directed edges of `G`, sorted by the topological order
#' `topo`. `ancestors_unsrt()` returns the ancestors without sorting.
#' Ancestors and descendants are computed by the backend of `G`; parents and
#' children are read from the adjacency lists.
#'
#' @noRd
ancestors <- function(node, G, topo) {
  ancestors_unsrt(node, G) %ts% topo
}

#' @rdname ancestors
#' @noRd
ancestors_unsrt <- function(node, G) {
  if (length(node) == 0L) {
    return(character(0))
  }
  switch(
    G$backend,
    caugi = unique(c(
      node,
      unlist(
        caugi::ancestors(native_caugi(G), nodes = node, open = FALSE),
        use.names = FALSE
      )
    )),
    igraph = igraph_reach(G, node, "in"),
    reachable(parent_list(G), node)
  )
}

#' @rdname ancestors
#' @noRd
descendants <- function(node, G, topo) {
  if (length(node) == 0L) {
    return(character(0))
  }
  de <- switch(
    G$backend,
    caugi = unique(c(
      node,
      unlist(
        caugi::descendants(native_caugi(G), nodes = node, open = FALSE),
        use.names = FALSE
      )
    )),
    igraph = igraph_reach(G, node, "out"),
    reachable(child_list(G), node)
  )
  de %ts% topo
}

#' @rdname ancestors
#' @noRd
parents <- function(node, G, topo) {
  unique(c(node, unlist(parent_list(G)[node], use.names = FALSE))) %ts% topo
}

#' @rdname ancestors
#' @noRd
children <- function(node, G, topo) {
  unique(c(node, unlist(child_list(G)[node], use.names = FALSE))) %ts% topo
}

#' Reachable vertices in igraph
#'
#' Returns `node` and the vertices reachable from it in the cached `igraph`
#' graph of `G` of the given `type`, following the edges in the direction
#' `mode`.
#'
#' @noRd
igraph_reach <- function(G, node, mode, type = "directed") {
  g <- native_igraph(G, type)
  reached <- igraph::neighborhood(
    g,
    order = length(G$nodes),
    nodes = node,
    mode = mode
  )
  unique(c(node, G$nodes[unlist(reached)]))
}

#' Vertices connected to a set
#'
#' Returns the vertices of `G` connected to the vertices of `y` by a path of
#' edges of any type and direction, including `y`, sorted by `topo`.
#'
#' @noRd
connected <- function(y, G, topo) {
  if (length(y) == 0L) {
    return(character(0))
  }
  co <- switch(
    G$backend,
    caugi = {
      skeleton <- graph_cache(G, "caugi_skeleton", function() {
        pairs <- unique(data.frame(
          from = pmin(c(G$from, G$bi_from), c(G$to, G$bi_to)),
          to = pmax(c(G$from, G$bi_from), c(G$to, G$bi_to))
        ))
        caugi::caugi(
          from = pairs$from,
          edge = rep("---", nrow(pairs)),
          to = pairs$to,
          nodes = G$nodes,
          class = "PDAG"
        )
      })
      unique(c(
        y,
        as.character(unlist(
          caugi::anteriors(skeleton, nodes = y, open = FALSE),
          use.names = FALSE
        ))
      ))
    },
    igraph = igraph_reach(G, y, "all", "skeleton"),
    reachable(neighbor_list(G), y)
  )
  co %ts% topo
}

# Topological order ------------------------------------------------------

#' Topological order of a graph
#'
#' Returns the vertices of `G` in a topological order of its directed edges.
#' The order is that of `igraph::topo_sort()`: Kahn's algorithm that starts
#' from the vertices without parents in the order of `G` and processes the
#' children of each vertex in the order of `G`. The igraph backend calls
#' `igraph::topo_sort()`, and the others use [kahn_order()], so that the order,
#' and with it the expressions, are the same for every backend.
#'
#' @noRd
topological_order <- function(G) {
  if (identical(G$backend, "igraph")) {
    g <- native_igraph(G, "directed")
    return(G$nodes[as.vector(igraph::topo_sort(g, mode = "out"))])
  }
  kahn_order(G$nodes, G$from, G$to)
}

#' Kahn's algorithm
#'
#' Returns the vertices `nodes` in the topological order of the directed
#' edges `from` -> `to` described in [topological_order()], or `NULL` if the
#' edges have a cycle (a self-loop included).
#'
#' @noRd
kahn_order <- function(nodes, from, to) {
  n <- length(nodes)
  f <- match(from, nodes)
  t <- match(to, nodes)
  indegree <- tabulate(t, nbins = n)
  out <- lapply(split(t, factor(f, levels = seq_len(n))), sort)
  queue <- integer(n)
  queue_len <- 0L
  for (i in which(indegree == 0L)) {
    queue_len <- queue_len + 1L
    queue[queue_len] <- i
  }
  head <- 1L
  while (head <= queue_len) {
    node <- queue[head]
    head <- head + 1L
    for (child in out[[node]]) {
      indegree[child] <- indegree[child] - 1L
      if (indegree[child] == 0L) {
        queue_len <- queue_len + 1L
        queue[queue_len] <- child
      }
    }
  }
  if (queue_len < n) {
    return(NULL)
  }
  nodes[queue]
}

#' Test whether the directed edges of a graph are acyclic
#'
#' @noRd
is_acyclic <- function(G) {
  if (identical(G$backend, "igraph")) {
    return(igraph::is_dag(native_igraph(G, "directed")))
  }
  !is.null(kahn_order(G$nodes, G$from, G$to))
}

# C-components -----------------------------------------------------------

#' C-components of a graph
#'
#' Returns the c-components of `G`, the sets of vertices connected by
#' bidirected edges, each sorted by `topo`. The components are ordered by the
#' sum of the positions of their vertices in `topo`, in decreasing order, and
#' ties by their first vertex in `G`.
#'
#' @noRd
c_components <- function(G, topo) {
  groups <- switch(
    G$backend,
    caugi = caugi::districts(native_caugi(G)),
    igraph = {
      membership <- igraph::components(native_igraph(G, "bidirected"))$membership
      unname(split(G$nodes, membership))
    },
    edge_components(G$nodes, G$bi_from, G$bi_to)
  )
  order_components(groups, G$nodes, topo)
}

#' S-components of a selection diagram
#'
#' Returns the components of the selection diagram `D` along its bidirected
#' edges and the edges out of its selection variables, ordered as in
#' [c_components()].
#'
#' @noRd
sc_components <- function(D, topo) {
  s_edge <- D$from %in% selection_variables(D)
  a <- c(D$bi_from, D$from[s_edge])
  b <- c(D$bi_to, D$to[s_edge])
  groups <- switch(
    D$backend,
    caugi = {
      cg <- graph_cache(D, "caugi_sc", function() {
        caugi::caugi(
          from = a,
          edge = rep("<->", length(a)),
          to = b,
          nodes = D$nodes,
          class = "ADMG",
          simple = FALSE
        )
      })
      caugi::districts(cg)
    },
    igraph = {
      g <- graph_cache(D, "igraph_sc", function() {
        g <- igraph::make_empty_graph(n = length(D$nodes), directed = FALSE)
        edges <- as.vector(rbind(match(a, D$nodes), match(b, D$nodes)))
        if (length(edges) > 0L) {
          g <- igraph::add_edges(g, edges)
        }
        g
      })
      unname(split(D$nodes, igraph::components(g)$membership))
    },
    edge_components(D$nodes, a, b)
  )
  order_components(groups, D$nodes, topo)
}

#' Connected components of edges
#'
#' Returns the connected components of the undirected graph with the vertices
#' `nodes` and the edges `a` -- `b`, ordered by their first vertex.
#'
#' @noRd
edge_components <- function(nodes, a, b) {
  adj <- split(c(b, a), factor(c(a, b), levels = nodes))
  component <- integer(length(nodes))
  names(component) <- nodes
  k <- 0L
  for (i in seq_along(nodes)) {
    if (component[i] == 0L) {
      k <- k + 1L
      component[reachable(adj, nodes[i])] <- k
    }
  }
  unname(split(nodes, component))
}

#' Order components
#'
#' Sorts each component of `groups` by `topo` and orders the components as
#' described in [c_components()].
#'
#' @noRd
order_components <- function(groups, nodes, topo) {
  groups <- lapply(groups, function(x) as.character(x) %ts% topo)
  first <- vapply(groups, function(x) min(match(x, nodes)), numeric(1))
  groups <- groups[order(first)]
  rank <- vapply(groups, function(x) sum(which(topo %in% x)), numeric(1))
  groups[order(rank, decreasing = TRUE)]
}

#' C-components known without computation
#'
#' Returns the c-components of the subgraph induced by `rest` when they are
#' known: a single vertex, or `y` when `y_district = TRUE` tells that `y` is
#' a single c-component and `rest` equals `y`. Otherwise returns `NULL`.
#'
#' @noRd
known_components <- function(rest, y, y_district, topo) {
  if (length(rest) == 1 || (y_district && setequal(rest, y))) {
    return(list(rest %ts% topo))
  }
  NULL
}

#' Conditioning sets of Tian factors
#'
#' Returns a list, named by the vertices of `s`, of the sets
#' \eqn{C_i = Pa(T_i) \setminus \{V_i\}}, where \eqn{T_i} is the c-component
#' of \eqn{V_i} in the subgraph of `G` induced by the vertices of `v` up to
#' \eqn{V_i} in the topological order `topo`, and \eqn{Pa(T_i)} consists of
#' \eqn{T_i} and the parents of its members. By Lemma 1 of Tian and Pearl
#' (2003), \eqn{P(v_i \mid v^{(i-1)}) = P(v_i \mid C_i)} for a distribution
#' that factorizes according to `G`, and by their Lemma 4 the factor
#' \eqn{Q[V^{(i)}] / Q[V^{(i-1)}]} of a c-factor \eqn{Q} of `G` is a function
#' of \eqn{V_i} and \eqn{C_i} only. The sets are minimal under faithfulness.
#' The c-components of the prefixes are built incrementally with a union-find
#' over the bidirected edges.
#'
#' @noRd
tian_sets <- function(G, v, s, topo) {
  v <- v %ts% topo
  component <- seq_along(v)
  names(component) <- v
  added <- character(0)
  out <- list()
  for (vi in v) {
    added <- c(added, vi)
    neighbors <- c(G$bi_to[G$bi_from == vi], G$bi_from[G$bi_to == vi])
    for (w in intersect(neighbors, added)) {
      old <- component[[w]]
      component[component == old] <- component[[vi]]
    }
    if (vi %in% s) {
      t_i <- added[component[added] == component[[vi]]]
      pa <- G$from[G$to %in% t_i]
      out[[vi]] <- setdiff(union(t_i, pa), vi) %ts% topo
    }
  }
  out
}

# Separation -------------------------------------------------------------

#' Test separation with special cases
#'
#' Returns `TRUE` if `x` is m-separated from `y` given `z` in `G`. Identical
#' sets are never separated, and an empty `x` or `y` is always separated.
#'
#' @noRd
wrap_dsep <- function(G, x, y, z) {
  if (identical(x, y)) {
    return(FALSE)
  }
  if (length(x) == 0 || length(y) == 0) {
    return(TRUE)
  }
  m_separated(G, x, y, z)
}

#' m-separation
#'
#' Returns `TRUE` if `x` and `y` are m-separated given `z` in `G`, and
#' `FALSE` if they share a vertex. Vertices of `z` are removed from `x` and
#' `y`, and a set that becomes empty is separated. The caugi backend calls
#' `caugi::m_separated()`; the others use [m_separated_base()].
#'
#' @noRd
m_separated <- function(G, x, y, z) {
  if (length(intersect(x, y)) > 0L) {
    return(FALSE)
  }
  x <- setdiff(x, z)
  y <- setdiff(y, z)
  if (length(x) == 0L || length(y) == 0L) {
    return(TRUE)
  }
  if (identical(G$backend, "caugi")) {
    if (length(z) == 0L) {
      z <- NULL
    }
    return(caugi::m_separated(native_caugi(G), X = x, Y = y, Z = z))
  }
  m_separated_base(G, x, y, z)
}

#' m-separation in base R
#'
#' Tests m-separation of the nonempty, disjoint sets `x` and `y` given `z`
#' (disjoint from both) with the moral graph criterion of Lauritzen et al.
#' (1990): each bidirected edge between ancestors of \eqn{x \cup y \cup z}
#' becomes a latent parent of its endpoints, the subgraph induced by the
#' ancestors is moralized, and `x` and `y` are separated if no path joins
#' them after `z` is removed. A bidirected edge with only one endpoint among
#' the ancestors adds no path between the other vertices and is ignored.
#'
#' @noRd
m_separated_base <- function(G, x, y, z) {
  an <- reachable(parent_list(G), c(x, y, z))
  d <- G$from %in% an & G$to %in% an
  b <- G$bi_from %in% an & G$bi_to %in% an
  k <- sum(b)
  n <- length(an) + k
  latent <- length(an) + seq_len(k)
  pa <- c(match(G$from[d], an), latent, latent)
  ch <- c(match(G$to[d], an), match(G$bi_from[b], an), match(G$bi_to[b], an))
  adj <- matrix(FALSE, n, n)
  adj[cbind(pa, ch)] <- TRUE
  adj[cbind(ch, pa)] <- TRUE
  for (child in unique(ch)) {
    p <- pa[ch == child]
    if (length(p) > 1L) {
      adj[p, p] <- TRUE
    }
  }
  blocked <- match(z, an)
  blocked <- blocked[!is.na(blocked)]
  adj[blocked, ] <- FALSE
  adj[, blocked] <- FALSE
  target <- match(y, an)
  reached <- logical(n)
  frontier <- match(x, an)
  reached[frontier] <- TRUE
  while (length(frontier) > 0L) {
    nxt <- which(colSums(adj[frontier, , drop = FALSE]) > 0 & !reached)
    reached[nxt] <- TRUE
    if (any(reached[target])) {
      return(FALSE)
    }
    frontier <- nxt
  }
  TRUE
}

# Latent projection ------------------------------------------------------

#' Latent projection of a graph
#'
#' Returns the latent projection of `G` onto its vertices other than `l`. The
#' caugi backend expands the bidirected edges into latent vertices and calls
#' `caugi::latent_project()`. The others remove each vertex of `l` in turn: a
#' directed path through it becomes a directed edge, and a pair of its
#' children, or a child and a vertex joined to it by a bidirected edge,
#' becomes a bidirected edge.
#'
#' @noRd
latent_projection <- function(G, l) {
  l <- intersect(l, G$nodes)
  if (length(l) == 0L) {
    return(G)
  }
  if (identical(G$backend, "caugi")) {
    return(caugi_projection(G, l))
  }
  from <- G$from
  to <- G$to
  bi_from <- G$bi_from
  bi_to <- G$bi_to
  for (li in l) {
    pa <- from[to == li]
    ch <- to[from == li]
    bi <- setdiff(c(bi_to[bi_from == li], bi_from[bi_to == li]), ch)
    new_dir <- expand.grid(from = pa, to = ch, stringsAsFactors = FALSE)
    new_bi <- expand.grid(from = bi, to = ch, stringsAsFactors = FALSE)
    if (length(ch) > 1L) {
      pairs <- utils::combn(ch, 2L)
      new_bi <- rbind(new_bi, data.frame(from = pairs[1, ], to = pairs[2, ]))
    }
    keep <- from != li & to != li
    keep_bi <- bi_from != li & bi_to != li
    from <- c(from[keep], new_dir$from)
    to <- c(to[keep], new_dir$to)
    bi_from <- c(bi_from[keep_bi], new_bi$from)
    bi_to <- c(bi_to[keep_bi], new_bi$to)
  }
  keep <- !(G$nodes %in% l)
  make_graph(
    G$nodes[keep],
    from,
    to,
    bi_from,
    bi_to,
    G$role[keep],
    G$backend
  )
}

#' Latent projection with caugi
#'
#' Returns the latent projection of `G` onto its vertices other than `l`,
#' computed by `caugi::latent_project()`, which requires a DAG: each
#' bidirected edge is first replaced by a latent parent of its endpoints.
#'
#' @noRd
caugi_projection <- function(G, l) {
  k <- length(G$bi_from)
  latent <- utils::tail(make.unique(c(G$nodes, rep(".latent", k))), k)
  dag <- caugi::caugi(
    from = c(G$from, latent, latent),
    edge = rep("-->", length(G$from) + 2L * k),
    to = c(G$to, G$bi_from, G$bi_to),
    nodes = c(G$nodes, latent),
    class = "DAG"
  )
  projected <- caugi::latent_project(dag, c(l, latent))
  e <- as.data.frame(caugi::edges(projected))
  directed <- e$edge == "-->"
  bidirected <- e$edge == "<->"
  keep <- !(G$nodes %in% l)
  make_graph(
    G$nodes[keep],
    as.character(e$from[directed]),
    as.character(e$to[directed]),
    as.character(e$from[bidirected]),
    as.character(e$to[bidirected]),
    G$role[keep],
    G$backend
  )
}

#' Test whether two graphs are equal
#'
#' Returns `TRUE` if `G1` and `G2` have the same vertices, the same directed
#' edges and the same bidirected edges, and `FALSE` otherwise.
#'
#' @noRd
compare_graphs <- function(G1, G2) {
  bi_key <- function(G) {
    paste(pmin(G$bi_from, G$bi_to), pmax(G$bi_from, G$bi_to), sep = "\r")
  }
  setequal(G1$nodes, G2$nodes) &&
    setequal(paste(G1$from, G1$to, sep = "\r"), paste(G2$from, G2$to, sep = "\r")) &&
    setequal(bi_key(G1), bi_key(G2))
}

# Checks -----------------------------------------------------------------

#' Check a selection diagram
#'
#' Signals an error unless the vertices of the selection diagram `G`, named
#' `arg`, other than its selection variables are the variables `v` of the
#' causal diagram, and its selection variables have no incoming edges.
#'
#' @noRd
check_selection_diagram <- function(G, arg, v) {
  s <- selection_variables(G)
  if (!setequal(setdiff(G$nodes, s), v)) {
    stop(
      "The vertices of '", arg, "' other than its selection variables must ",
      "be the variables of the causal diagram.",
      call. = FALSE
    )
  }
  if (any(G$to %in% s) || any(c(G$bi_from, G$bi_to) %in% s)) {
    stop(
      "Selection variables in '", arg, "' cannot have incoming edges.",
      call. = FALSE
    )
  }
  invisible(TRUE)
}

#' Check that a graph has no selection variables
#'
#' Signals an error if `G`, named `arg`, has selection variables.
#'
#' @noRd
check_no_selection <- function(G, arg) {
  if (length(selection_variables(G)) > 0L) {
    stop("Graph '", arg, "' cannot contain selection variables.", call. = FALSE)
  }
  invisible(TRUE)
}

#' Check a topological order given by the user
#'
#' Signals an error unless `order` contains each of the vertices `v` exactly
#' once and every directed edge of `G` points from an earlier to a later
#' vertex of `order`.
#'
#' @noRd
check_order <- function(order, G, v) {
  check_variables(order, "order", empty = FALSE)
  if (length(order) != length(v) || !setequal(order, v)) {
    stop(
      "Argument 'order' must contain each vertex of 'G' exactly once.",
      call. = FALSE
    )
  }
  reversed <- which(match(G$from, order) > match(G$to, order))
  if (length(reversed) > 0) {
    k <- reversed[1]
    stop(
      "Argument 'order' is not a topological order of 'G': ",
      G$from[k], " must precede ", G$to[k], ".",
      call. = FALSE
    )
  }
  invisible(TRUE)
}

# GraphML ----------------------------------------------------------------

#' Read a GraphML file with igraph
#'
#' Reads the GraphML file `file`, prepared by the parsers of
#' [parse_graphml()], into an `igraph` graph with the vertex names `nodes`.
#'
#' @noRd
read_graphml_igraph <- function(file, nodes) {
  g <- igraph::read_graph(file, format = "graphml")
  igraph::set_vertex_attr(g, "name", value = nodes)
}
