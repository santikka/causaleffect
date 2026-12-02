# Skip all tests on CRAN
if (!identical(Sys.getenv("NOT_CRAN"), "true")) return()

# Tests of the graph layer: the syntax of character string graphs, the
# conversions between graph formats and the backends of the graph
# computations.

test_that("graphs in the syntax of dosearch are parsed", {
  G <- prepare_graph("x -> y\n z <-> y \n\n w -- x; v", "G")$graph
  expect_identical(graph_nodes(G), c("x", "y", "z", "w", "v"))
  expect_identical(directed_edges(G), list(from = "x", to = "y"))
  expect_identical(G$bi_from, c("z", "w"))
  expect_identical(G$bi_to, c("y", "x"))
  G <- prepare_graph(c("x->y", "y<->z", "z--w"), "G")$graph
  expect_identical(graph_nodes(G), c("x", "y", "z", "w"))
  expect_identical(G$bi_from, c("y", "z"))
  # Duplicated edges are removed, also bidirected edges in either direction.
  G <- prepare_graph("x -> y; x -> y; y <-> x; x <-> y; x -- y", "G")$graph
  expect_identical(directed_edges(G), list(from = "x", to = "y"))
  expect_identical(c(G$bi_from, G$bi_to), c("y", "x"))
  # Names can contain characters other than whitespace and arrows.
  G <- prepare_graph("Z_1 -> X-1; X-1 -> Y.2", "G")$graph
  expect_identical(graph_nodes(G), c("Z_1", "X-1", "Y.2"))
  expect_identical(graph_nodes(prepare_graph(character(0), "G")$graph), character(0))
})

test_that("invalid graph strings are rejected", {
  expect_error(prepare_graph("x -> y -> z", "G"), "invalid edge or vertex: 'x -> y -> z'")
  expect_error(prepare_graph("x <- y", "G"), "invalid edge")
  expect_error(prepare_graph("x y", "G"), "invalid edge")
  expect_error(prepare_graph("x -> x", "G"), "self-loops")
  expect_error(prepare_graph("x <-> x", "G"), "self-loops")
  expect_error(prepare_graph("x -> y; y -> z; z -> x", "G"), "not a DAG")
  expect_error(prepare_graph(NA_character_, "G"), "must be an igraph graph")
  expect_error(prepare_graph(1, "G"), "must be an igraph graph")
  expect_error(prepare_graph(list(), "D"), "Argument 'D'")
})

test_that("the vertices of a string graph are ordered by first appearance", {
  # The order of the vertices breaks the ties of the topological order, so a
  # line with a single name fixes the position of a vertex.
  expect_identical(
    prepare_causal_graph("a -> c; b -> c")$topo,
    c("a", "b", "c")
  )
  expect_identical(
    prepare_causal_graph("b; a -> c; b -> c")$topo,
    c("b", "a", "c")
  )
})

test_that("the backend option is checked", {
  old <- options(causaleffect.backend = "other")
  on.exit(options(old), add = TRUE)
  expect_error(causal_effect("y", "x", G = "x -> y"), "causaleffect.backend")
  options(causaleffect.backend = c("base", "igraph"))
  expect_error(causal_effect("y", "x", G = "x -> y"), "causaleffect.backend")
  options(causaleffect.backend = "base")
  expect_identical(causal_effect("y", "x", G = "x -> y"), "P(y|x)")
  options(causaleffect.backend = NULL)
  expect_identical(graph_backend(), test_backends()[1])
})

test_that("queries include the start vertices and follow the topological order", {
  for (backend in test_backends()) {
    G <- with_backend(
      backend,
      prepare_graph("d; b; a; c; isolated; a -> c; b -> c; a <-> d", "G")$graph
    )
    expect_identical(G$backend, backend)
    topo <- c("d", "b", "a", "c", "isolated")
    expect_identical(ancestors(c("a", "c"), G, topo), c("b", "a", "c"))
    expect_identical(descendants("a", G, topo), c("a", "c"))
    expect_identical(parents("c", G, topo), c("b", "a", "c"))
    expect_identical(children("a", G, topo), c("a", "c"))
    expect_identical(ancestors(character(0), G, topo), character(0))
    expect_identical(descendants(character(0), G, topo), character(0))
    expect_identical(parents(character(0), G, topo), character(0))
    expect_identical(connected(character(0), G, topo), character(0))
    expect_identical(connected("d", G, topo), c("d", "b", "a", "c"))
    expect_identical(graph_nodes(causal_subgraph(G, c("a", "d"))), c("d", "a"))
    expect_identical(
      c_components(G, topo),
      list("isolated", c("d", "a"), "c", "b"),
      info = backend
    )
    expect_identical(topological_order(G), c("d", "b", "a", "isolated", "c"))
    expect_true(is_acyclic(G))
    expect_false(is_acyclic(add_directed_edges(G, "c", "a")))
    expect_false(is_acyclic(add_directed_edges(G, "a", "a")))
  }
})

test_that("intervention and separation distinguish directed and bidirected edges", {
  for (backend in test_backends()) {
    G <- with_backend(backend, prepare_graph("x -> y; x <-> y; z -> x", "G")$graph)
    incoming <- intervene_graph(G, incoming = "x")
    outgoing <- intervene_graph(G, outgoing = "x")
    expect_identical(directed_edges(incoming), list(from = "x", to = "y"))
    expect_length(incoming$bi_from, 0L)
    expect_identical(directed_edges(outgoing), list(from = "z", to = "x"))
    expect_length(outgoing$bi_from, 1L)
    expect_false(wrap_dsep(outgoing, "x", "y", character(0)))
    expect_true(wrap_dsep(incoming, "z", "y", "x"))
    expect_false(wrap_dsep(G, "z", "y", "x"))
    expect_true(wrap_dsep(G, character(0), "y", character(0)))
    expect_false(wrap_dsep(G, "x", "x", character(0)))
    expect_false(wrap_dsep(G, c("x", "z"), c("z", "y"), character(0)))
    expect_true(wrap_dsep(G, "x", "y", c("x", "y")))
    expect_identical(intervene_graph(G), G)
  }
})

test_that("separation respects collider paths through bidirected edges", {
  for (backend in test_backends()) {
    G <- with_backend(backend, prepare_graph("a -> b; b <-> c; c <-> d", "G")$graph)
    expect_false(wrap_dsep(G, "a", "d", c("b", "c")), info = backend)
    expect_true(wrap_dsep(G, "a", "d", character(0)))
    expect_true(wrap_dsep(G, "a", "d", "b"))
    expect_true(wrap_dsep(G, "a", "d", "c"))
    expect_false(wrap_dsep(G, "d", "a", c("b", "c")))
    G_unobs <- unobserved_graph(G)
    expect_identical(latent_variables(G_unobs), c("u_{1}", "u_{2}"))
    expect_length(G_unobs$bi_from, 0L)
    expect_false(wrap_dsep(G_unobs, "a", "d", c("b", "c")))
    expect_true(wrap_dsep(G_unobs, "a", "d", "c"))
  }
})

test_that("latent projection preserves bows and avoids latent name collisions", {
  for (backend in test_backends()) {
    G <- with_backend(
      backend,
      prepare_graph("x; l; y; .latent; x -> l; l -> y; l <-> x", "G")$graph
    )
    projected <- latent_projection(G, "l")
    expect_identical(graph_nodes(projected), c("x", "y", ".latent"))
    expect_true(compare_graphs(
      projected,
      prepare_graph("x; y; .latent; x -> y; x <-> y", "G")$graph
    ))
    expect_true(compare_graphs(G, latent_projection(G, character(0))))
    # Children of a projected vertex become confounded.
    G <- with_backend(backend, prepare_graph("a -> l; l -> b; l -> c", "G")$graph)
    expect_true(compare_graphs(
      latent_projection(G, "l"),
      prepare_graph("a -> b; a -> c; b <-> c", "G")$graph
    ))
  }
})

test_that("graph computations agree across backends on random graphs", {
  backends <- test_backends()
  skip_if(length(backends) < 2L, "Only the base backend is available.")
  with_seed(2401, {
    for (k in seq_len(60)) {
      g <- random_admg(sample(3:8, 1), p_bidirected = stats::runif(1, 0, 0.5))
      v <- g$nodes
      graphs <- lapply(backends, function(b) {
        with_backend(b, prepare_graph(admg_to_string(g), "G")$graph)
      })
      ref <- graphs[[length(graphs)]]
      topo <- topological_order(ref)
      xyz <- split(sample(v), sample(1:4, length(v), replace = TRUE))
      x <- xyz[["1"]]
      y <- xyz[["2"]]
      z <- xyz[["3"]]
      l <- sample(v, sample(0:2, 1))
      for (i in seq_along(graphs)) {
        G <- graphs[[i]]
        info <- paste(backends[i], k)
        expect_identical(topological_order(G), topo, info = info)
        expect_identical(c_components(G, topo), c_components(ref, topo), info = info)
        expect_identical(ancestors(x, G, topo), ancestors(x, ref, topo), info = info)
        expect_identical(descendants(x, G, topo), descendants(x, ref, topo), info = info)
        expect_identical(connected(y, G, topo), connected(y, ref, topo), info = info)
        expect_identical(wrap_dsep(G, x, y, z), wrap_dsep(ref, x, y, z), info = info)
        expect_true(
          compare_graphs(latent_projection(G, l), latent_projection(ref, l)),
          info = info
        )
      }
    }
  })
})

test_that("the topological order is that of igraph", {
  skip_if_not_installed("igraph")
  with_seed(77, {
    for (k in seq_len(50)) {
      g <- random_admg(sample(2:9, 1), p_directed = stats::runif(1, 0.1, 0.8))
      G <- admg_to_igraph(g)
      directed <- igraph::delete_edges(
        G,
        which(igraph::E(G)$description %in% "U")
      )
      expected <- igraph::V(G)$name[igraph::topo_sort(directed, mode = "out")]
      expect_identical(kahn_order(g$nodes, g$from, g$to), expected)
    }
  })
})

test_that("graphs in every format give the same results", {
  formats <- test_formats()
  with_seed(4040, {
    for (k in seq_len(25)) {
      q <- random_query(sample(3:6, 1))
      selected <- q$g$nodes[stats::runif(length(q$g$nodes)) < 0.4]
      s_from <- paste0("S_", selected, recycle0 = TRUE)
      cut <- sample(q$g$nodes, 1)
      experiments <- list(list(Z = q$x[1], W = setdiff(q$g$nodes, q$x)[1]))
      results <- lapply(test_backends(), function(backend) {
        with_backend(backend, lapply(formats, function(f) {
          G <- f(q$g)
          D <- f(q$g, s_from, selected)
          R <- f(q$g, cut, "S", "S")
          list(
            id = causal_effect(q$y, q$x, q$z, G, stop_on_nonid = FALSE),
            simplified = causal_effect(
              q$y, q$x, q$z, G, simplify = TRUE, prune = TRUE,
              stop_on_nonid = FALSE
            ),
            transport = transport(
              q$y, q$x, D = D, selection = s_from, stop_on_nonid = FALSE
            ),
            recover = recover(
              q$y, q$x, R, selection = "S", stop_on_nonid = FALSE
            ),
            surrogate = surrogate_outcome(
              q$y, q$x, experiments, G, stop_on_nonid = FALSE
            ),
            # The latent variables are numbered in the order of the
            # bidirected edges of the input, which depends on the format.
            verma = rapply(
              verma_constraints(G),
              function(x) gsub("u_\\{[0-9]+\\}", "u", x),
              how = "replace"
            )
          )
        }))
      })
      ref <- results[[1]][[1]]
      for (r in results) {
        for (f in names(r)) {
          expect_identical(r[[f]], ref, info = paste(f, k))
        }
      }
    }
  })
})

test_that("derivation steps contain graphs in the format of the input", {
  string <- causal_effect(
    "y", "x", G = "x -> m; m -> y; x <-> y", steps = TRUE
  )
  expect_identical(string$steps$call$G, "x -> m\nm -> y\nx <-> y")
  expect_type(string$steps$branch[[1]]$call$G, "character")
  tr <- transport(
    "Y", "X", D = "X -> Z; Z -> Y; S -> Z", steps = TRUE, selection = "S"
  )
  expect_identical(tr$steps$call$G, "X -> Z\nZ -> Y")
  skip_if_not_installed("igraph")
  G <- igraph::graph_from_literal(
    x -+ m, m -+ y, x -+ y, y -+ x,
    simplify = FALSE
  )
  G <- igraph::set_edge_attr(G, "description", index = 3:4, value = "U")
  res <- causal_effect("y", "x", G = G, steps = TRUE)
  expect_s3_class(res$steps$call$G, "igraph")
  expect_identical(res$P, string$P)
  D <- igraph::graph_from_literal(X -+ Z, Z -+ Y, S -+ Z, simplify = FALSE)
  D <- igraph::set_vertex_attr(D, "description", index = "S", value = "S")
  res <- transport("Y", "X", D = D, steps = TRUE)
  expect_identical(res$P, tr$P)
  expect_s3_class(res$steps$call$G, "igraph")
  # Selection variables keep the description "S" in igraph graphs, also
  # when the input marks them with the argument 'selection'.
  internal <- prepare_graph("X -> Z; Z -> Y; S -> Z", "D", "S")$graph
  for (original in list(NULL, D)) {
    exported <- export_graph(
      internal,
      list(type = "igraph", original = original)
    )
    expect_identical(
      igraph::V(exported)$description[igraph::V(exported)$name == "S"],
      "S"
    )
  }
})

test_that("selection variables are named by the argument 'selection'", {
  expected <- "\\sum_{Z}P^*(Y|Z)P^*(Z|X)"
  expect_identical(
    transport("Y", "X", D = "X -> Z; Z -> Y; S -> Y", selection = "S"),
    expected
  )
  # Without the argument, S is an ordinary variable of the causal diagram.
  expect_identical(
    transport("Y", "X", D = "X -> Z; Z -> Y; S -> Y"),
    "\\sum_{S,Z}P^*(Y|S,Z)P^*(Z|X)P^*(S)"
  )
  expect_identical(
    transport(
      "Y", "X", D = "X -> Z; Z -> Y; S -> Y; T -> Z", selection = "S, T"
    ),
    transport(
      "Y", "X", D = "X -> Z; Z -> Y; S -> Y; T -> Z", selection = c("S", "T")
    )
  )
  expect_error(
    transport("Y", "X", D = "X -> Z; Z -> Y", selection = "S"),
    "Set 'selection' contains variables not present"
  )
  expect_error(
    transport("Y", "X", D = "X -> Z; Z -> Y; Y -> S", selection = "S"),
    "cannot have incoming edges"
  )
  expect_error(
    transport("Y", "X", D = "X -> Y; S -> Y", selection = 1),
    "Argument 'selection'"
  )
  expect_identical(
    recover("Y", "X", G = "X -> Y; X -> S", selection = "S"),
    "P(Y|X,S = 1)"
  )
  # In generalize(), the selection variables are marked only in the
  # selection diagrams of the source domains, so that the causal diagram can
  # have a variable with the same name.
  D <- list("X -> Y; S -> X", "X -> Y; S -> X; T -> Y")
  Z <- list(character(0), "X")
  expect_identical(
    generalize("Y", "X", Z = Z, D = D, selection = "T"),
    "P^*(Y|X)"
  )
  expect_error(
    generalize("Y", "X", Z = Z, D = D, selection = c("T", "missing")),
    "Set 'selection' contains variables not present"
  )
  expect_error(
    generalize("Y", "X", Z = Z, D = D),
    "other than its selection variables"
  )
})
