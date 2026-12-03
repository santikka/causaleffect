# Tests of igraph and caugi input graphs: the conventions of the igraph
# syntax of the package, native caugi graphs, and the graphs returned in the
# derivation steps.

skip_if_not_installed("igraph")

# The derivation tree `tree` with its caugi graphs converted into internal
# graphs, so that export_steps() can convert them into igraph graphs.
prepare_steps <- function(tree) {
  tree$call$G <- prepare_graph(tree$call$G, "G")$graph
  tree$branch <- lapply(tree$branch, prepare_steps)
  tree
}

test_that(
  "core identification preserves baseline results for both graph interfaces",
  {
    path <- test_path("fixtures", "causal-effect-baseline.rds")
    skip_if_not(file.exists(path), "The baseline fixture is not available.")
    skip_if_not(backend_installed("caugi"), "caugi is not installed.")
    expected <- readRDS(path)
    options <- expand.grid(
      expr = c(TRUE, FALSE),
      simplify = c(FALSE, TRUE),
      prune = c(FALSE, TRUE),
      primes = c(FALSE, TRUE)
    )
    fixtures <- causal_fixtures()
    for (name in names(fixtures)) {
      case <- fixtures[[name]]
      for (i in seq_len(nrow(options))) {
        for (G in list(case$graph$igraph, case$graph$caugi())) {
          args <- c(
            list(
              y = case$y,
              x = case$x,
              z = case$z,
              G = G,
              steps = TRUE,
              stop_on_nonid = FALSE
            ),
            as.list(options[i, ])
          )
          actual <- do.call(causal_effect, args)
          if (inherits(G, "igraph")) {
            expect_s3_class(actual$steps$call$G, "igraph")
          } else {
            expect_true(caugi::is_caugi(actual$steps$call$G))
            actual$steps <- export_steps(
              prepare_steps(actual$steps),
              list(type = "igraph", original = NULL)
            )
          }
          actual$steps <- canonical_steps(actual$steps)
          expect_equal(actual, expected[[name]][[i]], info = paste(name, i))
        }
      }
    }
  }
)

test_that(
  "native DAG inputs and nonidentifiability keep the public return contract",
  {
    skip_if_not(backend_installed("caugi"), "caugi is not installed.")
    G <- caugi::caugi(from = "x", edge = "-->", to = "y", class = "DAG")
    expect_identical(causal_effect("y", "x", G = G), "P(y|x)")
    expect_s3_class(causal_effect("y", "x", G = G, expr = FALSE), "probability")
    G <- causal_fixtures()$nonidentifiable$graph$caugi()
    expect_error(
      causal_effect("y", "x", G = G),
      "Not identifiable.",
      fixed = TRUE
    )
    expect_identical(causal_effect("y", "x", G = G, stop_on_nonid = FALSE), "")
    expect_null(causal_effect(
      "y",
      "x",
      G = G,
      expr = FALSE,
      stop_on_nonid = FALSE
    ))
  }
)

test_that("graph conversion validates the legacy confounding convention", {
  G <- igraph::make_graph(c("x", "y"))
  expect_equal(causal_effect("y", "x", G = G), "P(y|x)")
  G <- igraph::set_edge_attr(G, "color", value = "blue")
  expect_equal(causal_effect("y", "x", G = G), "P(y|x)")
  expect_error(
    prepare_causal_graph(igraph::set_edge_attr(G, "description", value = "U")),
    "reciprocal"
  )
  expect_error(
    prepare_causal_graph(igraph::make_graph(c("x", "y", "y", "x"))),
    "not a DAG"
  )
  expect_error(
    prepare_causal_graph(igraph::make_graph(c("x", "x"))),
    "self-loops"
  )
  expect_error(
    prepare_causal_graph(igraph::set_vertex_attr(
      G,
      "name",
      value = c("x", "x")
    )),
    "unique"
  )
  expect_error(
    prepare_causal_graph(igraph::make_ring(3, directed = TRUE)),
    "vertex names"
  )
  expect_error(
    prepare_causal_graph(igraph::make_graph(c("x", "y"), directed = FALSE)),
    "must be directed"
  )
  expect_error(prepare_causal_graph(list()), "must be an igraph")
  expect_error(causal_effect("missing", "x", G = G), "Set 'y'")
  expect_error(causal_effect("y", "missing", G = G), "Set 'x'")
  expect_error(causal_effect("y", "x", "missing", G = G), "Set 'z'")
  expect_error(causal_effect("y", "y", G = G), "not disjoint")
  skip_if_not(backend_installed("caugi"), "caugi is not installed.")
  undirected <- caugi::caugi(from = "x", edge = "---", to = "y", class = "PDAG")
  expect_error(prepare_causal_graph(undirected), "DAG or ADMG")
})

test_that("igraph vertex names accept numeric and factor values", {
  G <- igraph::make_graph(c(1, 2))
  for (names in list(1:2, c(1, 2), factor(c("1", "2"), levels = c("2", "1")))) {
    graph <- igraph::set_vertex_attr(G, "name", value = names)
    expect_identical(causal_effect("2", "1", G = graph), "P(2|1)")
    expect_identical(igraph::V(graph)$name, names)
  }
})

test_that("step graphs preserve source attributes without changing the input", {
  G <- causal_fixtures()$frontdoor$graph$igraph
  G <- igraph::set_graph_attr(G, "title", "frontdoor")
  G <- igraph::set_vertex_attr(G, "color", value = c("red", "green", "blue"))
  G <- igraph::set_edge_attr(G, "weight", value = seq_len(igraph::ecount(G)))
  before <- G
  result <- causal_effect("y", "x", G = G, steps = TRUE)
  visit <- function(tree) {
    graph <- tree$call$G
    expect_s3_class(graph, "igraph")
    expect_equal(igraph::graph_attr(graph, "title"), "frontdoor")
    index <- match(igraph::V(graph)$name, igraph::V(G)$name)
    expect_equal(igraph::V(graph)$color, igraph::V(G)$color[index])
    expect_false(anyNA(igraph::E(graph)$weight))
    invisible(lapply(tree$branch, visit))
  }
  visit(result$steps)
  expect_identical(G, before)
  skip_if_not(backend_installed("caugi"), "caugi is not installed.")
  native <- causal_fixtures()$frontdoor$graph$caugi()
  before <- caugi::edges(native)
  causal_effect("y", "x", G = native, prune = TRUE, simplify = TRUE)
  expect_equal(caugi::edges(native), before)
})

test_that("projected step graphs preserve confounding with factor descriptions", {
  G <- igraph::graph_from_data_frame(
    data.frame(
      from = c("x", "m", "z", "z"),
      to = c("m", "y", "m", "y"),
      description = factor(rep("O", 4))
    ),
    directed = TRUE
  )
  expect_no_warning(
    result <- causal_effect(c("m", "y"), "x", G = G, prune = TRUE, steps = TRUE)
  )
  projected <- result$steps$branch[[1]]$call$G
  edges <- igraph::as_data_frame(projected, what = "edges")
  confounding <- edges[edges$description %in% "U", c("from", "to")]
  expect_setequal(
    paste(confounding$from, confounding$to),
    c("m y", "y m")
  )
  expect_false(anyNA(edges$description))
  expect_identical(igraph::E(G)$description, factor(rep("O", 4)))
})

test_that("transport and recovery retain their igraph behavior", {
  path <- test_path("fixtures", "legacy-results.rds")
  skip_if_not(file.exists(path), "The legacy fixture is not available.")
  expected <- readRDS(path)
  cases <- legacy_fixtures()
  for (name in names(cases)) {
    actual <- do.call(getExportedValue("causaleffect", name), cases[[name]])
    expect_identical(actual, expected[[name]], info = name)
  }
})
