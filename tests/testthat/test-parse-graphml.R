# Tests of parse_graphml() on GraphML files drawn with yEd. The files are in
# fixtures/: g1.graphml is the example file of the package vignette and
# giden.graphml another figure of the vignette, both as yEd wrote them.

skip_if_not_installed("igraph")

fixture <- function(name) test_path("fixtures", name)

# The edges of `g` as "from -> to", with " (U)" added to the halves of
# bidirected edges, in sorted order.
edge_table <- function(g) {
  edges <- igraph::as_edgelist(g)
  description <- igraph::edge_attr(g, "description")
  if (is.null(description)) description <- rep("", nrow(edges))
  bidirected <- !is.na(description) & description == "U"
  sort(paste0(edges[, 1], " -> ", edges[, 2], ifelse(bidirected, " (U)", "")))
}

test_that("parse_graphml() reads the example file of the vignette", {
  skip_if_not_installed("XML")
  g <- parse_graphml(fixture("g1.graphml"))
  expect_true(igraph::is_igraph(g))
  expect_true(igraph::is_directed(g))
  expect_identical(igraph::V(g)$name, c("X", "W", "Z", "Y"))
  # The edge drawn with an arrow at both ends is X <-> Y.
  expect_identical(
    edge_table(g),
    c(
      "W -> X", "W -> Z", "X -> Y (U)", "X -> Z", "Y -> X (U)", "Z -> Y"
    )
  )
  manual <- igraph::graph_from_literal(
    W -+ X, X -+ Z, Z -+ Y, W -+ Z, X -+ Y, Y -+ X,
    simplify = FALSE
  )
  manual <- igraph::set_edge_attr(manual, "description", 5:6, "U")
  expect_identical(edge_table(manual), edge_table(g))
  # As in the vignette, the effect agrees with the one derived from the
  # manually constructed graph.
  expect_identical(
    causal_effect("Y", "X", G = g),
    causal_effect("Y", "X", G = manual)
  )
  expect_identical(
    causal_effect("Z", "X", z = "W", G = g),
    causal_effect("Z", "X", z = "W", G = manual)
  )
})

test_that("parse_graphml() directs an edge at its arrow head", {
  skip_if_not_installed("XML")
  g <- parse_graphml(fixture("giden.graphml"))
  expect_identical(igraph::V(g)$name, c("X", "Z", "Y"))
  # The edge from X to Z is drawn with its arrow at X, so it is Z -> X, and
  # the dashed edge without arrows is X <-> Z.
  expect_identical(
    edge_table(g),
    c("X -> Y", "X -> Z (U)", "Z -> X", "Z -> X (U)", "Z -> Y")
  )
  # An empty description element does not make an edge bidirected.
  expect_identical(igraph::E(g)$description[1:3], c("", "", ""))
  manual <- igraph::graph_from_literal(
    Z -+ X, Z -+ Y, X -+ Y, X -+ Z, Z -+ X,
    simplify = FALSE
  )
  manual <- igraph::set_edge_attr(manual, "description", 4:5, "U")
  expect_identical(edge_table(manual), edge_table(g))
  expect_identical(
    causal_effect("Y", "X", G = g),
    causal_effect("Y", "X", G = manual)
  )
  expect_identical(causal_effect("Y", "X", G = g), "\\sum_{Z}P(Y|Z,X)P(Z)")
})

test_that("parse_graphml() takes the vertex names from 'nodes'", {
  skip_if_not_installed("XML")
  g <- parse_graphml(
    fixture("g1.graphml"),
    nodes = c("x", "w", "z", "y"),
    use.names = FALSE
  )
  expect_identical(igraph::V(g)$name, c("x", "w", "z", "y"))
  expect_identical(
    edge_table(g),
    c(
      "w -> x", "w -> z", "x -> y (U)", "x -> z", "y -> x (U)", "z -> y"
    )
  )
  expect_error(
    parse_graphml(
      fixture("g1.graphml"),
      nodes = c("x", "w", "z"),
      use.names = FALSE
    ),
    "Incorrect number of node names"
  )
  # With use.names = TRUE the labels of the file are used.
  g <- parse_graphml(fixture("g1.graphml"), nodes = c("a", "b", "c", "d"))
  expect_identical(igraph::V(g)$name, c("X", "W", "Z", "Y"))
})

test_that("parse_graphml() reads a file in the internal format", {
  skip_if_not_installed("XML")
  file <- fixture("frontdoor-internal.graphml")
  g <- parse_graphml(file, format = "internal")
  # The label of X is read from the nested label model of newer yEd versions.
  expect_identical(igraph::V(g)$name, c("X", "Z", "Y", "S"))
  expect_identical(
    igraph::vertex_attr(g, "description"),
    c("", "", "", "S")
  )
  expect_identical(
    edge_table(g),
    c("X -> S", "X -> Y (U)", "X -> Z", "Y -> X (U)", "Z -> Y")
  )
  manual <- igraph::graph_from_literal(
    X -+ Z, Z -+ Y, X -+ Y, Y -+ X, X -+ S,
    simplify = FALSE
  )
  manual <- igraph::set_edge_attr(manual, "description", 3:4, "U")
  manual <- igraph::set_vertex_attr(manual, "description", "S", "S")
  expect_identical(edge_table(manual), edge_table(g))
  expect_identical(
    recover("Z", "X", G = g),
    recover("Z", "X", G = manual)
  )
  observed <- igraph::delete_vertices(g, "S")
  expect_identical(
    causal_effect("Y", "X", G = observed),
    causal_effect("Y", "X", G = igraph::delete_vertices(manual, "S"))
  )
  # No edge of the file has two arrow heads or none, so the standard format
  # reads the same graph.
  standard <- parse_graphml(file)
  expect_identical(edge_table(standard), edge_table(g))
  expect_identical(
    igraph::vertex_attr(standard, "description"),
    c("", "", "", "S")
  )
})

test_that("parse_graphml() reads the vertex names in the internal format", {
  skip_if_not_installed("XML")
  file <- fixture("frontdoor-internal.graphml")
  g <- parse_graphml(
    file,
    format = "internal",
    nodes = c("a", "m", "b", "s"),
    use.names = FALSE
  )
  expect_identical(igraph::V(g)$name, c("a", "m", "b", "s"))
  expect_error(
    parse_graphml(file, format = "internal", nodes = "a", use.names = FALSE),
    "Incorrect number of node names"
  )
})
