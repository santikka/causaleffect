# Tests of the c-component computations.

test_that("s-components join selection variables to their children", {
  g <- list(
    nodes = c("a", "b", "c", "d"),
    from = c("a", "b", "c"),
    to = c("b", "c", "d"),
    bi_from = "a",
    bi_to = "c"
  )
  topo <- c("S_d", "a", "b", "c", "d")
  for (backend in test_backends()) {
    D <- with_backend(
      backend,
      prepare_graph(admg_to_string(g, "S_d", "d"), "D", "S_d")$graph
    )
    G <- with_backend(backend, prepare_graph(admg_to_string(g), "G")$graph)
    # Components are ordered by the sum of their positions in `topo`, and
    # ties by the order of the vertices of the graph.
    expect_identical(
      sc_components(D, topo),
      list(c("a", "c"), c("S_d", "d"), "b"),
      info = backend
    )
    expect_identical(
      c_components(G, topo[-1]),
      list(c("a", "c"), "d", "b"),
      info = backend
    )
  }
})

test_that("known_components() returns only c-components known in advance", {
  topo <- c("a", "b", "c")
  expect_identical(known_components("b", "b", FALSE, topo), list("b"))
  expect_identical(
    known_components(c("c", "a"), c("a", "c"), TRUE, topo),
    list(c("a", "c"))
  )
  expect_null(known_components(c("a", "c"), c("a", "c"), FALSE, topo))
  expect_null(known_components(c("a", "b", "c"), c("a", "c"), TRUE, topo))
})
