# Tests of exclusion_restrictions() and independence_restrictions().

skip_if_not_installed("igraph")

# The instrumental variable model z -> x -> y with x <-> y.
iv_graph <- function() {
  g <- igraph::graph_from_literal(
    z -+ x, x -+ y, x -+ y, y -+ x,
    simplify = FALSE
  )
  igraph::set_edge_attr(g, "description", 3:4, "U")
}

iv_caugi <- function() {
  caugi::caugi(
    from = c("z", "x", "x"),
    edge = c("-->", "-->", "<->"),
    to = c("x", "y", "y"),
    nodes = c("z", "x", "y"),
    class = "ADMG",
    simple = FALSE
  )
}

test_that("exclusion_restrictions() lists the sets that do not affect a variable", {
  ex <- exclusion_restrictions(iv_graph())
  expect_identical(names(ex), c("z", "x", "y"))
  expect_identical(ex$z$pa, character(0))
  expect_identical(ex$z$Z, list("x", "y", c("x", "y")))
  expect_identical(ex$x, list(pa = "z", Z = list("y")))
  # The exclusion restriction of the instrument: y_x = y_{x,z}.
  expect_identical(ex$y, list(pa = "x", Z = list("z")))
  # Every vertex of a complete DAG except the first has all the others as
  # parents.
  complete <- igraph::graph_from_literal(a -+ b, a -+ c, b -+ c)
  ex <- exclusion_restrictions(complete)
  expect_identical(names(ex), c("a", "b"))
  expect_identical(ex$b, list(pa = "a", Z = list("c")))
  single <- igraph::set_vertex_attr(igraph::make_empty_graph(1), "name", value = "a")
  expect_length(exclusion_restrictions(single), 0)
})

test_that("independence_restrictions() pairs the c-components", {
  ind <- independence_restrictions(iv_graph())
  expect_identical(ind, list(z = c("x", "y"), x = "z", y = "z"))
  dag <- igraph::graph_from_literal(a -+ b, b -+ c)
  expect_identical(
    independence_restrictions(dag),
    list(a = c("b", "c"), b = c("a", "c"), c = c("a", "b"))
  )
  bow <- igraph::graph_from_literal(x -+ y, y -+ x)
  bow <- igraph::set_edge_attr(bow, "description", 1:2, "U")
  expect_identical(independence_restrictions(bow), list())
})

test_that("the restrictions accept caugi graphs", {
  skip_if_not(backend_installed("caugi"), "caugi is not installed.")
  expect_identical(
    exclusion_restrictions(iv_caugi()),
    exclusion_restrictions(iv_graph())
  )
  expect_identical(
    independence_restrictions(iv_caugi()),
    independence_restrictions(iv_graph())
  )
})

test_that("the restrictions check the graph", {
  for (fun in list(exclusion_restrictions, independence_restrictions)) {
    expect_error(fun(list()), "must be an igraph")
    expect_error(fun(igraph::make_empty_graph(0)), "at least one vertex")
    expect_error(fun(igraph::graph_from_literal(x -+ y, y -+ x)), "not a DAG")
  }
})
