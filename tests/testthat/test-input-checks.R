skip_if_not_installed("igraph")

checks_dag <- function() {
  igraph::graph_from_literal(w -+ x, x -+ y, w -+ y)
}

# The DAG `G` with a selection variable S and the edge `from` -> `to`.
with_selection <- function(G, from = "S", to = "y") {
  G <- G + igraph::vertices("S", description = "S")
  G + igraph::edges(c(from, to))
}

test_that("causal_effect() checks its arguments", {
  G <- checks_dag()
  expect_error(causal_effect(character(0), "x", G = G), "at least one variable")
  expect_error(causal_effect(1, "x", G = G), "Argument 'y' must be a character")
  expect_error(causal_effect(c("y", "y"), "x", G = G), "duplicated variables: y")
  expect_error(causal_effect("y", NA_character_, G = G), "Argument 'x'")
  expect_error(causal_effect("y", "x", z = 1, G = G), "Argument 'z'")
  flags <- c("expr", "simplify", "steps", "primes", "prune", "stop_on_nonid")
  for (flag in flags) {
    for (value in list(NA, c(TRUE, FALSE), "yes")) {
      args <- list(y = "y", x = "x", G = G)
      args[[flag]] <- value
      expect_error(
        do.call(causal_effect, args),
        paste0("Argument '", flag, "' must be TRUE or FALSE."),
        fixed = TRUE
      )
    }
  }
  expect_error(causal_effect("y", "x", G = list()), "must be an igraph")
  expect_error(
    causal_effect("q", "x", G = G),
    "Set 'y' contains variables not present in the graph: q.",
    fixed = TRUE
  )
  expect_error(causal_effect("y", "x", z = "x", G = G), "not disjoint")
  # x = NULL and z = "" are accepted as before.
  expect_identical(
    causal_effect("y", NULL, G = G),
    causal_effect("y", character(0), G = G)
  )
  expect_identical(
    causal_effect("y", "x", z = "", G = G),
    causal_effect("y", "x", G = G)
  )
})

test_that("generalize() checks the domains and the experiments", {
  G <- checks_dag()
  none <- character(0)
  expect_error(generalize("y", "x", Z = list(none), D = G), "nonempty list of graphs")
  expect_error(generalize("y", "x", Z = none, D = list(G)), "Argument 'Z'")
  expect_error(
    generalize("y", "x", Z = list(none, "w"), D = list(G)),
    "Argument 'Z'"
  )
  expect_error(
    generalize("y", "x", Z = list(1), D = list(G)),
    "Argument 'Z[[1]]'",
    fixed = TRUE
  )
  expect_error(
    generalize("y", "x", Z = list("q"), D = list(G)),
    "Set 'Z[[1]]' contains variables not present",
    fixed = TRUE
  )
  expect_error(
    generalize("y", "x", Z = list(none), D = list(with_selection(G))),
    "cannot contain selection variables"
  )
  expect_error(
    generalize("y", "x", Z = list(none, "S"), D = list(G, with_selection(G))),
    "Set 'Z[[2]]' cannot contain selection variables: S.",
    fixed = TRUE
  )
  expect_error(
    generalize(
      "y", "x",
      Z = list(none, none),
      D = list(G, with_selection(G, "y", "S"))
    ),
    "cannot have incoming edges"
  )
  expect_error(
    generalize(
      "y", "x",
      Z = list(none, none),
      D = list(G, igraph::graph_from_literal(x -+ y))
    ),
    "must be the variables of the causal diagram"
  )
  cyclic <- igraph::graph_from_literal(x -+ y, y -+ x)
  expect_error(
    generalize("y", "x", Z = list(none), D = list(cyclic)),
    "Graph 'D[[1]]' is not a DAG.",
    fixed = TRUE
  )
  expect_error(
    generalize("y", "x", Z = list(none), D = list(G), primes = NA),
    "Argument 'primes'"
  )
})

test_that("transport() and meta_transport() check their arguments", {
  D <- with_selection(checks_dag())
  expect_type(transport("y", "x", D = D), "character")
  expect_error(
    transport("S", "x", D = D),
    "Set 'y' cannot contain selection variables: S.",
    fixed = TRUE
  )
  expect_error(transport("y", "x", z = "S", D = D), "Set 'z' cannot contain")
  expect_error(transport("y", "q", D = D), "Set 'x' contains variables not present")
  expect_error(transport("y", "x", D = list(D)), "must be an igraph graph")
  expect_error(transport("y", "x", D = D, steps = "yes"), "Argument 'steps'")
  expect_error(
    transport("y", "x", D = with_selection(checks_dag(), "y", "S")),
    "cannot have incoming edges"
  )
  expect_type(meta_transport("y", "x", D = list(D, D)), "character")
  expect_error(meta_transport("y", "x", D = D), "nonempty list of graphs")
  expect_error(meta_transport("S", "x", D = list(D, D)), "cannot contain selection")
  expect_error(
    meta_transport("y", "x", D = list(D, igraph::graph_from_literal(x -+ y))),
    "must be the variables of the causal diagram"
  )
})

test_that("aux_effect() checks its arguments", {
  G <- checks_dag()
  expect_error(aux_effect("y", "x", "q", G), "Set 'z' contains variables not present")
  expect_error(aux_effect("y", "x", 1, G), "Argument 'z'")
  expect_error(aux_effect("y", "x", "w", 1), "must be an igraph graph")
  # A character string is a graph in the syntax of dosearch.
  expect_error(aux_effect("y", "x", "w", "G"), "Set 'y' contains variables not present")
  expect_error(
    aux_effect("y", "x", "w", with_selection(G)),
    "cannot contain selection variables"
  )
  expect_error(aux_effect("y", "x", "w", G, expr = NA), "Argument 'expr'")
})

test_that("surrogate_outcome() checks the experiments", {
  G <- igraph::graph_from_literal(W -+ X, X -+ Z, Z -+ Y, W -+ Y)
  S <- list(list(Z = "X", W = "Z"))
  expect_identical(
    surrogate_outcome("Y", "X", S, G),
    "\\sum_{W,Z}P(Y|W,Z)P_{X}(Z)P(W)"
  )
  expect_error(surrogate_outcome("Y", "X", list(), G), "nonempty list")
  expect_error(surrogate_outcome("Y", "X", list("X"), G), "elements 'Z' and 'W'")
  expect_error(
    surrogate_outcome("Y", "X", list(list(Z = "X")), G),
    "elements 'Z' and 'W'"
  )
  expect_error(
    surrogate_outcome("Y", "X", list(list(Z = "X", W = character(0))), G),
    "Argument 'S[[1]]$W' must contain at least one variable.",
    fixed = TRUE
  )
  expect_error(
    surrogate_outcome("Y", "X", list(list(Z = "Q", W = "Z")), G),
    "Set 'S[[1]]$Z' contains variables not present",
    fixed = TRUE
  )
  expect_error(
    surrogate_outcome("Y", "X", list(list(Z = "X", W = "X")), G),
    "not disjoint"
  )
  expect_error(surrogate_outcome("Y", "Y", S, G), "not disjoint")
})

test_that("recover() checks the selection variable", {
  G <- legacy_fixtures()$recover$G
  expect_type(recover("Y", "X", G), "character")
  expect_error(
    recover("S", "X", G),
    "Set 'y' cannot contain selection variables: S.",
    fixed = TRUE
  )
  expect_error(recover("Y", "Q", G), "Set 'x' contains variables not present")
  expect_error(
    recover("Y", "X", G + igraph::edges(c("S", "Y"))),
    "cannot have children"
  )
  expect_error(
    recover("Y", "X", igraph::graph_from_literal(X -+ Y)),
    "No selection variables"
  )
  expect_error(recover("Y", "X", G, steps = NA), "Argument 'steps'")
})

test_that("verma_constraints() checks the graph", {
  expect_error(verma_constraints(list()), "must be an igraph graph")
  expect_error(verma_constraints(igraph::make_empty_graph(0)), "at least one vertex")
  expect_error(
    verma_constraints(igraph::graph_from_literal(x -+ y, y -+ x)),
    "not a DAG"
  )
  expect_error(
    verma_constraints(igraph::make_graph(c("x", "y"), directed = FALSE)),
    "must be directed"
  )
})

test_that("get_expression() checks its arguments", {
  P <- causal_effect("y", "x", G = checks_dag(), expr = FALSE)
  expect_identical(get_expression(P), causal_effect("y", "x", G = checks_dag()))
  expect_error(get_expression(list()), "class 'probability'")
  expect_error(get_expression(NULL), "class 'probability'")
  expect_error(get_expression(P, primes = 1), "Argument 'primes'")
})

test_that("parse_graphml() checks its arguments", {
  expect_error(parse_graphml(1), "single file name")
  expect_error(parse_graphml(c("a", "b")), "single file name")
  expect_error(parse_graphml(tempfile()), "does not exist")
  file <- tempfile(fileext = ".graphml")
  writeLines("<graphml/>", file)
  on.exit(unlink(file), add = TRUE)
  expect_error(parse_graphml(file, format = "other"), "should be one of")
  expect_error(parse_graphml(file, use.names = NA), "Argument 'use.names'")
  expect_error(parse_graphml(file, use.names = FALSE), "Argument 'nodes'")
  expect_error(
    parse_graphml(file, nodes = c("a", "a"), use.names = FALSE),
    "duplicated variables"
  )
})
