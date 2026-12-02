skip_if_not_installed("igraph")

bow_arc <- function(selection = FALSE) {
  G <- igraph::graph_from_literal(X -+ Y, X -+ Y, Y -+ X, simplify = FALSE)
  G <- igraph::set_edge_attr(G, "description", 2:3, "U")
  if (selection) {
    G <- G + igraph::vertices("S", description = "S")
    G <- G + igraph::edges(c("S", "Y"), description = NA)
  }
  G
}

test_that("the earlier function names are aliases of the snake case names", {
  expect_identical(aux.effect, aux_effect)
  expect_identical(causal.effect, causal_effect)
  expect_identical(get.expression, get_expression)
  expect_identical(meta.transport, meta_transport)
  expect_identical(parse.graphml, parse_graphml)
  expect_identical(surrogate.outcome, surrogate_outcome)
  expect_identical(verma.constraints, verma_constraints)
})

test_that("simp is removed from the transport functions and renamed in causal_effect()", {
  for (fun in list(generalize, transport, meta_transport, aux_effect, recover)) {
    expect_false("simp" %in% names(formals(fun)))
  }
  expect_true("simplify" %in% names(formals(causal_effect)))
  G <- igraph::graph_from_literal(x -+ y, w -+ x, w -+ z, z -+ y)
  expect_identical(
    causal_effect("y", "x", G = G, simplify = TRUE),
    "\\sum_{w}P(y|w,x)P(w)"
  )
})

test_that("non-transportable effects give the same values as in causal_effect()", {
  D <- bow_arc(selection = TRUE)
  cases <- list(
    transport = function(...) transport("Y", "X", D = D, ...),
    meta_transport = function(...) meta_transport("Y", "X", D = list(D, D), ...)
  )
  for (name in names(cases)) {
    fun <- cases[[name]]
    expect_error(fun(), "Not transportable.", fixed = TRUE)
    expect_identical(fun(stop_on_nonid = FALSE), "", info = name)
    expect_null(fun(expr = FALSE, stop_on_nonid = FALSE), info = name)
    for (expr in c(TRUE, FALSE)) {
      result <- fun(expr = expr, steps = TRUE, stop_on_nonid = FALSE)
      expect_false(result$id, info = name)
      expect_s3_class(result$P, "probability")
      expect_length(result$P$var, 0)
    }
  }
})

test_that("aux_effect() reports non-identifiable effects", {
  G <- bow_arc()
  expect_error(
    aux_effect("Y", "X", character(0), G),
    "Not identifiable.",
    fixed = TRUE
  )
  expect_identical(
    aux_effect("Y", "X", character(0), G, stop_on_nonid = FALSE),
    ""
  )
})

test_that("both identification algorithms record the c-component of a hedge", {
  G <- causal_fixtures()$nonidentifiable$graph$igraph
  for (prune in c(FALSE, TRUE)) {
    result <- causal_effect(
      "y",
      "x",
      G = G,
      prune = prune,
      steps = TRUE,
      stop_on_nonid = FALSE
    )
    expect_identical(result$steps$call$line, if (prune) 8 else 5)
    expect_identical(result$steps$call$s, "y")
  }
})
