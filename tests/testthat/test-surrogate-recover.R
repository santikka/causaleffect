# Numerical checks of surrogate_outcome() and recover() on random structural
# causal models.

skip_if_not_installed("igraph")

test_that("surrogate outcome formulas equal the effects", {
  with_seed(20261201, {
    identified <- 0
    for (k in seq_len(80)) {
      g <- random_admg(sample(3:5, 1), p_bidirected = stats::runif(1, 0.1, 0.4))
      v <- sample(g$nodes)
      y <- v[1]
      x <- v[1 + seq_len(sample(1:min(2, length(v) - 1), 1))]
      S <- random_experiments(g, sample(1:2, 1))
      identified <- identified + expect_correct_surrogate(g, y, x, S, seed = k)
    }
    expect_gt(identified, 40)
  })
})

test_that("selection bias recovery formulas equal the effects", {
  with_seed(20261202, {
    recovered <- 0
    for (k in seq_len(120)) {
      g <- random_admg(sample(3:5, 1), p_bidirected = stats::runif(1, 0.1, 0.4))
      v <- sample(g$nodes)
      y <- v[1]
      x <- v[1 + seq_len(sample(1:min(2, length(v) - 1), 1))]
      gs <- with_selection_vertex(g, sample(g$nodes, sample(1:2, 1)))
      G <- igraph::set_vertex_attr(
        admg_to_igraph(gs), "description", index = "S", value = "S"
      )
      P <- recover(y, x, G, expr = FALSE, stop_on_nonid = FALSE)
      if (is.null(P)) {
        next
      }
      recovered <- recovered + 1
      expect_lt(
        max_recovery_error(P, with_seed(k, random_scm(gs)), y, x),
        1e-8,
        label = sprintf(
          "Error of the recovery of %s",
          describe_query(y, x, NULL)
        )
      )
      w <- expression_weights(selection_as_variable(P, "S"))
      expect_identical(w[names(w) != "S"], stats::setNames(1, y))
    }
    expect_gt(recovered, 15)
  })
})

test_that("identify() compares sets, not their order", {
  # The c-factor of {a, b} is trivially computable from itself. With the
  # vertices of C in another order, the comparison of A and T used to report
  # the c-factor as not identifiable.
  G <- igraph::graph_from_literal(a -+ b)
  G <- prepare_graph(G, "G")$graph
  Q <- probability(var = c("a", "b"))
  res <- identify(c("b", "a"), c("a", "b"), Q, G, c("a", "b"), list())
  expect_true(res$tree$call$id)
  expect_identical(res$tree$call$line, 9)
})

test_that("recover() records the ancestors of the selection variable", {
  G <- igraph::graph_from_literal(
    W_1 -+ X, W_2 -+ X, X -+ Y, W_2 -+ S, Y -+ E,
    W_1 -+ W_2, W_2 -+ W_1, W_1 -+ Y, Y -+ W_1,
    simplify = FALSE
  )
  G <- igraph::set_edge_attr(G, "description", 6:9, "U")
  G <- igraph::set_vertex_attr(G, "description", "S", "S")
  res <- recover("Y", "X", G, steps = TRUE)
  call_names <- function(tree) {
    c(names(tree$call), unlist(lapply(tree$branch, call_names)))
  }
  fields <- call_names(res$steps)
  expect_true("an.s" %in% fields)
  expect_false("and.s" %in% fields)
})

test_that("experimental terms show all the interventions of their experiment", {
  # The derivation needs only do(v1), but the experiment intervened on v1 and
  # v3, and v3 does not affect v2.
  g <- list(
    nodes = c("v1", "v3", "v2"),
    from = "v1",
    to = "v2",
    bi_from = character(0),
    bi_to = character(0)
  )
  G <- admg_to_igraph(g)
  S <- list(list(Z = c("v1", "v3"), W = "v2"))
  expect_identical(surrogate_outcome("v2", "v1", S, G), "P_{v1,v3}(v2)")
  expect_true(expect_correct_surrogate(g, "v2", "v1", S, seed = 1))
})

test_that("full_intervention() applies the rules of do-calculus", {
  # x -> w -> y with z -> w: z affects w, so P_x(y) is not P_{x,z}(y).
  G <- prepare_causal_graph(
    igraph::graph_from_literal(x -+ w, w -+ y, z -+ w)
  )$graph
  topo <- c("x", "z", "w", "y")
  term <- probability(var = "y", do = "x")
  expect_identical(full_intervention(term, c("x", "z"), G, topo), term)
  # An intervention that does not reach the outcome is added by rule 3.
  term <- probability(var = "w", do = "x")
  G <- prepare_causal_graph(
    igraph::graph_from_literal(x -+ w, w -+ y, y -+ z)
  )$graph
  topo <- c("x", "w", "y", "z")
  expect_identical(
    full_intervention(term, c("x", "z"), G, topo)$do,
    c("x", "z")
  )
  # Conditioning on z is exchanged for intervening on it by rule 2.
  term <- probability(var = "y", cond = "z", do = "x")
  G <- prepare_causal_graph(
    igraph::graph_from_literal(x -+ y, z -+ y)
  )$graph
  topo <- c("x", "z", "y")
  out <- full_intervention(term, c("x", "z"), G, topo)
  expect_identical(out$do, c("x", "z"))
  expect_identical(out$cond, character(0))
})
