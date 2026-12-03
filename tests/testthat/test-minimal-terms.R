# Terms of identified expressions and transport formulas depend on every
# variable outside the query that they contain.

skip_if_not_installed("igraph")

# A list representation of an ADMG for the helpers of helper-scm.R.
admg <- function(nodes, directed, bidirected = character(0)) {
  d <- matrix(directed, nrow = 2)
  b <- matrix(bidirected, nrow = 2)
  list(
    nodes = nodes,
    from = d[1, ],
    to = d[2, ],
    bi_from = b[1, ],
    bi_to = b[2, ]
  )
}

test_that("terms do not condition on the variables added by line 3", {
  # Line 3 adds v1, which reaches v3 only through v2, to the interventions.
  G <- igraph::graph_from_literal(v1 -+ v2, v2 -+ v3)
  expect_identical(causal_effect("v3", "v2", G = G), "P(v3|v2)")
  expect_identical(transport("v3", "v2", D = G), "P^*(v3|v2)")
  expect_identical(
    generalize("v3", "v2", Z = list(character(0)), D = list(G)),
    "P^*(v3|v2)"
  )
  expect_identical(aux_effect("v3", "v2", "v1", G), "P(v3|v2)")
  expect_identical(
    surrogate_outcome("v3", "v2", list(list(Z = "v1", W = "v2")), G),
    "P(v3|v2)"
  )
})

test_that("experimental terms of transport formulas are minimal", {
  # Line 3 adds v2 to the interventions, and the bidirected edge between v3
  # and v4 calls for the experiment on v3 in the source domain.
  g <- admg(c("v2", "v3", "v4"), c("v2", "v3", "v3", "v4"), c("v3", "v4"))
  D <- selection_diagram(g, "v2")
  # The factor of v4 in the c-component {v3, v4} conditions on v2, which
  # the experiment on v3 makes irrelevant (rule 1).
  expect_identical(transport("v4", "v3", D = D), "P_{v3}(v4)")
  # The experiment also intervenes on v2, which v4 does not depend on
  # (rule 3).
  g_2 <- g
  g_2$bi_from <- c(g$bi_from, "v2")
  g_2$bi_to <- c(g$bi_to, "v4")
  D_2 <- selection_diagram(g_2, "v2")
  expect_identical(transport("v4", "v3", D = D_2), "P_{v3}(v4)")
  for (h in list(g, g_2)) {
    target <- with_seed(1, random_scm(h))
    source <- with_seed(2, source_scm(target, "v2"))
    expect_true(
      expect_correct_transport(
        transport,
        "v4",
        "v3",
        list(target, source),
        D = selection_diagram(h, "v2"),
        causal_graph = admg_to_igraph(h)
      )
    )
  }
})

test_that("a Verma constraint can leave a variable outside the query", {
  # In the napkin graph, line 3 adds W1 and W2 to the interventions, and the
  # effect does not depend on W2 by a Verma constraint, although every term
  # with W2 depends on it.
  napkin <- admg(
    c("W1", "W2", "X", "Y"),
    c("W1", "W2", "W2", "X", "X", "Y"),
    c("W1", "X", "W1", "Y")
  )
  G <- admg_to_igraph(napkin)
  P <- causal_effect("Y", "X", G = G, expr = FALSE)
  expect_true("W2" %in% expression_variables(P))
  expect_identical(removable_variables(P, G, c("Y", "X")), character(0))
  expect_true(expect_correct_effect(napkin, "Y", "X"))
  expect_true(
    expect_correct_transport(
      transport,
      "Y",
      "X",
      # Without selection variables, the source domain is the target domain.
      rep(list(with_seed(1, random_scm(napkin))), 2),
      D = G,
      causal_graph = G
    )
  )
  # In the graph of Verma and Pearl, the effect of c on d does not depend on
  # a, and the expression has no quotient.
  verma <- admg(
    c("a", "b", "c", "d"),
    c("a", "b", "b", "c", "c", "d"),
    c("b", "d")
  )
  expect_identical(
    causal_effect("d", "c", G = admg_to_igraph(verma)),
    "\\sum_{b}P(d|a,b,c)P(b|a)"
  )
  expect_true(expect_correct_effect(verma, "d", "c"))
})
