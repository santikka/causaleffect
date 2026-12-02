# Skip all tests on CRAN
if (!identical(Sys.getenv("NOT_CRAN"), "true")) return()

# Expressions of the ID algorithm as described by Lodato, Hiranandani and
# Iyer (2026), "On the trajectories of the ID algorithm", arXiv:2611.25877.

skip_if_not_installed("igraph")

edge_pairs <- function(...) matrix(c(...), ncol = 2, byrow = TRUE)

trajectory_graph <- function(nodes, directed, bidirected) {
  list(
    nodes = nodes,
    from = directed[, 1],
    to = directed[, 2],
    bi_from = bidirected[, 1],
    bi_to = bidirected[, 2]
  )
}

# The graph of Example 3.1 of the paper.
cancel_graph <- function() {
  trajectory_graph(
    c("A", "X", "C", "B", "Y"),
    edge_pairs("A", "C", "C", "Y", "A", "X", "X", "B", "B", "Y"),
    edge_pairs("A", "Y", "X", "C", "X", "Y")
  )
}

# The graphs (a) and (b) of Example 3.5 of the paper.
tail_graph <- function(extra = TRUE) {
  directed <- edge_pairs(
    "H1", "Z1", "H2", "Z2", "H3", "Z3", "Z1", "Y", "Z2", "Y", "Z3", "Y"
  )
  if (extra) {
    directed <- rbind(directed, edge_pairs("Z1", "H2", "Z2", "H3"))
  }
  trajectory_graph(
    c("H1", "Z1", "H2", "Z2", "H3", "Z3", "Y"),
    directed,
    edge_pairs(
      "H1", "H2", "H2", "H3", "H1", "Z2", "H2", "Z3", "H1", "Y", "H2", "Y",
      "H3", "Y"
    )
  )
}

tail_x <- c("H1", "Z1", "H2", "Z2", "H3", "Z3")

has_quotient <- function(P) {
  P$fraction || any(vapply(P$children, has_quotient, logical(1)))
}

test_that("Tian factors have the minimal conditioning sets of Lemma 1", {
  G <- admg_to_igraph(trajectory_graph(
    c("X", "Z", "Y"),
    edge_pairs("X", "Z", "Z", "Y"),
    edge_pairs("X", "Y")
  ))
  expect_identical(
    causal_effect("Y", "X", G = G),
    "\\sum_{Z}\\left(\\sum_{X}P(Y|X,Z)P(X)\\right)P(Z|X)"
  )
  # The branch of B conditions only on its parent X, not on A.
  expect_identical(
    causal_effect("Y", c("A", "X", "C"), G = admg_to_igraph(cancel_graph())),
    "\\sum_{B}\\left(\\sum_{A,X}P(Y|A,C,X,B)P(X|A,C)P(A)\\right)P(B|X)"
  )
  G <- prepare_causal_graph(admg_to_igraph(cancel_graph()))$graph
  v <- c("A", "X", "C", "B", "Y")
  expect_identical(
    tian_sets(G, v, v, v),
    list(
      A = character(0),
      X = "A",
      C = c("A", "X"),
      B = "X",
      Y = c("A", "X", "C", "B")
    )
  )
})

test_that("entangled rounds form quotients that the order strategy avoids", {
  G <- admg_to_igraph(cancel_graph())
  entangled <- c("A", "X", "C", "B", "Y")
  P <- causal_effect(
    "Y", c("A", "X", "C"),
    G = G, expr = FALSE, order_strategy = "user", order = entangled
  )
  expect_true(has_quotient(P))
  expect_identical(
    get_expression(P),
    paste0(
      "\\sum_{B}\\sum_{A}\\frac{\\sum_{X}P(Y|A,X,C,B)P(C|A,X)P(X|A)",
      "P(A)}{\\sum_{X}P(C|A,X)P(X|A)P(A)}P(A)P(B|X)"
    )
  )
  # The replay of the simplified denominator removes the quotient.
  expect_identical(
    causal_effect(
      "Y", c("A", "X", "C"),
      G = G, simplify = TRUE, order_strategy = "user", order = entangled
    ),
    "\\sum_{B}P(B|X)\\sum_{X,A}P(Y|A,X,C,B)P(X|A,C)P(A)"
  )
  P <- causal_effect("Y", c("A", "X", "C"), G = G, expr = FALSE)
  expect_false(has_quotient(P))
})

test_that("rounds that are not entangled keep their factors", {
  G <- admg_to_igraph(tail_graph(extra = FALSE))
  expect_identical(
    causal_effect("Y", tail_x, G = G),
    paste0(
      "\\sum_{H3,H2,H1}P(Y|H3,Z3,H2,Z2,H1,Z1)P(H1|H3,Z3,H2,Z2)P(H2|H3,Z3)",
      "P(H3)"
    )
  )
  expect_identical(
    causal_effect(
      "Y", tail_x,
      G = G, order_strategy = "user",
      order = c("H3", "Z3", "H2", "Z2", "H1", "Z1", "Y")
    ),
    causal_effect("Y", tail_x, G = G)
  )
  P <- causal_effect(
    "Y", tail_x,
    G = G, expr = FALSE, order_strategy = "igraph"
  )
  expect_true(has_quotient(P))
  res <- causal_effect("Y", tail_x, G = G, steps = TRUE)
  rounds <- tree_rounds(res$steps, c(6, 7))
  expect_length(rounds, 2)
  order <- c("H3", "Z3", "H2", "Z2", "H1", "Z1", "Y")
  expect_false(any(vapply(rounds, round_entangled, logical(1), topo = order)))
})

test_that("entangled rounds give nested quotients of truncated products", {
  G <- admg_to_igraph(tail_graph())
  a <- function(k) {
    f <- c(
      "P(H1)", "P(H2|H1,Z1)", "P(Z2|H1,Z1,H2)", "P(H3|H1,Z1,H2,Z2)",
      "P(Z3|H1,Z1,H2,Z2,H3)", "P(Y|H1,Z1,H2,Z2,H3,Z3)"
    )
    paste0("\\sum_{H1}", paste(rev(f[seq_len(k)]), collapse = ""))
  }
  b <- function(j) {
    paste0(
      "\\sum_{H2}\\frac{", a(j + 3), "}{", a(3), "}", a(2)
    )
  }
  expected <- paste0(
    "\\sum_{H3}\\frac{", b(3), "}{", b(2), "}", b(1)
  )
  # Only one topological order exists, and both rounds are entangled.
  expect_identical(causal_effect("Y", tail_x, G = G), expected)
  expect_identical(causal_effect("Y", tail_x, G = G, prune = TRUE), expected)
  expect_identical(
    causal_effect("Y", tail_x, G = G, order_strategy = "igraph"),
    expected
  )
})

test_that("expressions of the paper's examples equal the effects", {
  graphs <- list(cancel_graph(), tail_graph(FALSE), tail_graph(TRUE))
  queries <- list(c("A", "X", "C"), tail_x, tail_x)
  settings <- expand.grid(
    order_strategy = c("simplify", "igraph"),
    simplify = c(FALSE, TRUE),
    prune = c(FALSE, TRUE),
    stringsAsFactors = FALSE
  )
  for (k in seq_along(graphs)) {
    G <- admg_to_igraph(graphs[[k]])
    scm <- with_seed(k, random_scm(graphs[[k]]))
    for (i in seq_len(nrow(settings))) {
      P <- causal_effect(
        "Y", queries[[k]],
        G = G,
        expr = FALSE,
        simplify = settings$simplify[i],
        prune = settings$prune[i],
        order_strategy = settings$order_strategy[i]
      )
      expect_lt(max_effect_error(P, list(scm), "Y", queries[[k]]), 1e-8)
      expect_identical(expression_weights(P), c(Y = 1))
    }
  }
})

test_that("outcomes have weight one and other variables weight zero", {
  with_seed(20261128, {
    for (k in seq_len(40)) {
      q <- random_query(sample(3:6, 1))
      G <- admg_to_igraph(q$g)
      for (simplify in c(FALSE, TRUE)) {
        for (strategy in c("simplify", "igraph")) {
          P <- causal_effect(
            q$y, q$x, q$z,
            G = G, expr = FALSE, simplify = simplify, stop_on_nonid = FALSE,
            order_strategy = strategy
          )
          if (!is.null(P)) {
            w <- expression_weights(P)
            expect_setequal(names(w), q$y)
            expect_true(all(w == 1))
          }
        }
      }
    }
  })
})

test_that("the order strategy and the order are checked", {
  G <- admg_to_igraph(cancel_graph())
  x <- c("A", "X", "C")
  expect_error(
    causal_effect("Y", x, G = G, order_strategy = "other"),
    "should be one of"
  )
  expect_error(
    causal_effect("Y", x, G = G, order = c("A", "X", "C", "B", "Y")),
    "only used with order_strategy"
  )
  expect_error(
    causal_effect("Y", x, G = G, order_strategy = "user"),
    "must be given"
  )
  expect_error(
    causal_effect("Y", x, G = G, order_strategy = "user", order = c("A", "X")),
    "exactly once"
  )
  expect_error(
    causal_effect(
      "Y", x,
      G = G, order_strategy = "user", order = c("A", "X", "X", "B", "Y")
    ),
    "duplicated"
  )
  expect_error(
    causal_effect(
      "Y", x,
      G = G, order_strategy = "user", order = c("X", "A", "C", "B", "Y")
    ),
    "A must precede X"
  )
})

test_that("factor products carry out trivial sums and cancel quotients", {
  topo <- c("a", "b", "c")
  q <- list(
    a = probability(var = "a"),
    b = probability(var = "b", cond = "a"),
    c = probability(var = "c", cond = "a")
  )
  # b occurs only in its own factor.
  P <- factor_product(q, c("a", "b"), topo)
  expect_identical(P$sumset, "a")
  expect_identical(
    vapply(P$children, `[[`, character(1), "var"),
    c("c", "a")
  )
  n1 <- probability(product = TRUE, children = q[c("b", "a")], sumset = "a")
  n2 <- probability(product = TRUE, children = q, sumset = "a")
  d1 <- probability(product = TRUE, children = q["a"], sumset = character(0))
  ratios <- list(
    probability(fraction = TRUE, num = n2, den = n1),
    probability(fraction = TRUE, num = n1, den = d1)
  )
  out <- telescope(ratios)
  expect_length(out, 1)
  expect_identical(out[[1]]$num, n2)
  expect_identical(out[[1]]$den, d1)
})

test_that("simplification keeps a quotient left alone in a summation", {
  # parse_expression() used to drop the remaining factor after moving the
  # other factors out of a summation when that factor was a quotient.
  g <- tail_graph()
  G <- admg_to_igraph(g)
  scm <- with_seed(1, random_scm(g))
  x <- c("H1", "H2", "H3", "Z1", "Z2")
  for (simplify in c(FALSE, TRUE)) {
    P <- causal_effect("Y", x, "Z3", G = G, expr = FALSE, simplify = simplify)
    expect_lt(max_effect_error(P, list(scm), "Y", x, "Z3"), 1e-8)
    expect_identical(expression_weights(P), c(Y = 1))
  }
})

test_that("a quotient that reduces to its numerator keeps its summation", {
  # parse_expression() used to splice the children of such a numerator into
  # the enclosing product, which lost the summation over H3.
  g <- trajectory_graph(
    c("Z1", "Z3", "H3", "H2", "Y", "H1", "Z2"),
    edge_pairs(
      "H1", "Z1", "H2", "Z2", "H3", "Z3", "Z1", "Y", "Z2", "Y", "Z3", "Y",
      "Z1", "H2"
    ),
    edge_pairs("H1", "Y", "H2", "Y", "H3", "Y", "H2", "H3", "H2", "Z3")
  )
  G <- admg_to_igraph(g)
  scm <- with_seed(1, random_scm(g))
  x <- c("H1", "H2", "H3", "Z1", "Z2")
  for (strategy in c("simplify", "igraph")) {
    P <- causal_effect(
      "Y", x,
      G = G, expr = FALSE, simplify = TRUE, order_strategy = strategy
    )
    expect_lt(max_effect_error(P, list(scm), "Y", x), 1e-8)
    expect_identical(expression_weights(P), c(Y = 1))
  }
})

test_that("a denominator whose summations are trivial cancels", {
  # Graph (a) of Example 3.5 without H1 <-> Z2: the round is entangled, but
  # the summation over H1 in the denominator of the factor of Y is trivial.
  g <- tail_graph(extra = FALSE)
  keep <- !(g$bi_from == "H1" & g$bi_to == "Z2")
  g$bi_from <- g$bi_from[keep]
  g$bi_to <- g$bi_to[keep]
  G <- admg_to_igraph(g)
  order <- c("H3", "H1", "Z3", "Z1", "H2", "Z2", "Y")
  P <- causal_effect(
    "Y", tail_x,
    G = G, expr = FALSE, order_strategy = "user", order = order
  )
  expect_false(has_quotient(P))
  expect_identical(
    get_expression(P),
    "\\sum_{H3,H1,H2}P(Y|H3,H1,Z3,Z1,H2,Z2)P(H2|H3,H1,Z3)P(H1)P(H3)"
  )
  scm <- with_seed(2, random_scm(g))
  expect_lt(max_effect_error(P, list(scm), "Y", tail_x), 1e-8)
})
