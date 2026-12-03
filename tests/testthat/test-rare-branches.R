# Skip all tests on CRAN
if (!identical(Sys.getenv("NOT_CRAN"), "true")) return()

# Branches of the identification, transport and recovery algorithms that
# the random tests seldom reach. The graphs were found by a coverage-guided
# search over random queries and reduced to graphs that still reach the
# branch. Every identified expression is checked against random structural
# causal models (helper-scm.R), and the expected expressions guard against
# unnoticed changes. All graphs are character strings, so the tests need
# neither igraph nor caugi.

# The ADMG of the graph string `G` as a list for the helpers of helper-scm.R.
as_admg <- function(G) {
  g <- prepare_graph(G, "G")$graph
  list(nodes = g$nodes, from = g$from, to = g$to, bi_from = g$bi_from, bi_to = g$bi_to)
}

# The graph string `G` with a selection variable S_v pointing to each vertex
# v of `selected`.
with_selection_edges <- function(G, selected) {
  paste(c(G, paste0("S_", selected, " -> ", selected, recycle0 = TRUE)), collapse = "; ")
}

# Largest difference between the expression `P` and the effect of `x` on `y`
# given `z` over three random models of `G`. `sources` holds, for each source
# domain, the vertices whose mechanisms differ from the target domain.
model_error <- function(P, G, y, x, z = character(0), sources = list()) {
  g <- as_admg(G)
  errors <- vapply(1:3, function(seed) {
    target <- with_seed(seed, random_scm(g))
    scms <- c(
      list(target),
      lapply(seq_along(sources), function(i) {
        with_seed(100 * i + seed, source_scm(target, sources[[i]]))
      })
    )
    max_effect_error(P, scms, y, x, z)
  }, numeric(1))
  max(errors)
}

# causal_effect() ----------------------------------------------------------

test_that("simplified expressions of rare shapes equal the effects", {
  cases <- list(
    # The procedure of Tikka and Karvanen with an outcome that no other
    # variable affects.
    list(
      G = "v4; v2; v3; v1; v1 -> v4; v2 -> v4; v1 <-> v2",
      y = c("v3", "v4"), x = "v2", z = character(0),
      simplifier = "tk", order_strategy = "igraph", prune = FALSE,
      expected = "P(v3)\\sum_{v1}P(v4|v2,v1)P(v1)"
    ),
    # parse_expression() drops a term summed over its own variable.
    list(
      G = paste(
        "v7; v1; v2; v4; v6; v5; v3; v1 -> v3; v1 -> v5; v2 -> v6;",
        "v3 -> v5; v3 -> v6; v4 -> v6; v2 <-> v5"
      ),
      y = "v3", x = c("v7", "v4", "v2"), z = c("v6", "v5"),
      simplifier = "tk", order_strategy = "simplify", prune = TRUE,
      expected = paste0(
        "\\frac{P(v5|v3)P(v6|v2,v4,v3)P(v3)}",
        "{\\sum_{v3}P(v5|v3)P(v6|v2,v4,v3)P(v3)}"
      )
    ),
    # A join of the summation simplifier fails its second separation test.
    list(
      G = "v5; v4; v6; v1; v3; v7; v2; v1 -> v6; v2 -> v3; v2 -> v6; v1 <-> v3",
      y = c("v3", "v6"), x = c("v4", "v1", "v5"), z = "v7",
      simplifier = "sums", order_strategy = "simplify", prune = FALSE,
      expected = "\\sum_{v2}P(v3|v2)P(v6|v1,v2)P(v2)"
    ),
    # cancel_out() moves the summation of a single remaining numerator
    # factor into the factor.
    list(
      G = "v5; v3; v2; v6; v4; v1; v3 -> v4; v4 -> v5; v1 <-> v5; v3 <-> v5",
      y = "v5", x = c("v3", "v6"), z = c("v2", "v1"),
      simplifier = "sums", order_strategy = "igraph", prune = FALSE,
      expected = paste0(
        "\\frac{\\sum_{v4}P(v4|v3)\\sum_{v3}P(v5|v3,v1,v4)P(v3)}",
        "{\\sum_{v4,v5}P(v4|v3)\\sum_{v3}P(v5|v3,v1,v4)P(v3)}"
      )
    ),
    # tian_factor() forms the factor of a vertex with an empty conditioning
    # set from a factorization summed over an earlier vertex.
    list(
      G = paste(
        "v5; v3; v2; v6; v4; v1; v2 -> v5; v3 -> v4; v4 -> v5;",
        "v1 <-> v5; v2 <-> v3; v3 <-> v5"
      ),
      y = "v5", x = c("v3", "v6"), z = c("v2", "v1"),
      simplifier = "sums", order_strategy = "igraph", prune = FALSE,
      expected = paste0(
        "\\frac{\\sum_{v4}P(v4|v3)\\sum_{v3}P(v5|v3,v2,v1,v4)P(v3|v2)}",
        "{\\sum_{v4,v5}P(v4|v3)\\sum_{v3}P(v5|v3,v2,v1,v4)P(v3|v2)}"
      )
    ),
    # deconstruct() meets a quotient with a summation of its own.
    list(
      G = "v6; v4; v1; v3; v2; v5; v2 -> v4; v4 -> v5; v5 -> v6; v2 <-> v5; v2 <-> v6",
      y = "v6", x = c("v2", "v5", "v4"), z = c("v1", "v3"),
      simplifier = "tk", order_strategy = "igraph", prune = FALSE,
      expected = paste0(
        "\\frac{\\sum_{v2}P(v6|v2,v4,v5)P(v5|v2,v4)P(v2)}",
        "{\\sum_{v2}P(v5|v2,v4)P(v2)}"
      )
    ),
    # deconstruct() meets a quotient without summations inside a quotient
    # whose numerator has a summation.
    list(
      G = paste(
        "v8; v5; v4; v3; v2; v7; v1; v1 -> v4; v3 -> v5; v4 -> v5; v5 -> v7;",
        "v7 -> v8; v1 <-> v5; v1 <-> v7; v1 <-> v8"
      ),
      y = c("v5", "v4"), x = c("v2", "v3", "v1"), z = "v8",
      simplifier = "sums", order_strategy = "igraph", prune = TRUE,
      expected = paste0(
        "\\frac{\\sum_{v7}\\frac{P(v4|v1)\\sum_{v1}P(v8|v3,v1,v4,v7)P(v7|v3,v1,v4)P(v1)",
        "\\sum_{v1}P(v7|v3,v1,v4,v5)P(v5|v3,v1,v4)P(v1)}{\\sum_{v1}P(v7|v3,v1,v4)P(v1)}}",
        "{\\sum_{v4,v7}P(v4|v1)\\sum_{v1}P(v8|v3,v1,v4,v7)P(v7|v3,v1,v4)P(v1)}"
      )
    ),
    # Line 3 of the pruning algorithm removes a vertex from a factorized
    # distribution.
    list(
      G = paste(
        "v7; v4; v1; v6; v3; v5; v1 -> v4; v3 -> v5; v4 -> v6; v5 -> v6;",
        "v1 <-> v3; v3 <-> v4; v3 <-> v6"
      ),
      y = c("v7", "v6"), x = c("v3", "v5"), z = character(0),
      simplifier = "sums", order_strategy = "igraph", prune = TRUE,
      expected = paste0(
        "P(v7)\\sum_{v1,v4}P(v4|v1)P(v1)",
        "\\sum_{v3,v1}P(v6|v1,v3,v4,v5)P(v3|v1,v4)P(v1|v4)"
      )
    )
  )
  for (case in cases) {
    P <- with_simplifier(case$simplifier, causal_effect(
      case$y, case$x, case$z,
      G = case$G, expr = FALSE, simplify = TRUE, prune = case$prune,
      order_strategy = case$order_strategy
    ))
    expect_identical(get_expression(P), case$expected)
    expect_lt(model_error(P, case$G, case$y, case$x, case$z), 1e-8)
  }
})

test_that("the order strategy keeps the order when no round is entangled", {
  G <- paste(
    "v2; v3; v4; v1; v5; v1 -> v2; v1 -> v5; v2 -> v3; v3 -> v4; v4 -> v5;",
    "v1 <-> v2; v2 <-> v5"
  )
  P <- causal_effect("v5", c("v4", "v2"), G = G, expr = FALSE)
  expect_identical(
    get_expression(P),
    "\\sum_{v1}\\sum_{v2}P(v5|v1,v2,v4)P(v2|v1)P(v1)"
  )
  expect_identical(
    causal_effect("v5", c("v4", "v2"), G = G, order_strategy = "igraph"),
    get_expression(P)
  )
  expect_lt(model_error(P, G, "v5", c("v4", "v2")), 1e-8)
})

test_that("Tian factors of a district whose last condition follows no summed vertex", {
  # The effect is not identifiable, but the derivation forms the factors of a
  # factorized distribution before it reaches the hedge.
  G <- paste(
    "v2; v1; v5; v3; v4; v6; v1 -> v2; v1 -> v4; v2 -> v6; v3 -> v5; v4 -> v6;",
    "v5 -> v6; v1 <-> v6; v2 <-> v3; v3 <-> v4; v4 <-> v6"
  )
  expect_null(causal_effect(
    c("v6", "v5"), c("v4", "v2"),
    G = G, expr = FALSE, simplify = TRUE, prune = TRUE,
    order_strategy = "igraph", stop_on_nonid = FALSE
  ))
})

# Transport and z-identification ------------------------------------------

test_that("transport formulas of rare shapes equal the effects", {
  cases <- list(
    # simplify_expression() cancels the trailing factors of a denominator
    # without summations. Without selection variables the source domain is
    # the target domain, where the experiment on v3 is available.
    list(
      G = "v3; v2; v1; v4; v1 -> v3; v2 -> v4; v3 -> v4; v2 <-> v3; v3 <-> v4",
      y = c("v4", "v2"), x = "v3", selected = character(0),
      expected = "P_{v3}(v4|v2)P^*(v2)"
    ),
    # simplify_expression() keeps a single factor left after the leading
    # summed factors are removed, and drops the last factor of a numerator
    # whose denominator is a single term.
    list(
      G = "v4; v5; v2; v3; v1; v1 -> v3; v2 -> v4; v3 -> v4; v1 <-> v2; v1 <-> v4",
      y = c("v2", "v4"), x = c("v1", "v3", "v5"), selected = c("v4", "v1", "v5"),
      expected = "\\sum_{v1}P^*(v4|v2,v1,v3)P^*(v1|v2)P^*(v2)"
    ),
    # simplify_expression() leaves a product with a summed child as it is.
    list(
      G = "v6; v1; v7; v8; v9; v3; v4; v3 -> v4; v4 -> v6; v3 <-> v6",
      y = c("v6", "v8"), x = c("v4", "v9"), selected = c("v6", "v1", "v7"),
      expected = "\\sum_{v3}P^*(v6|v3,v4)P^*(v3)P^*(v8)"
    )
  )
  for (case in cases) {
    s <- paste0("S_", case$selected, recycle0 = TRUE)
    P <- transport(
      case$y, case$x,
      D = with_selection_edges(case$G, case$selected), selection = s,
      expr = FALSE
    )
    expect_identical(get_expression(P), case$expected)
    expect_lt(
      model_error(P, case$G, case$y, case$x, sources = list(case$selected)),
      1e-8
    )
  }
})

test_that("z-identification formulas of rare shapes equal the effects", {
  cases <- list(
    # An experiment on v5 turns a quotient of the factorization into an
    # experimental quotient (activate_interventions()).
    list(
      G = paste(
        "v6; v5; v4; v3; v2; v2 -> v6; v3 -> v4; v4 -> v5; v4 -> v6; v5 -> v6;",
        "v3 <-> v5; v4 <-> v6; v5 <-> v6"
      ),
      y = c("v6", "v2"), x = "v5", z = "v5",
      expected = paste0(
        "\\sum_{v3,v4}P_{v5}(v6|v3,v2,v4)",
        "\\frac{P(v4|v3)P(v3)}{\\sum_{v4}P(v4|v3)P(v3)}P(v2)P(v3)"
      )
    ),
    # simplify_expression() reduces a numerator to a single term carrying
    # the summations of the numerator.
    list(
      G = paste(
        "v8; v5; v1; v2; v4; v9; v3; v1 -> v2; v2 -> v3; v3 -> v4; v4 -> v5;",
        "v5 -> v8; v1 <-> v4; v2 <-> v8; v3 <-> v4; v3 <-> v8"
      ),
      y = c("v8", "v2"), x = c("v9", "v3", "v5"), z = c("v5", "v9", "v1"),
      expected = paste0(
        "\\sum_{v1}\\sum_{v3,v4}P(v8|v1,v2,v3,v4,v5)P(v4|v1,v2,v3)",
        "P(v3|v2)P(v2|v1)P(v1)"
      )
    ),
    # simplify_expression() keeps a numerator with several factors left.
    list(
      G = "v3; v4; v1; v2; v5; v1 -> v5; v2 -> v3; v3 -> v5; v1 <-> v2; v2 <-> v5",
      y = "v5", x = c("v4", "v1", "v2"), z = c("v4", "v3", "v2"),
      expected = "\\sum_{v3}\\left(\\sum_{v2}P(v5|v1,v2,v3)P(v2|v1)\\right)P(v3|v2)"
    ),
    # Line 8 forms the factors of a c-component of a factorized
    # distribution as quotients of its marginals (parse_joint()).
    list(
      G = paste(
        "v1; v2; v6; v7; v5; v3; v1 -> v2; v2 -> v5; v3 -> v5; v5 -> v6;",
        "v1 <-> v3; v1 <-> v5; v5 <-> v6"
      ),
      y = c("v6", "v2"), x = c("v7", "v5", "v3"), z = c("v7", "v5")
    ),
    # simplify_expression() simplifies the numerator and the denominator of
    # such a quotient.
    list(
      G = paste(
        "v2; v3; v4; v5; v1; v1 -> v4; v2 -> v3; v3 -> v5; v4 -> v5;",
        "v1 <-> v5; v2 <-> v4; v2 <-> v5"
      ),
      y = "v5", x = c("v1", "v2", "v4"), z = c("v4", "v3", "v2")
    )
  )
  for (case in cases) {
    P <- aux_effect(case$y, case$x, case$z, case$G, expr = FALSE)
    expect_true(is_identified(P))
    if (!is.null(case$expected)) {
      expect_identical(get_expression(P), case$expected)
    }
    expect_lt(model_error(P, case$G, case$y, case$x), 1e-8)
  }
})

# Surrogate outcomes ---------------------------------------------------------

test_that("surrogate outcome formulas of rare shapes equal the effects", {
  cases <- list(
    # Line 9 forms the Tian factors of a factorized distribution.
    list(
      G = "v7; v4; v3; v8; v1; v1 -> v7; v3 -> v4; v4 -> v7; v1 <-> v3; v3 <-> v7",
      y = c("v8", "v7"), x = c("v3", "v1"),
      S = list(list(Z = "v8", W = "v7"), list(Z = "v1", W = c("v4", "v3"))),
      expected = paste0(
        "\\sum_{v4}\\frac{\\sum_{v3}P(v7|v3,v1,v4)P(v1|v3)P(v3)}",
        "{\\sum_{v3}P(v1|v3)P(v3)}P(v4|v3)P(v8)"
      )
    ),
    # so_factorize() removes the domains of the terms of a quotient.
    list(
      G = paste(
        "v3; v1; v7; v2; v5; v6; v4; v1 -> v3; v2 -> v4; v3 -> v4;",
        "v1 <-> v2; v1 <-> v4"
      ),
      y = "v4", x = c("v2", "v1", "v6"),
      S = list(
        list(Z = "v7", W = c("v4", "v6")),
        list(Z = "v5", W = "v6"),
        list(Z = "v7", W = c("v5", "v2"))
      ),
      expected = paste0(
        "\\sum_{v3}\\frac{\\sum_{v1}P(v4|v1,v2,v3)P(v2|v1)P(v1)}",
        "{\\sum_{v1}P(v2|v1)P(v1)}P(v3|v1)"
      )
    ),
    # so_factorize() splits an experimental term whose variables an
    # experiment measures only in part.
    list(
      G = "v3; v4; v2; v5; v1; v1 -> v4; v2 -> v3; v1 <-> v3",
      y = c("v1", "v3"), x = c("v2", "v4"),
      S = list(list(Z = "v2", W = c("v3", "v4")), list(Z = c("v1", "v4"), W = "v5")),
      expected = "P_{v2}(v3|v1)P(v1)"
    ),
    # full_intervention() leaves a term whose interventions are not all
    # among those of the experiment.
    list(
      G = "v1; v4; v5; v3; v2; v2 -> v3; v3 -> v5; v4 -> v5; v2 <-> v5",
      y = c("v2", "v5"), x = c("v1", "v3", "v4"),
      S = list(list(Z = "v5", W = c("v2", "v1")), list(Z = "v4", W = "v5")),
      expected = "P_{v4}(v5|v2,v3)P_{v4}(v2)"
    ),
    # An experiment measures all of the outcomes in a graph without edges.
    list(
      G = "v4; v6; v7; v5; v3; v1",
      y = c("v7", "v1"), x = c("v4", "v3", "v5"),
      S = list(list(Z = c("v7", "v3"), W = c("v1", "v5"))),
      expected = "P(v7,v1)"
    ),
    # A call on a single c-component skips the s-components of the other
    # domains (g_district), and an experiment identifies the effect.
    list(
      G = "v2; v3; v4; v1; v5; v1 -> v4; v2 -> v4; v3 -> v4; v2 <-> v4",
      y = c("v1", "v4"), x = "v2",
      S = list(list(Z = c("v2", "v1"), W = "v4"), list(Z = c("v3", "v5"), W = c("v4", "v2"))),
      expected = "\\sum_{v3}P_{v2,v1}(v4|v3)P(v1)P(v3)"
    ),
    # Line 10 fails in a source domain whose c-component contains a selection
    # variable, and another experiment identifies the effect.
    list(
      G = "v4; v3; v5; v2; v1; v1 -> v3; v3 -> v4; v4 -> v5; v3 <-> v5",
      y = "v5", x = c("v2", "v1", "v4"),
      S = list(
        list(Z = "v1", W = c("v3", "v2")),
        list(Z = c("v2", "v4"), W = "v5"),
        list(Z = "v1", W = c("v2", "v5"))
      ),
      expected = "P_{v2,v4}(v5)"
    ),
    # Line 10 forms the factors of a c-component of a factorized
    # distribution as quotients of its marginals (parse_joint()).
    list(
      G = paste(
        "v5; v1; v2; v4; v6; v7; v3; v8; v1 -> v6; v2 -> v7; v3 -> v4; v4 -> v7;",
        "v6 -> v7; v7 -> v8; v1 <-> v2; v1 <-> v3; v2 <-> v4; v3 <-> v7"
      ),
      y = c("v6", "v8"), x = c("v1", "v3", "v4"),
      S = list(
        list(Z = "v1", W = "v4"),
        list(Z = "v6", W = "v8"),
        list(Z = c("v5", "v8"), W = c("v7", "v4"))
      )
    )
  )
  for (case in cases) {
    P <- surrogate_outcome(case$y, case$x, case$S, case$G, expr = FALSE)
    expect_true(is_identified(P))
    if (!is.null(case$expected)) {
      expect_identical(get_expression(P), case$expected)
    }
    expect_lt(model_error(P, case$G, case$y, case$x), 1e-8)
  }
})

test_that("full_intervention() keeps a term when rule 2 does not apply", {
  # z confounds y, so conditioning on z cannot be exchanged for do(z).
  G <- prepare_causal_graph("x -> y; z -> y; z <-> y")$graph
  term <- probability(var = "y", cond = "z", do = "x")
  expect_identical(full_intervention(term, c("x", "z"), G, c("x", "z", "y")), term)
})

# Selection bias recovery ----------------------------------------------------

test_that("Identify() restricts the c-factor to the ancestors of C (case iii)", {
  # The c-component {w, x, y} contains w, which is an ancestor of y only
  # through q outside it. Identify() first restricts the c-factor to the
  # ancestors {x, y} of y, where y forms a c-component of its own.
  G <- "r; w; q; x; y; w -> q; q -> x; x -> y; w <-> x; w <-> y; r -> S"
  res <- recover("y", "x", G, selection = "S", steps = TRUE)
  lines <- function(tree) c(tree$call$line, unlist(lapply(tree$branch, lines)))
  expect_true(all(c(11, 9) %in% lines(res$steps)))
  P <- recover("y", "x", G, selection = "S", expr = FALSE)
  g <- with_selection_vertex(as_admg("r; w; q; x; y; w -> q; q -> x; x -> y; w <-> x; w <-> y"), "r")
  for (seed in 1:3) {
    expect_lt(max_recovery_error(P, with_seed(seed, random_scm(g)), "y", "x"), 1e-8)
  }
})

test_that("RC divides by the product of several c-factors", {
  # The c-components {v1} and {v3} have no ancestors of S, so RC divides by
  # their product before the c-component {v2, v4}, which contains the parent
  # v2 of S, ends the recovery.
  G <- "v1; v2; v4; v3; S; v1 -> v4; v2 -> v3; v3 -> v4; v2 -> S; v2 <-> v4"
  res <- recover("v4", "v1", G, selection = "S", steps = TRUE, stop_on_nonid = FALSE)
  expect_false(res$id)
  line_6 <- res$steps$branch[[1]]
  expect_identical(line_6$call$line, 6)
  expect_setequal(line_6$call$c.set, c("v1", "v3"))
})

# Helpers ---------------------------------------------------------------------

test_that("msep() does not separate sets that share a variable outside z", {
  G <- prepare_causal_graph("a -> b; b -> c")$graph
  expect_false(msep(G, c("a", "b"), c("b", "c"), character(0)))
  # A shared variable in z is removed from both sets first.
  expect_true(msep(G, c("a", "b"), c("b", "c"), "b"))
})

# Regressions -----------------------------------------------------------------

test_that("transport formulas keep the factor of the first vertex of a c-component", {
  # simplify_expression() returned NULL for a single-term numerator whose
  # denominator sums to one, and trmz() and trso() then dropped that Tian
  # factor. Without experiments or selection variables every function
  # reduces to ID, whose expression for this graph is correct.
  G <- "v1; v2; v4; v5; v6; v1 -> v4; v2 -> v5; v4 -> v6; v5 -> v6; v1 <-> v2; v1 <-> v6; v2 <-> v4"
  formulas <- list(
    id = causal_effect("v6", "v5", G = G, expr = FALSE),
    generalize = generalize("v6", "v5", Z = list(character(0)), D = list(G), expr = FALSE),
    transport = transport("v6", "v5", D = G, expr = FALSE),
    aux_effect = aux_effect("v6", "v5", "v4", G, expr = FALSE),
    surrogate_outcome = surrogate_outcome(
      "v6", "v5", list(list(Z = "v4", W = "v1")), G,
      expr = FALSE
    )
  )
  for (name in names(formulas)) {
    expect_lt(model_error(formulas[[name]], G, "v6", "v5"), 1e-8, label = name)
  }
  P <- meta_transport("v6", "v5", D = list(G, G), expr = FALSE)
  expect_lt(model_error(P, G, "v6", "v5", sources = list(character(0), character(0))), 1e-8)
})
