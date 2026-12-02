# Skip all tests on CRAN
if (!identical(Sys.getenv("NOT_CRAN"), "true")) return()

# Tests of the summation simplifier of Lodato, Hiranandani and Iyer (2026),
# the default, selected explicitly with options(causaleffect.simplify = "sums").

# Algorithm 5 as stated in the preprint: remove the first idle condition until
# none is left.
minimize_iterative <- function(w, cond, G) {
  repeat {
    idle <- Find(function(x) msep(G, w, x, setdiff(cond, x)), cond)
    if (is.null(idle)) {
      return(cond)
    }
    cond <- setdiff(cond, idle)
  }
}

test_that("minimize_cond() finds the unique minimal conditioning set", {
  with_seed(2611, {
    for (k in seq_len(150)) {
      g <- random_admg(sample(4:7, 1), p_bidirected = 0.3)
      input <- prepare_causal_graph(admg_to_string(g))
      v <- sample(input$topo)
      w <- v[1]
      cond <- v[-1][stats::runif(length(v) - 1) < 0.6]
      single <- minimize_cond(w, cond, input$graph, input$topo)
      # The order of removal does not matter.
      for (i in 1:3) {
        expect_setequal(minimize_iterative(w, sample(cond), input$graph), single)
      }
      expect_true(msep(input$graph, w, setdiff(cond, single), single))
      for (x in single) {
        expect_false(msep(input$graph, w, x, setdiff(single, x)))
      }
    }
  })
})

test_that("simplify_sums() keeps the value of random chain-rule expressions", {
  with_seed(1118, {
    for (k in seq_len(60)) {
      g <- random_admg(sample(3:6, 1))
      input <- prepare_causal_graph(admg_to_string(g))
      topo <- input$topo
      # A chain rule in a random order conditions on later variables, which
      # the guards of simplify_sums() must handle.
      ordered <- k %% 2 == 0
      v <- if (ordered) topo else sample(topo)
      terms <- lapply(seq_along(v), function(i) {
        probability(var = v[i], cond = v[seq_len(i - 1)] %ts% topo)
      })
      sumset <- sample(topo, sample(seq_len(length(topo) - 1), 1)) %ts% topo
      P <- probability(sumset = sumset, product = TRUE, children = terms)
      S <- simplify_sums(P, topo, input$graph)
      free <- setdiff(topo, sumset)
      expect_true(all(setdiff(expression_variables(S), S$sumset) %in% free))
      # In topological order every summation can be removed: the full
      # assembly of each elimination exists, so its reduction does too
      # (Proposition 2.5 and Corollary 6.1 of the preprint).
      if (ordered) {
        expect_length(S$sumset, 0)
      }
      model <- scm_model(list(random_scm(g)))
      values <- expand.grid(rep(list(0:1), length(free)))
      names(values) <- free
      for (r in seq_len(nrow(values))) {
        val <- as.list(values[r, , drop = FALSE])
        expect_equal(
          evaluate_expression(S, val, model),
          evaluate_expression(P, val, model),
          tolerance = 1e-10
        )
      }
    }
  })
})

test_that("simplify_sums() only removes summations over a single head", {
  G <- "w -> x; x -> y; w -> y"
  input <- prepare_causal_graph(G)
  # x is not a head: the summation stays.
  P <- probability(
    sumset = "x",
    product = TRUE,
    children = list(
      probability(var = "y", cond = c("w", "x")),
      probability(var = "w")
    )
  )
  expect_identical(simplify_sums(P, input$topo, input$graph)$sumset, "x")
  # Two terms headed by w: the expression is left as it is.
  P$sumset <- "w"
  P$children <- c(P$children, list(probability(var = "w")))
  expect_identical(simplify_sums(P, input$topo, input$graph), P)
})

test_that("the summation simplifier gives the expected fixture results", {
  skip_if_not_installed("igraph")
  fixtures <- causal_fixtures()
  expected <- list(
    backdoor = "\\sum_{z}P(y|z,x)P(z)",
    frontdoor = "\\sum_{m}P(m|x)\\sum_{x}P(y|x,m)P(x)",
    simplification = "\\sum_{w}P(y|w,x)P(w)",
    conditional = "\\sum_{w}P(y|w,z)P(w)",
    # The minimal conditioning set of P(z_4 | ...) leaves it out of the sum
    # over z_2; the sum over z_4 is removed after the nested sums are merged.
    pruning = paste0(
      "\\sum_{z_5}\\frac{P(z_5)\\sum_{z_2}",
      "P(y|z_3,z_5,z_2,z_1,x)P(x|z_3,z_2,z_1)P(z_2|z_3)}",
      "{\\sum_{z_2}P(x|z_3,z_2,z_1)P(z_2|z_3)}"
    )
  )
  with_simplifier("sums", {
    for (name in names(expected)) {
      case <- fixtures[[name]]
      expect_identical(
        causal_effect(case$y, case$x, case$z, G = case$graph$igraph, simplify = TRUE),
        expected[[name]],
        info = name
      )
    }
  })
})

test_that("the summation simplifier gives correct effects on random graphs", {
  with_simplifier("sums", with_seed(20261130, {
    for (k in seq_len(60)) {
      q <- random_query(sample(3:5, 1))
      expect_correct_effect(q$g, q$y, q$x, q$z, seed = k)
    }
  }))
})

test_that("the summation simplifier gives correct effects on larger graphs", {
  skip_on_cran()
  with_simplifier("sums", with_seed(20261131, {
    for (k in seq_len(100)) {
      q <- random_query(sample(5:7, 1))
      expect_correct_effect(q$g, q$y, q$x, q$z, seed = k)
    }
  }))
})

test_that("the summation simplifier is the default and the option is checked", {
  G <- "v1 -> v2; v1 -> v3; v1 -> v4"
  effect <- function() {
    causal_effect(c("v2", "v1"), "v3", "v4", G = G, simplify = TRUE)
  }
  expect_identical(effect(), "\\frac{P(v4|v1)P(v2|v1)P(v1)}{P(v4)}")
  expect_identical(with_simplifier("sums", effect()), effect())
  expect_false(identical(with_simplifier("tk", effect()), effect()))
  expect_error(with_simplifier("other", effect()), "must be \"sums\" or \"tk\"")
})

test_that("a summation over a chain of terms out of topological order is removed", {
  # The replay of the denominator sets aside P(v3|v1,v2,v4), whose condition
  # v4 follows v3. The joins of Algorithm 2 need conditions that precede
  # their heads, and chain_sum() removes the summation over v3 instead.
  g <- list(
    nodes = c("v1", "v3", "v4", "v5", "v2"),
    from = c("v1", "v3", "v3"),
    to = c("v4", "v4", "v5"),
    bi_from = c("v2", "v2", "v4"),
    bi_to = c("v4", "v5", "v5")
  )
  G <- admg_to_string(g)
  expect_identical(
    causal_effect("v5", "v1", c("v2", "v4"), G = G, simplify = TRUE),
    "P(v5|v1,v2,v4)"
  )
  expect_true(expect_correct_effect(g, "v5", "v1", c("v2", "v4")))
  # The chain needs the term of the summed variable and terms that condition
  # on it and on the earlier heads of the chain.
  terms <- list(
    probability(var = "v5", cond = c("v1", "v3", "v2", "v4")),
    probability(var = "v3", cond = c("v1", "v2", "v4"))
  )
  topo <- c("v1", "v3", "v2", "v4", "v5")
  input <- prepare_causal_graph(G)
  out <- chain_sum(terms, 1:2, "v3", topo, input$graph)
  expect_length(out, 1)
  expect_identical(out[[1]]$var, "v5")
  expect_setequal(out[[1]]$cond, c("v1", "v2", "v4"))
  terms[[1]]$cond <- c("v3", "v2")
  expect_null(chain_sum(terms, 1:2, "v3", topo, input$graph))
})
