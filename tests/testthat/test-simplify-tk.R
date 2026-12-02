# Tests of the simplification procedure of Tikka and Karvanen (2017a).

simplify_tk <- function(P, input) {
  G <- input$graph
  simplify(P, input$topo, G, G, observed_graph(G))
}

expect_same_value <- function(S, P, g, label) {
  model <- scm_model(list(random_scm(g)))
  free <- union(free_variables(P), free_variables(S))
  values <- expand.grid(rep(list(0:1), max(1, length(free))))
  if (length(free) > 0) {
    names(values) <- free
  }
  for (r in seq_len(nrow(values))) {
    val <- if (length(free) > 0) as.list(values[r, , drop = FALSE]) else list()
    expect_equal(
      evaluate_expression(S, val, model),
      evaluate_expression(P, val, model),
      tolerance = 1e-10,
      label = label
    )
  }
}

test_that("simplify() keeps the value of random chain-rule expressions", {
  with_seed(1129, {
    for (k in seq_len(60)) {
      g <- random_admg(sample(3:6, 1))
      input <- prepare_causal_graph(admg_to_string(g))
      topo <- input$topo
      terms <- lapply(seq_along(topo), function(i) {
        probability(var = topo[i], cond = topo[seq_len(i - 1)])
      })
      if (k %% 2 == 0) {
        terms <- lapply(terms, function(term) {
          term$cond <- minimize_cond(term$var, term$cond, input$graph, topo)
          term
        })
      }
      sumset <- sample(topo, sample(seq_len(length(topo) - 1), 1))
      sumset <- sumset[order(match(sumset, topo), decreasing = TRUE)]
      P <- probability(sumset = sumset, product = TRUE, children = rev(terms))
      S <- simplify_tk(P, input)
      expect_same_value(S, P, g, get_expression(P))
    }
  })
})

test_that("simplify() does not add the irrelevant terms twice", {
  # When the cancellation of inserted variables failed, the irrelevant terms
  # were added to the restored expression, which already contained them.
  g <- list(
    nodes = c("v2", "v3", "v4", "v6", "v5", "v1"),
    from = c("v1", "v2", "v2", "v2", "v3", "v3", "v3", "v4", "v5"),
    to = c("v3", "v4", "v5", "v6", "v4", "v5", "v6", "v6", "v6"),
    bi_from = "v5",
    bi_to = "v6"
  )
  input <- prepare_causal_graph(admg_to_string(g))
  topo <- input$topo
  terms <- lapply(seq_along(topo), function(i) {
    term <- probability(var = topo[i], cond = topo[seq_len(i - 1)])
    term$cond <- minimize_cond(term$var, term$cond, input$graph, topo)
    term
  })
  P <- probability(
    sumset = c("v2", "v1", "v6", "v3"),
    product = TRUE,
    children = rev(terms)
  )
  S <- simplify_tk(P, input)
  heads <- vapply(S$children, `[[`, character(1), "var")
  expect_false(anyDuplicated(heads) > 0)
  with_seed(1, expect_same_value(S, P, g, "regression"))
})

test_that("simplify() skips a summation over a variable that heads no term", {
  G <- "a -> y; b -> y"
  input <- prepare_causal_graph(G)
  P <- probability(
    sumset = "a",
    product = TRUE,
    children = list(
      probability(var = "y", cond = c("a", "b")),
      probability(var = "b")
    )
  )
  expect_no_error(S <- simplify_tk(P, input))
  expect_identical(S, P)
})

test_that("deconstruct() keeps a single term summed over another variable", {
  topo <- c("a", "b", "c")
  summed <- probability(var = "b", cond = "a", sumset = "a")
  P <- probability(
    product = TRUE,
    children = list(summed, probability(var = "c"))
  )
  out <- deconstruct(P, probability(), topo)
  expect_length(out$children, 2)
  expect_identical(out$children[[1]], summed)
  # A term summed over its own variable is one and is dropped.
  P$children[[1]] <- probability(var = "b", cond = "a", sumset = "b")
  out <- deconstruct(P, probability(), topo)
  expect_length(out$children, 1)
})
