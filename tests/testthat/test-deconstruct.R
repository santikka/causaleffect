# Tests of deconstruct() on probability objects built by hand. Each test
# builds an object, and the context it is deconstructed in, that leads to a
# branch that the identification algorithms do not reach in the other
# tests. deconstruct() only applies the chain rule, so its result must have
# the value of the input multiplied into the context for every
# distribution; the values are compared on a model with an arbitrary joint
# distribution of a, b, c and d.

dc_topo <- c("a", "b", "c", "d")

# A model whose distribution of a, b, c and d has no independences.
dc_model <- function() {
  g <- list(
    nodes = dc_topo,
    from = c("a", "a", "a", "b", "b", "c"),
    to = c("b", "c", "d", "c", "d", "d"),
    bi_from = character(0),
    bi_to = character(0)
  )
  scm_model(list(with_seed(1, random_scm(g))))
}

# Expect `S` and `P` to have the same value for every value of a, b, c, d.
expect_same_value <- function(S, P) {
  model <- dc_model()
  grid <- expand.grid(rep(list(0:1), length(dc_topo)))
  names(grid) <- dc_topo
  for (r in seq_len(nrow(grid))) {
    values <- as.list(grid[r, , drop = FALSE])
    expect_equal(
      evaluate_expression(S, values, model),
      evaluate_expression(P, values, model),
      tolerance = 1e-12
    )
  }
}

# The context `P_context` with `P` multiplied into it, inside the summations
# of the context, or `P` itself for an empty context.
multiply_into <- function(P, P_context) {
  if (P_context$fraction) {
    P_context$num <- probability(
      product = TRUE,
      children = list(P_context$num, P)
    )
    return(P_context)
  }
  if (P_context$product) {
    P_context$children <- c(P_context$children, list(P))
    return(P_context)
  }
  P
}

p_a <- probability(var = "a")
p_b_a <- probability(var = "b", cond = "a")
p_c_ab <- probability(var = "c", cond = c("a", "b"))
p_d_c <- probability(var = "d", cond = "c")

test_that("a quotient joins a quotient context whose numerator has a summation", {
  # The numerator of the context keeps its summation as a factor of its own,
  # and the denominator without summations takes the denominator directly.
  P <- probability(fraction = TRUE, num = p_c_ab, den = p_b_a)
  context <- probability(
    fraction = TRUE,
    num = probability(product = TRUE, sumset = "b", children = list(p_b_a, p_a)),
    den = probability(product = TRUE, children = list(p_d_c))
  )
  out <- deconstruct(P, context, dc_topo)
  expect_true(out$fraction)
  expect_identical(out$num$children[[1]], context$num)
  expect_length(out$den$children, 2)
  expect_same_value(out, multiply_into(P, context))
})

test_that("a summed quotient joins the numerator of a quotient context", {
  P <- probability(
    fraction = TRUE,
    sumset = "b",
    num = probability(product = TRUE, children = list(p_c_ab, p_b_a)),
    den = p_a
  )
  context <- probability(
    fraction = TRUE,
    num = probability(product = TRUE, children = list(p_d_c)),
    den = probability(product = TRUE, children = list(p_a))
  )
  out <- deconstruct(P, context, dc_topo)
  # The summed quotient is a single factor of the numerator.
  expect_length(out$num$children, 2)
  expect_true(out$num$children[[2]]$fraction)
  expect_identical(out$num$children[[2]]$sumset, "b")
  expect_identical(out$den, context$den)
  expect_same_value(out, multiply_into(P, context))
})

test_that("a product without summations is flattened into a quotient context", {
  P <- probability(product = TRUE, children = list(p_c_ab, p_d_c))
  context <- probability(
    fraction = TRUE,
    num = probability(product = TRUE, children = list(p_a)),
    den = probability(product = TRUE, children = list(p_b_a))
  )
  out <- deconstruct(P, context, dc_topo)
  expect_length(out$num$children, 3)
  expect_same_value(out, multiply_into(P, context))
})

test_that("a summed joint term is factorized inside a product", {
  P <- probability(var = c("b", "c"), cond = "a", sumset = "b")
  context <- probability(product = TRUE, children = list(p_a))
  out <- deconstruct(P, context, dc_topo)
  expect_length(out$children, 2)
  summed <- out$children[[2]]
  expect_true(summed$product)
  expect_identical(summed$sumset, "b")
  expect_identical(
    summed$children,
    list(
      probability(var = "c", cond = c("a", "b")),
      probability(var = "b", cond = "a")
    )
  )
  expect_same_value(out, multiply_into(P, context))
})

test_that("a product of quotients keeps every denominator", {
  # The first quotient leaves a single term as the denominator of the
  # context, which the denominator of the second quotient is multiplied with.
  P <- probability(
    product = TRUE,
    children = list(
      probability(fraction = TRUE, num = p_c_ab, den = p_b_a),
      probability(fraction = TRUE, num = p_d_c, den = p_a)
    )
  )
  out <- deconstruct(P, probability(), dc_topo)
  expect_length(out$num$children, 2)
  expect_length(out$den$children, 2)
  expect_same_value(out, P)
})

test_that("a single term as the context is kept as a factor", {
  out <- deconstruct(p_b_a, p_a, dc_topo)
  expect_true(out$product)
  expect_identical(out$children, list(p_a, p_b_a))
  expect_same_value(out, probability(product = TRUE, children = list(p_a, p_b_a)))
})
