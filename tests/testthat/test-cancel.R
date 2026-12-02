# Cancellation of common factors of quotients.

test_that("cancel_out() keeps the other children of a factor that cancels", {
  a <- probability(var = "a")
  b <- probability(var = "b", cond = "a")
  c <- probability(var = "c", cond = "a")
  one <- probability(fraction = TRUE, num = b, den = b)
  P <- probability(product = TRUE, children = list(one, a, c))
  out <- cancel_out(P)
  expect_length(out$children, 2)
  expect_identical(out$children, list(a, c))
  # A numerator that cancels to one leaves the quotient 1 / den.
  P <- probability(fraction = TRUE, num = one, den = c)
  out <- cancel_out(P)
  expect_true(out$fraction)
  expect_identical(get_expression(out), "\\frac{1}{P(c|a)}")
})

test_that("cancel_rc() compares every denominator with every numerator", {
  n1 <- probability(var = "a")
  n2 <- probability(var = "b", cond = "a")
  d1 <- probability(var = "c")
  # The first denominator cancels nothing, the second cancels n1.
  product_list <- list(
    probability(fraction = TRUE, num = n2, den = d1),
    probability(fraction = TRUE, num = probability(var = "d"), den = n1),
    n1
  )
  out <- cancel_rc(product_list)
  expect_true(out$fraction)
  expect_identical(out$num$children, list(n2, probability(var = "d")))
  expect_identical(out$den$children, list(d1))
})
