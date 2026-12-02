# Tests of the LaTeX expressions of get_expression().

test_that("a summation is in parentheses only when a later factor needs it", {
  # The front-door formula. When P(m|x) follows the inner summation over x,
  # the summation is in parentheses; when it precedes it, they are not
  # needed.
  G <- "x -> m; m -> y; x <-> y"
  expect_identical(
    causal_effect("y", "x", G = G),
    "\\sum_{m}\\left(\\sum_{x}P(y|x,m)P(x)\\right)P(m|x)"
  )
  expect_identical(
    causal_effect("y", "x", G = G, simplify = TRUE),
    "\\sum_{m}P(m|x)\\sum_{x}P(y|x,m)P(x)"
  )
  # The factors written after the inner summation contain x.
  sum_y_x <- probability(var = c("y", "x"), sumset = "x")
  P <- probability(
    product = TRUE,
    children = list(sum_y_x, probability(var = "z", cond = "x"))
  )
  expect_identical(get_expression(P), "\\left(\\sum_{x}P(y,x)\\right)P(z|x)")
  P$children <- rev(P$children)
  expect_identical(get_expression(P), "P(z|x)\\sum_{x}P(y,x)")
  # A product without a summation is not a group, so a summation inside it
  # also extends over the factors that follow the product.
  inner <- probability(
    product = TRUE,
    children = list(probability(var = "a"), sum_y_x)
  )
  P <- probability(
    product = TRUE,
    children = list(inner, probability(var = "z", cond = "x"))
  )
  expect_identical(
    get_expression(P),
    "P(a)\\left(\\sum_{x}P(y,x)\\right)P(z|x)"
  )
  # The arguments of \frac are groups of their own.
  P <- probability(
    fraction = TRUE,
    num = probability(product = TRUE, children = list(sum_y_x, probability(var = "x"))),
    den = probability(var = "x")
  )
  expect_identical(
    get_expression(P),
    "\\frac{\\left(\\sum_{x}P(y,x)\\right)P(x)}{P(x)}"
  )
})

test_that("weighted sums are in parentheses only when multiplied", {
  w <- probability(
    sum = TRUE,
    weight = 1,
    children = list(probability(var = "y"), probability(var = "y", cond = "z"))
  )
  expect_identical(get_expression(w), "w_{1}^{(1)}P(y) + w_{2}^{(1)}P(y|z)")
  P <- probability(product = TRUE, children = list(w, probability(var = "z")))
  expect_identical(
    get_expression(P),
    "\\left(w_{1}^{(1)}P(y) + w_{2}^{(1)}P(y|z)\\right)P(z)"
  )
  w$sumset <- "z"
  expect_identical(
    get_expression(w),
    "\\sum_{z}\\left(w_{1}^{(1)}P(y) + w_{2}^{(1)}P(y|z)\\right)"
  )
})

test_that("primes beyond three are written as a number in parentheses", {
  expect_identical(
    vapply(1:7, prime_superscript, character(1)),
    c(
      "", "^{\\prime}", "^{\\prime\\prime}", "^{\\prime\\prime\\prime}",
      "^{(4)}", "^{(5)}", "^{(6)}"
    )
  )
  # Five nested summations over the intervened variable x.
  P <- probability(var = "x")
  for (k in 1:5) {
    P <- probability(
      product = TRUE,
      sumset = "x",
      children = list(probability(var = "y", cond = "x"), P)
    )
  }
  attr(P, "query") <- list(y = "y", x = "x")
  primed <- get_expression(P, primes = TRUE)
  for (s in c("^{\\prime}", "^{\\prime\\prime\\prime}", "^{(4)}", "^{(5)}")) {
    expect_true(grepl(paste0("\\sum_{x", s, "}"), primed, fixed = TRUE))
  }
  expect_false(grepl("prime\\prime\\prime\\prime", primed, fixed = TRUE))
  expect_true(endsWith(primed, "P(y|x^{(5)})P(x^{(5)})"))
  # A summation over primed variables needs no parentheses.
  expect_false(grepl("left", primed, fixed = TRUE))
  # Interventions are primed like the other instances of a variable.
  term <- probability(var = "y", do = "x")
  P <- probability(
    product = TRUE,
    sumset = "x",
    children = list(term, probability(var = "x"))
  )
  attr(P, "query") <- list(y = "y", x = "x")
  expect_identical(
    get_expression(P, primes = TRUE),
    "\\sum_{x^{\\prime}}P_{x^{\\prime}}(y)P(x^{\\prime})"
  )
})

test_that("printed expressions read under the convention equal the effects", {
  with_seed(20261201, {
    checked <- 0
    for (k in seq_len(60)) {
      q <- random_query(sample(3:5, 1))
      G <- admg_to_string(q$g)
      scm <- with_seed(k, random_scm(q$g))
      for (simplify in c(FALSE, TRUE)) {
        for (primes in c(FALSE, TRUE)) {
          s <- causal_effect(
            q$y, q$x, q$z,
            G = G, simplify = simplify, primes = primes,
            stop_on_nonid = FALSE
          )
          if (!nzchar(s)) {
            next
          }
          checked <- checked + 1
          expect_lt(
            printed_effect_error(s, scm, q$y, q$x, q$z),
            1e-8,
            label = sprintf("Error of the printed expression %s", s)
          )
        }
      }
    }
    expect_gt(checked, 100)
  })
})
