# Skip all tests on CRAN
if (!identical(Sys.getenv("NOT_CRAN"), "true")) return()

test_that("cancel_out() keeps atomic denominators and inner summations", {
  frac <- probability(
    fraction = TRUE,
    num = probability(var = c("a", "b")),
    den = probability(var = "b")
  )
  expect_identical(cancel_out(frac), frac)
  
  frac <- probability(
    fraction = TRUE,
    num = probability(
      product = TRUE,
      children = list(probability(var = "a", cond = "b"), probability(var = "b"))
    ),
    den = probability(var = "b")
  )
  expect_identical(cancel_out(frac), probability(var = "a", cond = "b"))
  
  # The denominator sums to one, but the numerator keeps its own summation.
  frac <- probability(
    fraction = TRUE,
    num = probability(
      sumset = "b",
      product = TRUE,
      children = list(probability(var = "a", cond = "b"), probability(var = "b"))
    ),
    den = probability(sumset = "c", var = "c")
  )
  expect_identical(cancel_out(frac)$sumset, "b")
})

test_that("simplification keeps summations over cancelled denominators", {
  g <- list(
    nodes = c("v2", "v7", "v6", "v3", "v4", "v5", "v1"),
    from = c("v2", "v2", "v2", "v3", "v3", "v4", "v6"),
    to = c("v3", "v4", "v5", "v5", "v6", "v7", "v7"),
    bi_from = c("v1", "v1", "v2", "v2", "v2", "v5"),
    bi_to = c("v3", "v5", "v5", "v6", "v7", "v6")
  )
  expect_true(expect_correct_effect(g, "v7", c("v2", "v5"), "v6"))
})

test_that("pruning keeps variables that the effect depends on", {
  g <- list(
    nodes = c("v5", "v3", "v2", "v4", "v1"),
    from = c("v1", "v2", "v2", "v3", "v4"),
    to = c("v3", "v4", "v5", "v4", "v5"),
    bi_from = character(0),
    bi_to = character(0)
  )
  expect_true(expect_correct_effect(g, c("v5", "v1", "v4"), "v2"))
  expect_true(expect_correct_effect(g, c("v5", "v1"), "v2", "v4"))
  
  g <- list(
    nodes = c("v4", "v1", "v5", "v3", "v2"),
    from = c("v1", "v2", "v3", "v4"),
    to = c("v5", "v3", "v5", "v5"),
    bi_from = "v3",
    bi_to = "v4"
  )
  expect_true(expect_correct_effect(g, "v2", "v1", c("v4", "v5")))
  
  g <- list(
    nodes = c("v1", "v5", "v3", "v2", "v4", "v6"),
    from = c("v1", "v1", "v1", "v2", "v4", "v5"),
    to = c("v3", "v5", "v6", "v6", "v6", "v6"),
    bi_from = c("v1", "v3"),
    bi_to = c("v2", "v4")
  )
  expect_true(expect_correct_effect(g, "v5", c("v4", "v3"), c("v6", "v2")))
})

test_that("identified effects match random causal models", {
  # The default summation simplifier is tested in test-simplify-sums.R; the
  # random tests here use the procedure of Tikka and Karvanen (2017a).
  with_simplifier("tk", with_seed(20261128, {
    for (k in seq_len(60)) {
      q <- random_query(sample(3:5, 1))
      expect_correct_effect(q$g, q$y, q$x, q$z, seed = k)
    }
  }))
})

test_that("identified effects match random causal models on larger graphs", {
  skip_on_cran()
  with_simplifier("tk", with_seed(20261129, {
    for (k in seq_len(100)) {
      q <- random_query(sample(5:6, 1))
      expect_correct_effect(q$g, q$y, q$x, q$z, seed = k)
    }
  }))
})
