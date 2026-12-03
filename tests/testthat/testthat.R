# Error paths and return values of the exported functions that the other
# tests do not reach: backends that are not installed, non-identifiable
# queries with `steps = TRUE`, and the expressions of several source domains.

test_that("a backend selected by the option must be installed", {
  # backend_installed() caches its answer, so a missing package is simulated
  # by the cache.
  known <- backend_state[["igraph"]]
  assign("igraph", FALSE, envir = backend_state)
  old <- options(causaleffect.backend = "igraph")
  on.exit(
    {
      options(old)
      if (is.null(known)) {
        rm("igraph", envir = backend_state)
      } else {
        assign("igraph", known, envir = backend_state)
      }
    },
    add = TRUE
  )
  expect_error(
    causal_effect("y", "x", G = "x -> y"),
    "The package 'igraph' selected by the option 'causaleffect.backend' is not installed.",
    fixed = TRUE
  )
})

test_that("derivation steps of a caugi graph contain caugi graphs", {
  skip_if_not_installed("igraph")
  skip_if_not(backend_installed("caugi"), "caugi is not installed.")
  G <- causal_fixtures()$frontdoor$graph$caugi()
  res <- causal_effect("y", "x", G = G, steps = TRUE)
  expect_identical(res$P, causal_effect("y", "x", G = G))
  expect_true(caugi::is_caugi(res$steps$call$G))
  expect_true(caugi::is_caugi(res$steps$branch[[1]]$call$G))
})

test_that("recover() reports effects that cannot be recovered", {
  # Selection on the outcome.
  G <- "X -> Y; Y -> S"
  expect_error(recover("Y", "X", G, selection = "S"), "Not recoverable.", fixed = TRUE)
  expect_identical(recover("Y", "X", G, selection = "S", stop_on_nonid = FALSE), "")
  res <- recover("Y", "X", G, selection = "S", steps = TRUE, stop_on_nonid = FALSE)
  expect_false(res$id)
  expect_false(res$steps$call$id)
  expect_s3_class(res$P, "probability")
  expect_length(res$P$var, 0)
  expect_error(
    recover("Y", "X", "X -> Y; X -> S; Y -> T", selection = c("S", "T")),
    "Multiple selection variables are not supported.",
    fixed = TRUE
  )
})

test_that("surrogate_outcome() reports effects that are not identifiable", {
  G <- "X -> Y; X <-> Y"
  S <- list(list(Z = "Y", W = "X"))
  expect_error(
    surrogate_outcome("Y", "X", S, G),
    "Not surrogate outcome identifiable.",
    fixed = TRUE
  )
  res <- surrogate_outcome("Y", "X", S, G, steps = TRUE, stop_on_nonid = FALSE)
  expect_false(res$id)
  expect_s3_class(res$P, "probability")
  expect_length(res$P$var, 0)
  # An experiment on X identifies the effect.
  S <- list(list(Z = "X", W = "Y"))
  res <- surrogate_outcome("Y", "X", S, G, steps = TRUE)
  expect_true(res$id)
  expect_identical(res$P, surrogate_outcome("Y", "X", S, G))
  expect_identical(res$P, "P_{X}(Y)")
  expect_type(res$steps$call$G, "character")
})

test_that("generalize() returns NULL or an empty string for non-transportable effects", {
  D <- list("X -> Y; X <-> Y")
  Z <- list(character(0))
  expect_null(generalize("Y", "X", Z = Z, D = D, expr = FALSE, stop_on_nonid = FALSE))
  expect_identical(generalize("Y", "X", Z = Z, D = D, stop_on_nonid = FALSE), "")
})

test_that("aux_effect() returns the derivation steps", {
  res <- aux_effect("Y", "X", "Z", "X -> Z; Z -> Y; X <-> Y", steps = TRUE)
  expect_true(res$id)
  expect_identical(res$P, aux_effect("Y", "X", "Z", "X -> Z; Z -> Y; X <-> Y"))
  # The steps of a non-identifiable effect come with an empty probability
  # object for either value of expr, as in causal_effect().
  for (expr in c(TRUE, FALSE)) {
    res <- aux_effect(
      "Y", "X", character(0), "X -> Y; X <-> Y",
      expr = expr, steps = TRUE, stop_on_nonid = FALSE
    )
    expect_false(res$id)
    expect_false(res$steps$call$id)
    expect_s3_class(res$P, "probability")
    expect_length(res$P$var, 0)
    expect_identical(attr(res$P, "algorithm"), "zid")
  }
  # Without the steps, an empty string or NULL, as in causal_effect().
  expect_identical(
    aux_effect("Y", "X", character(0), "X -> Y; X <-> Y", stop_on_nonid = FALSE),
    ""
  )
  expect_null(aux_effect(
    "Y", "X", character(0), "X -> Y; X <-> Y",
    expr = FALSE, stop_on_nonid = FALSE
  ))
})

test_that("terms of a source domain show the domain when there are several", {
  skip_if_not_installed("igraph")
  # The effect of v2 on v3 is confounded, so it comes from the experiment on
  # v2 in a source domain whose mechanism of v3 agrees with the target.
  g <- list(
    nodes = c("v3", "v1", "v2"),
    from = "v2",
    to = "v3",
    bi_from = "v2",
    bi_to = "v3"
  )
  D <- list(
    selection_diagram(g, c("v1", "v2", "v3")),
    selection_diagram(g, "v1")
  )
  expect_identical(
    meta_transport(c("v3", "v1"), "v2", D = D),
    "P_{v2}^{(2)}(v3)P^*(v1)"
  )
  target <- with_seed(1, random_scm(g))
  sources <- list(
    with_seed(2, source_scm(target, c("v1", "v2", "v3"))),
    with_seed(3, source_scm(target, "v1"))
  )
  expect_true(expect_correct_transport(
    meta_transport, c("v3", "v1"), "v2", c(list(target), sources),
    D = D, causal_graph = admg_to_igraph(g)
  ))
})

test_that("a graph without edges has no Verma constraints", {
  expect_identical(verma_constraints("a; b; c"), list())
})
