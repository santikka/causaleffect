# The derivation steps of the identification algorithms.

line_5_steps <- function(tree) {
  here <- list()
  if (identical(tree$call$line, 5) && !is.null(tree$call$vi)) {
    removed <- setdiff(tree$call$v, tree$branch[[1]]$call$v)
    here <- list(list(vi = tree$call$vi, removed = removed))
  }
  c(here, unlist(lapply(tree$branch, line_5_steps), recursive = FALSE))
}

test_that("the pruning steps record every vertex projected out at line 5", {
  g <- list(
    nodes = c("v3", "v5", "v4", "v1", "v2"),
    from = c("v1", "v1", "v1", "v2", "v3", "v4"),
    to = c("v2", "v3", "v5", "v3", "v4", "v5"),
    bi_from = "v3",
    bi_to = "v4"
  )
  res <- causal_effect(
    "v4", "v1",
    G = admg_to_string(g), prune = TRUE, steps = TRUE
  )
  steps <- line_5_steps(res$steps)
  expect_length(steps, 1)
  expect_identical(steps[[1]]$vi, c("v2", "v3"))
  with_seed(5, {
    for (k in seq_len(150)) {
      g <- random_admg(sample(4:7, 1), p_bidirected = 0.3)
      v <- sample(g$nodes)
      res <- causal_effect(
        v[1], v[2],
        G = admg_to_string(g), prune = TRUE, steps = TRUE,
        stop_on_nonid = FALSE
      )
      for (step in line_5_steps(res$steps)) {
        expect_setequal(step$vi, step$removed)
      }
    }
  })
})
