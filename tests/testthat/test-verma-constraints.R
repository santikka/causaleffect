skip_if_not_installed("igraph")

verma_graph <- function() {
  G <- igraph::graph_from_literal(
    x -+ z,
    z -+ w,
    w -+ y,
    z -+ y,
    y -+ z,
    simplify = FALSE
  )
  igraph::set_edge_attr(G, "description", index = 4:5, value = "U")
}

test_that("the Verma graph gives its known constraint", {
  constraints <- verma_constraints(verma_graph())
  expect_identical(
    constraints,
    list(list(
      rhs.cfactor = "Q[\\{y\\}](w,y)",
      rhs.expr = "\\sum_{u_{1}}P(y|w,u_{1})P(u_{1})",
      lhs.cfactor = "\\sum_{z}Q[\\{z,y\\}](x,z,w,y)",
      lhs.expr = "\\sum_{z}P(y|x,z,w)P(z|x)",
      vars = "x"
    ))
  )
})

test_that("an unrelated edge attribute does not change Verma constraints", {
  G <- verma_graph()
  colored <- igraph::set_edge_attr(G, "color", value = "black")
  expect_identical(verma_constraints(colored), verma_constraints(G))
})

# Variables of the factors of an expression and its outer summation.
factor_variables <- function(expr) {
  terms <- regmatches(expr, gregexpr("P\\([^|)]*", expr))[[1]]
  unlist(strsplit(sub("^P\\(", "", terms), ","))
}

summed_variables <- function(expr) {
  if (!startsWith(expr, "\\sum_{")) {
    return(character(0))
  }
  strsplit(sub("^\\\\sum_\\{(.*?)\\}P\\(.*$", "\\1", expr, perl = TRUE), ",")[[1]]
}

test_that("right-hand sides of Verma constraints sum over latent variables only", {
  n_constraints <- 0
  with_seed(20261201, {
    for (k in seq_len(80)) {
      g <- random_admg(sample(4:6, 1), p_bidirected = 0.4)
      for (constraint in verma_constraints(admg_to_igraph(g))) {
        n_constraints <- n_constraints + 1
        cfactor <- sub("^Q\\[\\\\\\{(.*)\\\\\\}\\].*$", "\\1", constraint$rhs.cfactor)
        cfactor <- strsplit(cfactor, ",")[[1]]
        latent <- function(v) startsWith(v, "u_{")
        summed <- summed_variables(constraint$rhs.expr)
        factors <- factor_variables(constraint$rhs.expr)
        expect_true(all(latent(summed)), label = constraint$rhs.expr)
        expect_true(
          all(factors %in% cfactor | latent(factors)),
          label = constraint$rhs.expr
        )
      }
    }
  })
  expect_gt(n_constraints, 10)
})
