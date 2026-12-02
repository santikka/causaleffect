skip_if_not_installed("igraph")

test_that("an unrelated edge attribute does not change transport results", {
  dag <- igraph::graph_from_literal(W -+ X, X -+ Z, Z -+ Y, W -+ Y)
  colored <- igraph::set_edge_attr(dag, "color", value = "black")
  for (G in list(dag, colored)) {
    expect_identical(
      aux_effect("Y", "X", "Z", G),
      "\\sum_{W,Z}P(Y|W,Z)P(Z|X)P(W)"
    )
    expect_identical(
      generalize("Y", "X", Z = list(character(0)), D = list(G)),
      "\\sum_{W,Z}P^*(Y|W,Z)P^*(Z|X)P^*(W)"
    )
    expect_identical(
      surrogate_outcome("Y", "X", list(list(Z = "X", W = "Z")), G),
      "\\sum_{W,Z}P(Y|W,Z)P_{X}(Z)P(W)"
    )
  }
  
  sel <- igraph::graph_from_literal(X -+ Z, Z -+ Y, S -+ Z, W -+ X, W -+ Y)
  sel <- igraph::set_vertex_attr(sel, "description", index = "S", value = "S")
  colored <- igraph::set_edge_attr(sel, "color", value = "black")
  for (D in list(sel, colored)) {
    expect_identical(
      transport("Y", "X", D = D),
      "\\sum_{W,Z}P^*(Y|W,Z)P^*(Z|X)P^*(W)"
    )
    expect_identical(
      meta_transport("Y", "X", D = list(D, D)),
      meta_transport("Y", "X", D = list(sel, sel))
    )
  }
  
  cases <- legacy_fixtures()
  for (name in names(cases)) {
    case <- cases[[name]]
    graph <- if (name == "transport") "D" else "G"
    colored <- case
    colored[[graph]] <- igraph::set_edge_attr(
      case[[graph]],
      "weight",
      value = seq_len(igraph::ecount(case[[graph]]))
    )
    expect_identical(
      do.call(getExportedValue("causaleffect", name), colored),
      do.call(getExportedValue("causaleffect", name), case),
      info = name
    )
  }
})

test_that("transport functions accept graphs without edges", {
  G <- igraph::make_empty_graph(2)
  G <- igraph::set_vertex_attr(G, "name", value = c("X", "Y"))
  expect_no_warning(
    result <- generalize("Y", "X", Z = list(character(0)), D = list(G))
  )
  expect_identical(result, "P^*(Y)")
  expect_no_warning(result <- aux_effect("Y", "X", "X", G))
  expect_identical(result, "P(Y)")
})

test_that("z-identification formulas match random causal models", {
  identified <- 0
  with_seed(20261130, {
    for (k in seq_len(60)) {
      # Every other graph is a DAG that carries only an unrelated attribute.
      q <- random_transport_query(
        sample(3:5, 1),
        p_bidirected = if (k %% 2 == 1) 0 else 0.25
      )
      z <- setdiff(q$g$nodes, q$y)
      z <- z[stats::runif(length(z)) < 0.5]
      target <- with_seed(k, random_scm(q$g))
      identified <- identified +
        expect_correct_transport(
          aux_effect,
          q$y,
          q$x,
          list(target),
          z = z,
          G = drop_description(admg_to_igraph(q$g)),
          causal_graph = admg_to_igraph(q$g)
        )
    }
  })
  expect_gt(identified, 30)
})

test_that("transport formulas match random source and target models", {
  identified <- 0
  with_seed(20261131, {
    for (k in seq_len(60)) {
      q <- random_transport_query(
        sample(3:5, 1),
        p_bidirected = if (k %% 2 == 1) 0 else 0.25
      )
      target <- with_seed(k, random_scm(q$g))
      source <- with_seed(1000 + k, source_scm(target, q$selected))
      identified <- identified +
        expect_correct_transport(
          transport,
          q$y,
          q$x,
          list(target, source),
          D = drop_description(selection_diagram(q$g, q$selected)),
          causal_graph = admg_to_igraph(q$g)
        )
    }
  })
  expect_gt(identified, 30)
})

test_that("meta-transport formulas match random models of two sources", {
  identified <- 0
  with_seed(20261132, {
    for (k in seq_len(40)) {
      q <- random_transport_query(
        sample(3:5, 1),
        p_bidirected = if (k %% 2 == 1) 0 else 0.25
      )
      selected <- q$g$nodes[stats::runif(length(q$g$nodes)) < 0.3]
      target <- with_seed(k, random_scm(q$g))
      sources <- list(
        with_seed(1000 + k, source_scm(target, q$selected)),
        with_seed(2000 + k, source_scm(target, selected))
      )
      identified <- identified +
        expect_correct_transport(
          meta_transport,
          q$y,
          q$x,
          c(list(target), sources),
          D = list(
            drop_description(selection_diagram(q$g, q$selected)),
            drop_description(selection_diagram(q$g, selected))
          ),
          causal_graph = admg_to_igraph(q$g)
        )
    }
  })
  expect_gt(identified, 20)
})

test_that("meta_transport() respects primes", {
  g <- igraph::graph_from_literal(
    X -+ Z, Z -+ Y, X -+ Y, Y -+ X, S -+ Z,
    simplify = FALSE
  )
  g <- igraph::set_edge_attr(g, "description", 3:4, "U")
  g <- igraph::set_vertex_attr(g, "description", "S", "S")
  D <- list(g, g)
  expect_identical(
    meta_transport("Y", "X", D = D),
    "\\sum_{Z}\\left(\\sum_{X}P^*(Y|X,Z)P^*(X)\\right)P^*(Z|X)"
  )
  primed <- meta_transport("Y", "X", D = D, primes = TRUE)
  expect_identical(
    primed,
    paste0(
      "\\sum_{Z}\\sum_{X^{\\prime}}P^*(Y|X^{\\prime},Z)",
      "P^*(X^{\\prime})P^*(Z|X)"
    )
  )
  P <- meta_transport("Y", "X", D = D, expr = FALSE)
  expect_identical(primed, get_expression(P, primes = TRUE))
  res <- meta_transport("Y", "X", D = D, primes = TRUE, steps = TRUE)
  expect_identical(res$P, primed)
})
