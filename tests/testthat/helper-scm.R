# Numerical checks of identified expressions.
#
# A random binary structural causal model is generated for an ADMG, with one
# latent parent for each bidirected edge. An identified expression is evaluated
# on the distributions implied by the model: observational terms on the
# observational distribution, experimental terms P_z(.) by truncated
# factorization, and terms of a source domain on that domain's model. The value
# is compared with the interventional distribution of the target domain, so any
# identification, transport or simplification error shows up as a numerical
# difference.

# Run `code` with a fixed seed and restore the caller's random number stream.
with_seed <- function(seed, code) {
  old_seed <- get0(".Random.seed", envir = globalenv(), inherits = FALSE)
  on.exit(
    if (is.null(old_seed)) {
      rm(".Random.seed", envir = globalenv())
    } else {
      assign(".Random.seed", old_seed, envir = globalenv())
    },
    add = TRUE
  )
  set.seed(seed)
  code
}

# Run `code` with the summation simplifier `method` ("tk" or "sums").
with_simplifier <- function(method, code) {
  old <- options(causaleffect.simplify = method)
  on.exit(options(old), add = TRUE)
  code
}

# A random ADMG over v1, ..., vn. Directed edges point from lower to higher
# index, so the graph is acyclic; the vertex order is shuffled so that it
# differs from the topological order.
random_admg <- function(n, p_directed = 0.45, p_bidirected = 0.25) {
  v <- paste0("v", seq_len(n))
  pairs <- utils::combn(v, 2)
  directed <- pairs[, stats::runif(ncol(pairs)) < p_directed, drop = FALSE]
  bidirected <- pairs[, stats::runif(ncol(pairs)) < p_bidirected, drop = FALSE]
  list(
    nodes = sample(v),
    from = directed[1, ],
    to = directed[2, ],
    bi_from = bidirected[1, ],
    bi_to = bidirected[2, ]
  )
}

admg_to_igraph <- function(g) {
  edges <- data.frame(
    from = c(g$from, g$bi_from, g$bi_to),
    to = c(g$to, g$bi_to, g$bi_from),
    description = c(
      rep(NA_character_, length(g$from)),
      rep("U", 2 * length(g$bi_from))
    )
  )
  igraph::graph_from_data_frame(edges, directed = TRUE, vertices = g$nodes)
}

random_scm <- function(g) {
  latent <- sprintf("u%d", seq_along(g$bi_from))
  nodes <- c(g$nodes, latent)
  parents <- stats::setNames(rep(list(character(0)), length(nodes)), nodes)
  for (k in seq_along(g$from)) {
    parents[[g$to[k]]] <- c(parents[[g$to[k]]], g$from[k])
  }
  for (k in seq_along(latent)) {
    parents[[g$bi_from[k]]] <- c(parents[[g$bi_from[k]]], latent[k])
    parents[[g$bi_to[k]]] <- c(parents[[g$bi_to[k]]], latent[k])
  }
  # P(node = 1 | parents) for each configuration of the parents.
  p_one <- lapply(parents, function(pa) stats::runif(2^length(pa), 0.05, 0.95))
  grid <- as.matrix(expand.grid(rep(list(0:1), length(nodes))))
  colnames(grid) <- nodes
  list(
    observed = g$nodes,
    nodes = nodes,
    parents = parents,
    p_one = p_one,
    grid = grid
  )
}

# Probability of each row of the full grid, leaving out the factors of the
# intervened variables (truncated factorization).
scm_weights <- function(scm, intervened = character(0)) {
  w <- rep(1, nrow(scm$grid))
  for (node in setdiff(scm$nodes, intervened)) {
    pa <- scm$parents[[node]]
    index <- 1 +
      as.vector(scm$grid[, pa, drop = FALSE] %*% 2^(seq_along(pa) - 1))
    p <- scm$p_one[[node]][index]
    w <- w * ifelse(scm$grid[, node] == 1, p, 1 - p)
  }
  w
}

matching_rows <- function(grid, values, nodes) {
  rows <- rep(TRUE, nrow(grid))
  for (node in nodes) {
    rows <- rows & grid[, node] == values[[node]]
  }
  rows
}

# A list of models, one per domain: the target domain first, then the source
# domains in the order used by generalize(). Distributions of the observed
# variables are cached for each domain and set of intervened variables.
scm_model <- function(scms) {
  list(scms = scms, cache = new.env(parent = emptyenv()))
}

# Distribution of the observed variables of a domain when the variables in
# `do` are intervened on. For each value of `do`, the rows matching it sum to
# one.
model_distribution <- function(model, domain, do = character(0)) {
  key <- paste0(domain, ":", paste(sort(do), collapse = ","))
  if (!exists(key, envir = model$cache, inherits = FALSE)) {
    scm <- model$scms[[domain]]
    grid <- as.data.frame(scm$grid[, scm$observed, drop = FALSE])
    joint <- stats::aggregate(
      list(p = scm_weights(scm, intervened = do)),
      by = grid,
      FUN = sum
    )
    assign(key, joint, envir = model$cache)
  }
  get(key, envir = model$cache, inherits = FALSE)
}

true_effect <- function(model, y, x, z, values) {
  joint <- model_distribution(model, 1, x)
  marginal(joint, c(y, z, x), values) / marginal(joint, c(z, x), values)
}

marginal <- function(joint, nodes, values) {
  unbound <- setdiff(nodes, names(values))
  if (length(unbound) > 0) {
    stop("Unbound variable(s) in expression: ", toString(unbound))
  }
  sum(joint$p[matching_rows(joint, values, nodes)])
}

evaluate_expression <- function(P, values, model) {
  if (length(P$sumset) == 0) {
    return(evaluate_term(P, values, model))
  }
  configurations <- expand.grid(rep(list(0:1), length(P$sumset)))
  names(configurations) <- P$sumset
  total <- 0
  for (r in seq_len(nrow(configurations))) {
    values[P$sumset] <- as.list(configurations[r, , drop = FALSE])
    total <- total + evaluate_term(P, values, model)
  }
  total
}

evaluate_children <- function(P, values, model) {
  vapply(
    P$children,
    evaluate_expression,
    numeric(1),
    values = values,
    model = model
  )
}

evaluate_term <- function(P, values, model) {
  if (P$fraction) {
    return(
      evaluate_expression(P$num, values, model) /
        evaluate_expression(P$den, values, model)
    )
  }
  if (P$product) {
    return(prod(evaluate_children(P, values, model)))
  }
  # A weighted sum of estimands from different domains. Every term must equal
  # the effect, so their mean does too.
  if (P$sum) {
    return(mean(evaluate_children(P, values, model)))
  }
  if (length(P$var) == 0) {
    stop("Unexpected empty term in an identified expression.")
  }
  # Domain 0 (causal_effect()) and domain 1 are the target domain.
  joint <- model_distribution(model, max(P$domain, 1), P$do)
  marginal(joint, c(P$var, P$cond, P$do), values) /
    marginal(joint, c(P$cond, P$do), values)
}

expression_variables <- function(P) {
  vars <- c(P$var, P$cond, P$do, P$sumset)
  if (P$fraction) {
    vars <- c(vars, expression_variables(P$num), expression_variables(P$den))
  }
  for (child in P$children) {
    vars <- c(vars, expression_variables(child))
  }
  unique(vars)
}

# Largest absolute difference between the expression and the true effect in
# the target domain over all values of the variables. An expression can
# contain variables outside the query whose values do not matter, such as a
# variable that line 3 of ID adds to the interventions and that remains by a
# Verma constraint (the napkin graph), or the setting of an experiment in
# surrogate_outcome(), so every value is checked.
max_effect_error <- function(P, scms, y, x, z = character(0)) {
  model <- scm_model(scms)
  free <- union(c(y, x, z), expression_variables(P))
  configurations <- expand.grid(rep(list(0:1), length(free)))
  names(configurations) <- free
  errors <- vapply(
    seq_len(nrow(configurations)),
    function(r) {
      values <- as.list(configurations[r, , drop = FALSE])
      abs(
        evaluate_expression(P, values, model) -
          true_effect(model, y, x, z, values)
      )
    },
    numeric(1)
  )
  max(errors)
}

describe_query <- function(y, x, z) {
  paste0(
    "P(",
    toString(y),
    " | do(",
    toString(x),
    ")",
    if (length(z) > 0) paste0(", ", toString(z)),
    ")"
  )
}

# The free variables outside `keep` that a term of `P` does not depend on,
# for the igraph graph `G`: a conditioning variable that rule 1 of
# do-calculus removes and, when `interventions` is TRUE, an intervention that
# rule 3 removes. Such a variable is left in an expression only when a
# conditioning set or an experiment is larger than needed. A free variable
# outside the query that every term depends on is allowed: the expression
# does not depend on it by a Verma constraint, as in the napkin graph.
removable_variables <- function(P, G, keep, interventions = TRUE) {
  prepared <- prepare_causal_graph(G)
  removable_from(P, prepared$graph, prepared$topo, keep, interventions)
}

removable_from <- function(P, G, topo, keep, interventions,
                           bound = character(0)) {
  bound <- union(bound, P$sumset)
  recurse <- function(Q) {
    removable_from(Q, G, topo, keep, interventions, bound)
  }
  if (P$fraction) {
    return(union(recurse(P$num), recurse(P$den)))
  }
  if (P$product || P$sum) {
    return(unique(unlist(lapply(P$children, recurse))))
  }
  free <- function(s) setdiff(s, union(keep, bound))
  G_j <- intervene_graph(G, incoming = P$do)
  out <- character(0)
  for (w in free(P$cond)) {
    if (wrap_dsep(G_j, P$var, w, union(P$do, setdiff(P$cond, w)))) {
      out <- c(out, w)
    }
  }
  if (interventions) {
    for (r in free(P$do)) {
      j <- setdiff(P$do, r)
      an_cond <- ancestors(P$cond, observed_graph(intervene_graph(G, j)), topo)
      incoming <- if (r %in% an_cond) j else union(j, r)
      G_3 <- intervene_graph(G, incoming = incoming)
      if (wrap_dsep(G_3, P$var, r, union(j, P$cond))) {
        out <- c(out, r)
      }
    }
  }
  out
}

expect_no_removable_variables <- function(P, G, keep, label,
                                          interventions = TRUE) {
  expect_identical(
    removable_variables(P, G, keep, interventions),
    character(0),
    label = paste("Removable variables of the", label)
  )
}

# Check P(y | do(x), z) for all combinations of `simplify` and `prune`: every
# identified expression must match the true effect, have no removable
# variables outside the query, and all combinations must agree on
# identifiability.
expect_correct_effect <- function(g, y, x, z = character(0), seed = 1) {
  G <- admg_to_string(g)
  scm <- with_seed(seed, random_scm(g))
  settings <- expand.grid(simplify = c(FALSE, TRUE), prune = c(FALSE, TRUE))
  identified <- logical(nrow(settings))
  for (i in seq_len(nrow(settings))) {
    P <- causal_effect(
      y,
      x,
      z = z,
      G = G,
      expr = FALSE,
      simplify = settings$simplify[i],
      prune = settings$prune[i],
      stop_on_nonid = FALSE
    )
    identified[i] <- !is.null(P)
    if (identified[i]) {
      expect_lt(
        max_effect_error(P, list(scm), y, x, z),
        1e-8,
        label = sprintf(
          "Error of %s with simplify = %s, prune = %s",
          describe_query(y, x, z),
          settings$simplify[i],
          settings$prune[i]
        )
      )
      expect_no_removable_variables(
        P,
        G,
        c(y, x, z),
        sprintf(
          "expression of %s with simplify = %s, prune = %s",
          describe_query(y, x, z),
          settings$simplify[i],
          settings$prune[i]
        )
      )
    }
  }
  expect_true(
    all(identified) || !any(identified),
    label = sprintf("Identifiability of %s agrees", describe_query(y, x, z))
  )
  invisible(any(identified))
}

# A random query on a random ADMG with n vertices.
random_query <- function(n) {
  g <- random_admg(n)
  v <- sample(g$nodes)
  n_y <- sample(1:2, 1)
  n_x <- sample(seq_len(min(2, n - n_y)), 1)
  y <- v[seq_len(n_y)]
  x <- v[n_y + seq_len(n_x)]
  rest <- setdiff(v, c(y, x))
  z <- character(0)
  if (length(rest) > 0 && stats::runif(1) < 0.5) {
    z <- rest[seq_len(min(length(rest), sample(1:2, 1)))]
  }
  list(g = g, y = y, x = x, z = z)
}

# A selection diagram: the causal diagram plus a selection vertex S_v pointing
# to each vertex v whose mechanism may differ in the source domain.
selection_diagram <- function(g, selected) {
  G <- admg_to_igraph(g)
  if (length(selected) == 0) {
    return(G)
  }
  s <- paste0("S_", selected)
  G <- G + igraph::vertices(s, description = rep("S", length(s)))
  G + igraph::edges(as.vector(rbind(s, selected)), description = NA)
}

# The model of a source domain: the mechanisms of the selected vertices differ
# from the target domain, all other mechanisms are shared.
source_scm <- function(scm, selected) {
  for (node in selected) {
    scm$p_one[[node]] <- stats::runif(length(scm$p_one[[node]]), 0.05, 0.95)
  }
  scm
}

is_identified <- function(P) {
  !is.null(P) && (P$product || P$fraction || P$sum || length(P$var) > 0)
}

# Check a transport formula, returned by `fun` with expr = FALSE, against the
# true effect in the target domain of `scms`, and check that its terms have no
# removable variables outside the query in the causal diagram `causal_graph`
# shared by all domains.
expect_correct_transport <- function(fun, y, x, scms, ..., causal_graph = NULL) {
  P <- fun(y = y, x = x, ..., expr = FALSE, stop_on_nonid = FALSE)
  if (!is_identified(P)) {
    return(invisible(FALSE))
  }
  label <- sprintf("formula for %s", describe_query(y, x, NULL))
  expect_lt(
    max_effect_error(P, scms, y, x),
    1e-8,
    label = paste("Error of the", label)
  )
  if (!is.null(causal_graph)) {
    expect_no_removable_variables(P, causal_graph, c(y, x), label)
  }
  invisible(TRUE)
}

# A random query with one outcome and one or two interventions, at least one
# vertex left over for experiments or covariates.
random_transport_query <- function(n, p_selected = 0.3, p_bidirected = 0.25) {
  g <- random_admg(n, p_bidirected = p_bidirected)
  v <- sample(g$nodes)
  y <- v[1]
  x <- v[1 + seq_len(sample(1:min(2, n - 2), 1))]
  list(
    g = g,
    y = y,
    x = x,
    selected = g$nodes[stats::runif(n) < p_selected]
  )
}

# Replace the description attribute of a graph without bidirected edges by an
# unrelated edge attribute, as in many user graphs (for example "weight").
drop_description <- function(G) {
  if (any(igraph::edge_attr(G, "description") %in% "U")) {
    return(G)
  }
  G <- igraph::delete_edge_attr(G, "description")
  igraph::set_edge_attr(G, "weight", value = rep(1, igraph::ecount(G)))
}

# The terms of an expression.
expression_terms <- function(P) {
  if (P$fraction) {
    return(c(expression_terms(P$num), expression_terms(P$den)))
  }
  if (P$product || P$sum) {
    return(unlist(lapply(P$children, expression_terms), recursive = FALSE))
  }
  list(P)
}

# Random surrogate experiments: each one intervenes on one or two variables
# and measures one or two of the others.
random_experiments <- function(g, k) {
  lapply(seq_len(k), function(e) {
    z <- sample(g$nodes, sample(1:2, 1))
    rest <- setdiff(g$nodes, z)
    list(Z = z, W = sample(rest, sample(seq_len(min(2, length(rest))), 1)))
  })
}

# Check a surrogate outcome formula against the true effect, and check that
# every experimental term is a distribution of the measured variables of one
# of the experiments, under all the interventions of that experiment.
expect_correct_surrogate <- function(g, y, x, S, seed) {
  P <- surrogate_outcome(
    y, x, S, admg_to_igraph(g),
    expr = FALSE, stop_on_nonid = FALSE
  )
  if (is.null(P)) {
    return(invisible(FALSE))
  }
  label <- sprintf(
    "surrogate outcome formula for %s",
    describe_query(y, x, NULL)
  )
  expect_lt(
    max_effect_error(P, list(with_seed(seed, random_scm(g))), y, x),
    1e-8,
    label = paste("Error of the", label)
  )
  available <- vapply(expression_terms(P), function(term) {
    length(term$do) == 0 ||
      any(vapply(S, function(s) {
        setequal(term$do, s$Z) && all(term$var %in% s$W)
      }, logical(1)))
  }, logical(1))
  expect_true(all(available), label = paste("Availability of the", label))
  # An intervention of an experimental term is the setting of the experiment
  # and stays, so only the conditioning sets are checked.
  expect_no_removable_variables(
    P,
    admg_to_igraph(g),
    c(y, x),
    label,
    interventions = FALSE
  )
  invisible(TRUE)
}

# The random ADMG `g` with a selection vertex S whose parents are `parents`.
with_selection_vertex <- function(g, parents) {
  g$nodes <- c(g$nodes, "S")
  g$from <- c(g$from, parents)
  g$to <- c(g$to, rep("S", length(parents)))
  g
}

# Write the selection event `S = 1` of recover() as the variable S, whose
# value is then fixed to one.
selection_as_variable <- function(P, s) {
  if (P$fraction) {
    P$num <- selection_as_variable(P$num, s)
    P$den <- selection_as_variable(P$den, s)
    return(P)
  }
  if (P$product || P$sum) {
    P$children <- lapply(P$children, selection_as_variable, s = s)
    return(P)
  }
  P$cond[P$cond == paste0(s, " = 1")] <- s
  P
}

# Largest absolute difference between a selection bias recovery formula,
# evaluated on the distribution of the selected units (S = 1), and the true
# effect in the whole population.
max_recovery_error <- function(P, scm, y, x, s = "S") {
  P <- selection_as_variable(P, s)
  model <- scm_model(list(scm))
  free <- setdiff(union(c(y, x), expression_variables(P)), s)
  configurations <- expand.grid(rep(list(0:1), length(free)))
  names(configurations) <- free
  errors <- vapply(
    seq_len(nrow(configurations)),
    function(r) {
      values <- as.list(configurations[r, , drop = FALSE])
      values[[s]] <- 1
      abs(
        evaluate_expression(P, values, model) -
          true_effect(model, y, x, character(0), values)
      )
    },
    numeric(1)
  )
  max(errors)
}
