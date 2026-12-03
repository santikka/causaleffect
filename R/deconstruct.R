#' Deconstruct a probability expression into atomic terms
#'
#' Recursively rewrites the probability object `P` within the enclosing
#' expression `P_context` so that every joint term is factorized by the chain
#' rule into terms with a single variable, following the topological order
#' `topo`, and nested products without summations are flattened. This is the
#' first step of the simplification procedure of `causal_effect()`. `P` has no
#' weighted sums, which only the transport algorithms create.
#'
#' @noRd
deconstruct <- function(P, P_context, topo) {

  # A single term as the context is a factor that P is multiplied with.
  if (!P_context$fraction && !P_context$product && length(P_context$var) > 0) {
    P_context <- probability(product = TRUE, children = list(P_context))
  }

  # Fraction in a context
  if (P$fraction) {
    if (length(P$sumset) == 0) {
      if (P_context$fraction) {
        if (length(P_context$num$sumset) == 0) P_context$num <- deconstruct(P$num, P_context$num, topo)
        else {
          P_temp <- probability(product = TRUE)
          P_temp$children[[1]] <- P_context$num
          P_temp <- deconstruct(P$num, P_temp, topo)
          P_context$num <- P_temp
        }
        if (length(P_context$den$sumset) == 0) P_context$den <- deconstruct(P$den, P_context$den, topo)
        else {
          P_temp <- probability(product = TRUE)
          P_temp$children[[1]] <- P_context$den
          P_temp <- deconstruct(P$den, P_temp, topo)
          P_context$den <- P_temp
        }
        return(P_context)
      }
      if (P_context$product) {
        P_temp <- probability(fraction = TRUE)
        P_temp$sumset <- P_context$sumset
        P_context$sumset <- character(0)
        P_temp$num <- deconstruct(P$num, P_context, topo)
        P_temp$den <- deconstruct(P$den, probability(), topo)
        return(P_temp)
      }
    } else {
      if (P_context$fraction) {
        P_context$num <- deconstruct(P, P_context$num, topo)
        return(P_context)
      }
      if (P_context$product) {
        P_context$children[[length(P_context$children)+1]] <- deconstruct(P, probability(), topo)
        return(P_context)
      }
    }
    P_context$fraction <- TRUE
    P_context$sumset <- P$sumset
    P_context$num <- deconstruct(P$num, probability(), topo)
    P_context$den <- deconstruct(P$den, probability(), topo)
    return(P_context)
  }

  # Product in a context
  if (P$product) {
    if (length(P$sumset) == 0) {
      if (P_context$fraction) {
        P_context$num <- deconstruct(P, P_context$num, topo)
        return(P_context)
      }
      if (P_context$product) {
        for (i in seq_along(P$children)) {
          P_context <- deconstruct(P$children[[i]], P_context, topo)
        }
        return(P_context)
      }
    } else {
      if (P_context$fraction) {
        P_context$num <- deconstruct(P, P_context$num, topo)
        return(P_context)
      }
      if (P_context$product) {
        P_context$children[[length(P_context$children)+1]] <- deconstruct(P, probability(), topo)
        return(P_context)
      }
    }
    P_context$product <- TRUE
    P_context$sumset <- P$sumset
    for (i in seq_along(P$children)) {
      P_context <- deconstruct(P$children[[i]], P_context, topo)
    }
    return(P_context)
  }

  # Atomic expression in a context
  if (P_context$fraction) {
    P_context$num <- deconstruct(P, P_context$num, topo)
    return(P_context)
  }

  if (P_context$product) {
    init <- length(P_context$children)
    if (length(P$sumset) == 0) {
      n <- length(P$var)
      for (i in n:1) {
        P_context$children[[init+n-i+1]] <- probability(var = P$var[i], cond = union(P$cond, P$var[-(i:n)]) %ts% topo,
          domain = P$domain, do = P$do)
      }
    } else {
      n <- length(P$var)
      if (n > 1) {
        P_temp <- probability(product = TRUE, children = list(), sumset = P$sumset)
        for (i in n:1) {
          P_temp$children[[n-i+1]] <- probability(var = P$var[i], cond = union(P$cond, P$var[-(i:n)]) %ts% topo,
            domain = P$domain, do = P$do)
        }
        P_context$children[[init + 1]] <- P_temp
      } else if (!all(P$sumset %in% P$var)) {
        # A single term summed over its own variable is one and is dropped,
        # but a summation over another variable has to be kept.
        P_context$children[[init + 1]] <- P
      }
    }
    return(P_context)
  }

  # Atomic expression with multiple variables
  n <- length(P$var)
  if (n > 1) {
    P_context$product <- TRUE
    P_context$sumset <- P$sumset
    P_context$children <- list()
    for (i in n:1) {
      P_context$children[[n-i+1]] <- probability(var = P$var[i], cond = union(P$cond, P$var[-(i:n)]) %ts% topo,
        domain = P$domain, do = P$do)
    }
    return(P_context)
  }

  return(P)
}
