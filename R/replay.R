#' Merge summed products into a product
#'
#' Returns a list with the `children` and the `sumset` of a product in which
#' every child that is a summed product, and whose summation variables occur
#' neither in the other children nor in `sumset`, has been merged into the
#' product. An occurrence inside a summation of another child also prevents
#' the merge, so that no summation variable is bound twice in the same scope.
#'
#' @noRd
splice_products <- function(children, sumset, topo) {
  repeat {
    merged <- FALSE
    for (i in seq_along(children)) {
      child <- children[[i]]
      if (!child$product) {
        next
      }
      others <- unlist(lapply(children[-i], all_variables))
      if (length(intersect(child$sumset, union(others, sumset))) == 0) {
        sumset <- union(sumset, child$sumset)
        children <- append(children[-i], child$children, after = i - 1)
        merged <- TRUE
        break
      }
    }
    if (!merged) {
      break
    }
  }
  list(children = children, sumset = sumset %ts% topo)
}

#' Simplify quotients by replaying the simplification of their denominators
#'
#' Applies [replay_fraction()] to every quotient of `P`, from the innermost
#' ones outwards, and merges the summed products that this produces into the
#' enclosing products with [splice_products()].
#'
#' @noRd
replay_ratios <- function(P, topo, G) {
  if (is.null(P)) {
    return(P)
  }
  if (P$fraction) {
    P$num <- replay_ratios(P$num, topo, G)
    P$den <- replay_ratios(P$den, topo, G)
    replayed <- replay_fraction(P, topo, G)
    if (!is.null(replayed)) {
      return(replayed)
    }
    return(P)
  }
  if (P$product || P$sum) {
    P$children <- lapply(P$children, replay_ratios, topo = topo, G = G)
  }
  if (P$product) {
    spliced <- splice_products(P$children, P$sumset, topo)
    P$children <- spliced$children
    P$sumset <- spliced$sumset
  }
  P
}

#' Replay the simplification of a denominator
#'
#' Simplifies the quotient `P` of \eqn{N = \sum_A F_D G} and
#' \eqn{D = \sum_{A_D} F_D}, where the factors \eqn{F_D} of the denominator
#' are plain terms that also occur in the numerator, by Theorem 4.1 of Lodato,
#' Hiranandani and Iyer (2026, "On the trajectories of the ID algorithm",
#' arXiv:2611.25877). The
#' summations of \eqn{D} are removed one at a time with [eliminate_sum()],
#' which sets aside the chain-rule term \eqn{P(e \mid C_e)} of each eliminated
#' variable \eqn{e}, so that \eqn{F_D = F' L} for all values of the variables,
#' where \eqn{F'} is the product of the remaining terms and \eqn{L} that of
#' the terms set aside. Then \eqn{N = \sum_A F' L G}, and the factors of
#' \eqn{F'} that involve neither \eqn{A} nor the remaining summation
#' variables of \eqn{D} cancel. If every summation of \eqn{D} is removed, the
#' quotient becomes \eqn{\sum_A L G}. Returns `NULL` if `P` does not have this
#' form or no summation of the denominator can be removed.
#'
#' @noRd
replay_fraction <- function(P, topo, G) {
  factors_of <- function(Q) {
    if (Q$product) {
      return(Q$children)
    }
    if (Q$fraction || Q$sum) {
      return(NULL)
    }
    Q$sumset <- character(0)
    list(Q)
  }
  num_factors <- factors_of(P$num)
  den_factors <- factors_of(P$den)
  den_sumset <- P$den$sumset
  if (
    is.null(num_factors) ||
    length(den_factors) == 0 ||
    length(den_sumset) == 0 ||
    !all(vapply(den_factors, is_plain_term, logical(1)))
  ) {
    return(NULL)
  }
  used <- logical(length(num_factors))
  for (f in den_factors) {
    j <- which(!used & vapply(num_factors, identical, logical(1), f))
    if (length(j) == 0) {
      return(NULL)
    }
    used[j[1]] <- TRUE
  }
  rest <- num_factors[!used]
  num_sumset <- P$num$sumset
  terms <- lapply(den_factors, function(term) {
    term$cond <- minimize_cond(term$var, term$cond, G, topo)
    term
  })
  aside <- list()
  sumset <- den_sumset
  repeat {
    eliminated <- FALSE
    for (s in rev(sumset %ts% topo)) {
      step <- eliminate_sum(terms, s, topo, G, track = TRUE)
      if (!is.null(step)) {
        terms <- step$terms
        aside <- c(aside, list(step$aside))
        sumset <- setdiff(sumset, s)
        eliminated <- TRUE
        break
      }
    }
    if (!eliminated) {
      break
    }
  }
  if (length(aside) == 0) {
    return(NULL)
  }
  blocked <- union(sumset, num_sumset)
  keep <- vapply(
    terms,
    function(term) length(intersect(free_variables(term), blocked)) > 0,
    logical(1)
  )
  order_terms <- function(ts) {
    if (length(ts) == 0) {
      return(ts)
    }
    heads <- vapply(ts, function(term) {
      if (length(term$var) == 1) term$var else NA_character_
    }, character(1))
    plain <- !is.na(heads)
    ord <- order(match(heads[plain], topo), decreasing = TRUE)
    c(ts[plain][ord], ts[!plain])
  }
  num_children <- c(order_terms(c(terms[keep], aside)), rest)
  spliced <- splice_products(num_children, num_sumset, topo)
  num <- probability(
    product = TRUE,
    children = spliced$children,
    sumset = spliced$sumset
  )
  if (length(num$children) == 1 && length(num$sumset) == 0) {
    num <- num$children[[1]]
  }
  if (!any(keep) && length(sumset) == 0) {
    out <- num
  } else {
    den <- probability(
      product = TRUE,
      children = order_terms(terms[keep]),
      sumset = sumset %ts% topo
    )
    out <- probability(fraction = TRUE, num = num, den = den)
  }
  if (length(P$sumset) > 0) {
    if (out$product && length(intersect(out$sumset, P$sumset)) == 0) {
      out$sumset <- union(P$sumset, out$sumset) %ts% topo
    } else {
      out <- probability(
        product = TRUE,
        children = list(out),
        sumset = P$sumset
      )
    }
  }
  out
}

#' All variables of a probability object
#'
#' Returns every variable that occurs in `P`, free or summed.
#'
#' @noRd
all_variables <- function(P) {
  vars <- c(P$var, P$cond, P$do, P$sumset)
  if (P$fraction) {
    vars <- c(vars, all_variables(P$num), all_variables(P$den))
  }
  for (child in P$children) {
    vars <- c(vars, all_variables(child))
  }
  unique(vars)
}
