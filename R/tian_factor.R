#' Tian factor of a vertex
#'
#' Returns the factor \eqn{Q(V_i \mid C_i)} of the vertex `vi`, with the
#' conditioning set `cond` given by [tian_sets()], of the distribution
#' argument `P` of a call of the identification algorithm with the vertices
#' `v`.
#'
#' If `P` is a term, it stands for the joint distribution of `v`, and the
#' factor is the term \eqn{P(v_i \mid C_i)} (Lemma 1 of Tian and Pearl, 2003).
#'
#' Otherwise `P` is a factorization (see [probability()]) whose factors
#' \eqn{q_h} are those formed by an earlier call, summed over the set
#' \eqn{U} of `P$sumset`. By Lemma 4 of Tian and Pearl (2003), the factor is
#' the ratio of sums of \eqn{Q} over the vertices of `v` that follow
#' \eqn{V_i} and \eqn{V_\ell}, where \eqn{V_\ell} is the last vertex of
#' \eqn{C_i} (Lodato, Hiranandani and Iyer, 2026, "On the trajectories of the
#' ID algorithm", arXiv:2611.25877). Such a sum is a truncation of the
#' product at \eqn{V_i}:
#' the factors of the heads that follow \eqn{V_i} sum to one, and only the
#' summations over the vertices of \eqn{U} that precede \eqn{V_i} remain. The
#' factor is a quotient only when a vertex of \eqn{U} precedes \eqn{V_\ell},
#' that is, when the call is entangled at \eqn{V_i}, and the denominator
#' keeps a summation after the trivial summations are carried out. Otherwise
#' the common factors cancel, and the factor is a sum of a product of the
#' \eqn{q_h}. If
#' no vertex of \eqn{U} precedes the vertex before \eqn{V_i}, the factor is
#' \eqn{q_{V_i}} itself, summed with the factors of the vertices of \eqn{U}
#' between the two. Trivial summations, over a head that occurs in no other
#' factor, are carried out.
#'
#' @noRd
tian_factor <- function(vi, cond, P, v, topo) {
  if (!P$product) {
    P$var <- vi
    P$cond <- cond
    return(P)
  }
  v <- v %ts% topo
  q <- P$children
  heads <- names(q)
  u <- P$sumset
  rank <- function(w) match(w, topo)
  below <- function(w) length(u) > 0 && any(rank(u) < rank(w))
  i <- match(vi, v)
  if (i == 1 || !below(v[i - 1])) {
    low <- if (i == 1) 0 else rank(v[i - 1])
    keep <- rank(heads) > low & rank(heads) <= rank(vi)
    return(factor_product(q[keep], intersect(heads[keep], u), topo))
  }
  if (length(cond) == 0) {
    keep <- rank(heads) <= rank(vi)
    sumset <- union(u[rank(u) < rank(vi)], v[seq_len(i - 1)])
    return(factor_product(q[keep], sumset, topo))
  }
  l <- max(match(cond, v))
  between <- v[seq_len(i - 1)][seq_len(i - 1) > l]
  if (!below(v[l])) {
    keep <- rank(heads) > rank(v[l]) & rank(heads) <= rank(vi)
    sumset <- intersect(heads[keep], union(u, between))
    return(factor_product(q[keep], sumset, topo))
  }
  keep_num <- rank(heads) <= rank(vi)
  keep_den <- rank(heads) <= rank(v[l])
  sumset_num <- union(u[rank(u) < rank(vi)], between)
  sumset_den <- u[rank(u) < rank(v[l])]
  den <- reduce_sums(q[keep_den], sumset_den, topo)
  if (length(den$sumset) == 0) {
    # The summed vertices that precede v[l] occur only in their own factors
    # among those of the denominator, so the denominator is a product of
    # factors that involve no summed variable of the numerator and cancel.
    keep <- keep_num & !(heads %in% names(den$factors))
    return(factor_product(q[keep], sumset_num, topo))
  }
  num <- factor_product(q[keep_num], sumset_num, topo)
  den <- factor_product(q[keep_den], sumset_den, topo)
  probability(fraction = TRUE, num = num, den = den)
}

#' Tian factors of a set of vertices
#'
#' Returns the factors formed by [tian_factor()] for the vertices of `s` of
#' the distribution argument `P` of a call with the vertices `v` and the
#' graph `G`, as a list named by the vertices.
#'
#' @noRd
tian_factors <- function(s, P, G, v, topo) {
  cond <- tian_sets(G, v, s, topo)
  factors <- lapply(s, function(vi) tian_factor(vi, cond[[vi]], P, v, topo))
  names(factors) <- s
  factors
}

#' Carry out trivial summations
#'
#' Removes from the list of factors `factors`, named by their heads, and from
#' `sumset` every summed head that occurs in no other factor, since its factor
#' sums to one over it. Returns a list with the remaining `factors` and
#' `sumset`.
#'
#' @noRd
reduce_sums <- function(factors, sumset, topo) {
  repeat {
    removed <- FALSE
    for (s in rev(sumset %ts% topo)) {
      own <- names(factors) == s
      if (sum(own) != 1) {
        next
      }
      others <- unlist(lapply(factors[!own], free_variables))
      if (!(s %in% others)) {
        factors <- factors[!own]
        sumset <- setdiff(sumset, s)
        removed <- TRUE
        break
      }
    }
    if (!removed) {
      break
    }
  }
  list(factors = factors, sumset = sumset %ts% topo)
}

#' Cancel consecutive quotients
#'
#' In the list of nodes `children` of a product, replaces two quotients
#' \eqn{N_1 / D_1} and \eqn{N_2 / D_2} with \eqn{N_2 = D_1} by
#' \eqn{N_1 / D_2}, as for the factors of consecutive vertices of a round,
#' and removes a quotient whose denominator is another child together with
#' that child. The comparisons are between identical sums, so no test is
#' needed.
#'
#' @noRd
telescope <- function(children) {
  is_ratio <- function(P) P$fraction && length(P$sumset) == 0
  repeat {
    hit <- NULL
    for (a in seq_along(children)) {
      if (!is_ratio(children[[a]])) {
        next
      }
      for (b in seq_along(children)) {
        if (a == b) {
          next
        }
        if (identical(children[[a]]$den, children[[b]])) {
          hit <- list(a = a, b = b, type = "plain")
        } else if (
          is_ratio(children[[b]]) &&
          identical(children[[a]]$den, children[[b]]$num)
        ) {
          hit <- list(a = a, b = b, type = "ratio")
        }
        if (!is.null(hit)) {
          break
        }
      }
      if (!is.null(hit)) {
        break
      }
    }
    if (is.null(hit)) {
      break
    }
    if (hit$type == "plain") {
      children[[hit$a]] <- children[[hit$a]]$num
    } else {
      children[[hit$a]]$den <- children[[hit$b]]$den
    }
    children <- children[-hit$b]
  }
  children
}

#' Product of factors
#'
#' Returns the product of the list of factors `factors`, named by their heads,
#' summed over `sumset`, after carrying out the trivial summations with
#' [reduce_sums()] and cancelling quotients with [telescope()]. A factor that
#' is itself a summed product is merged into the product when its summation
#' variables occur nowhere else, so that the summations of the rounds that
#' are not entangled merge into one. The factors are
#' written in the reverse topological order of their heads, and the children
#' of the result are not named. A single factor without a summation is
#' returned as it is.
#'
#' @noRd
factor_product <- function(factors, sumset, topo) {
  reduced <- reduce_sums(factors, sumset, topo)
  heads <- names(reduced$factors)
  ord <- order(match(heads, topo), decreasing = TRUE)
  children <- unname(reduced$factors[ord])
  children <- telescope(children)
  spliced <- splice_products(children, reduced$sumset, topo)
  children <- spliced$children
  sumset <- spliced$sumset
  if (length(children) == 1 && length(sumset) == 0) {
    return(children[[1]])
  }
  probability(product = TRUE, children = children, sumset = sumset)
}
