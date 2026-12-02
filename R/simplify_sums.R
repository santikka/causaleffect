#' Summation simplifier in use
#'
#' Returns the summation simplifier selected with the option
#' `causaleffect.simplify`: `"sums"` (the default) for [simplify_sums()], or
#' `"tk"` for the procedure of Tikka and Karvanen (2017) in `simplify()`.
#'
#' @noRd
simplifier_method <- function() {
  method <- getOption("causaleffect.simplify", "sums")
  if (!(is.character(method) && length(method) == 1L &&
        method %in% c("sums", "tk"))) {
    stop(
      "Option 'causaleffect.simplify' must be \"sums\" or \"tk\".",
      call. = FALSE
    )
  }
  method
}

#' Simplify the summations of a product of atomic terms
#'
#' Implements Algorithms 1-5 of Lodato, Hiranandani and Iyer (2026), "A fast
#' and sound algorithm to simplify summations in interventional queries
#' expressions" (arXiv:2611.18416). It is the default summation simplifier;
#' the search-based procedure of Tikka and Karvanen (2017) in `simplify()` is
#' selected with `options(causaleffect.simplify = "tk")`.
#'
#' The input `P` is a product of atomic terms P(v | C) with a summation set
#' `P$sumset`. A summation over `s` is removed by assembling the terms in which
#' `s` occurs (the participating terms) into a joint distribution in which `s`
#' is a head. The assembly visits the participating terms in decreasing
#' topological order, joins each one at a fixed conditioning set and inserts
#' the conditions above `s` that are not heads (Lemma 4.1). No subsets are
#' enumerated, so an attempt costs at most 2m separation tests, where m is the
#' number of participating heads and inserted variables.
#'
#' Soundness needs only the global Markov property of P with respect to `G` and
#' positivity. Every step is guarded so that a failed precondition makes the
#' attempt fail instead of producing a wrong expression:
#' - `s` must head exactly one term, and the terms in which `s` occurs must
#'   have distinct heads,
#' - no variable may be a head of the joint and a condition at the same time,
#' - `s` must not be a condition of the assembled joint.
#' For expressions in which every condition precedes its head in `topo` (all
#' ID outputs and all outputs of this function), the guards never fire and the
#' procedure is the one of the preprint.
#'
#' @noRd
simplify_sums <- function(P, topo, G, minimized = FALSE) {
  if (length(P$children) == 0) {
    return(P)
  }
  is_plain <- vapply(P$children, is_plain_term, logical(1))
  if (!all(is_plain)) {
    return(P)
  }
  # The fixed join set of Theorem 3.1 requires minimal terms. Terms that
  # minimize_terms() or an earlier elimination produced are minimal already.
  terms <- P$children
  if (!minimized) {
    terms <- lapply(terms, function(term) {
      term$cond <- minimize_cond(term$var, term$cond, G, topo)
      term
    })
  }
  sumset <- P$sumset
  repeat {
    eliminated <- FALSE
    for (s in rev(sumset %ts% topo)) {
      new_terms <- eliminate_sum(terms, s, topo, G)
      if (!is.null(new_terms)) {
        terms <- new_terms
        sumset <- setdiff(sumset, s)
        eliminated <- TRUE
        break
      }
    }
    if (!eliminated) {
      break
    }
  }
  heads <- vapply(terms, `[[`, character(1), "var")
  P$children <- terms[order(match(heads, topo), decreasing = TRUE)]
  P$sumset <- P$sumset[P$sumset %in% sumset]
  P
}

#' Test whether a term is a plain atomic term
#'
#' An atomic term with a single head, no summation and no domain or do-marking.
#'
#' @noRd
is_plain_term <- function(term) {
  !(term$product || term$fraction || term$sum) &&
    length(term$var) == 1 &&
    length(term$sumset) == 0 &&
    length(term$do) == 0 &&
    isTRUE(all(term$domain == 0))
}

#' Eliminate one summation
#'
#' Algorithm 1, one elimination: returns the new list of terms, or NULL if the
#' summation over `s` cannot be removed by joins and insertions. With
#' `track = TRUE`, returns instead a list with the new `terms` and the term
#' `aside`, the chain-rule factor \eqn{P(s \mid J \setminus \{s\}, D)} of
#' the joint \eqn{P(J \mid D)} from which `s` is summed out, with a minimal
#' conditioning set. The product of the old terms equals the product of the
#' new terms and `aside` for all values of the variables, which is what the
#' replay of [replay_fraction()] needs.
#'
#' @noRd
eliminate_sum <- function(terms, s, topo, G, track = FALSE) {
  heads <- vapply(terms, `[[`, character(1), "var")
  occurs <- vapply(terms, function(term) s %in% term$cond, logical(1))
  part <- which(heads == s | occurs)
  # `s` must head exactly one term, and the terms to join distinct heads.
  # A product may hold the same term twice, as long as it does not contain `s`.
  if (sum(heads[part] == s) != 1 || anyDuplicated(heads[part]) > 0) {
    return(NULL)
  }
  h <- heads[part]
  n <- setdiff(unique(unlist(lapply(terms[part], `[[`, "cond"))), h)
  rank_s <- match(s, topo)
  r <- n[match(n, topo) > rank_s]
  l <- n[match(n, topo) < rank_s]
  part <- part[order(match(h, topo), decreasing = TRUE)]
  joint <- list(J = character(0), D = character(0), Q = character(0))
  for (k in part) {
    joint <- sum_join(joint, terms[[k]]$var, terms[[k]]$cond, h, r, l, s, topo, G)
    if (is.null(joint)) {
      return(chain_sum(terms, part, s, topo, G, track))
    }
  }
  if (s %in% joint$D || !(s %in% joint$J)) {
    return(chain_sum(terms, part, s, topo, G, track))
  }
  new_terms <- c(terms[-part], sum_factorize(joint, s, topo, G))
  if (!track) {
    return(new_terms)
  }
  cond <- setdiff(union(joint$J, joint$D), s)
  list(
    terms = new_terms,
    aside = probability(var = s, cond = minimize_cond(s, cond, G, topo))
  )
}

#' Eliminate a summation over a chain of terms
#'
#' The fallback of [eliminate_sum()] for terms whose conditions need not
#' precede their heads in `topo`, such as the terms set aside by the replay
#' of [replay_fraction()]. The terms `terms[part]` that contain `s` are read
#' as a chain-rule factorization of a joint distribution: with \eqn{C} the
#' conditioning set of the term of `s`, the other terms are ordered so that
#' the term of the \eqn{k}-th head \eqn{a_k} conditions on
#' \eqn{C \cup \{s, a_1, \ldots, a_{k-1}\}}, after inserting conditions
#' that are d-separated from the head given its conditioning set. Their
#' product is then \eqn{P(s, a_1, \ldots, a_m \mid C)}, and the summation
#' over `s` gives the terms \eqn{P(a_k \mid C, a_1, \ldots, a_{k-1})},
#' which are minimized. The heads are tried in the topological order.
#' Returns the new terms as [eliminate_sum()] does, or NULL if no such order
#' exists.
#'
#' @noRd
chain_sum <- function(terms, part, s, topo, G, track = FALSE) {
  heads <- vapply(terms, `[[`, character(1), "var")
  own <- part[heads[part] == s]
  base <- terms[[own]]$cond
  remaining <- setdiff(part, own)
  remaining <- remaining[order(match(heads[remaining], topo))]
  placed <- character(0)
  chain <- list()
  while (length(remaining) > 0) {
    target <- union(c(base, s), placed)
    fits <- vapply(remaining, function(k) {
      cond <- terms[[k]]$cond
      v <- terms[[k]]$var
      !(v %in% target) &&
        all(cond %in% target) &&
        msep(G, v, setdiff(target, cond), cond)
    }, logical(1))
    if (!any(fits)) {
      return(NULL)
    }
    k <- remaining[which(fits)[1]]
    v <- terms[[k]]$var
    term <- terms[[k]]
    term$cond <- minimize_cond(v, setdiff(target, s), G, topo)
    chain[[length(chain) + 1]] <- term
    placed <- c(placed, v)
    remaining <- setdiff(remaining, k)
  }
  new_terms <- c(terms[-part], chain)
  if (!track) {
    return(new_terms)
  }
  list(
    terms = new_terms,
    aside = probability(
      var = s,
      cond = minimize_cond(s, union(base, placed), G, topo)
    )
  )
}

#' Join a term to an assembled joint distribution
#'
#' Algorithm 2: join P(J | D) with P(v | cond), inserting first every
#' condition of the joint above `v`, from the highest down.
#'
#' @noRd
sum_join <- function(joint, v, cond, h, r, l, s, topo, G) {
  if (length(joint$J) == 0) {
    return(list(J = v, D = cond, Q = character(0)))
  }
  rank_v <- match(v, topo)
  repeat {
    above <- joint$D[match(joint$D, topo) > rank_v]
    if (length(above) == 0) {
      break
    }
    m <- above[which.max(match(above, topo))]
    if (!(m %in% r)) {
      return(NULL)
    }
    joint <- sum_insert(joint, m, h, r, l, s, topo, G)
    if (is.null(joint)) {
      return(NULL)
    }
  }
  d <- joint$D
  cond_new <- setdiff(union(d, cond), v)
  if (length(intersect(cond_new, c(joint$J, v))) > 0) {
    return(NULL)
  }
  # Theorem 3.1: the join set is fixed, so two tests decide the join.
  if (!msep(G, joint$J, setdiff(union(cond, v), d), d)) {
    return(NULL)
  }
  if (!msep(G, v, setdiff(setdiff(d, v), cond), cond)) {
    return(NULL)
  }
  list(J = c(joint$J, v), D = cond_new, Q = joint$Q)
}

#' Insert a variable into an assembled joint distribution
#'
#' Algorithm 3: insert P(m | E), where E holds the conditions below `s` and
#' the heads and insertable variables below `m`, without `s`.
#'
#' @noRd
sum_insert <- function(joint, m, h, r, l, s, topo, G) {
  hr <- c(h, r)
  e <- setdiff(union(l, hr[match(hr, topo) < match(m, topo)]), s)
  if (length(intersect(e, joint$J)) > 0) {
    return(NULL)
  }
  # Condition (b) of Lemma 4.1: the inserted term must not depend on `s`.
  # The test also covers the conditions of the joint outside E, which makes
  # P(m | E) the chain-rule factor of m in the new joint. For topologically
  # ordered terms those conditions are at most {s}, so this is the test
  # m _||_ s | E of the preprint.
  if (!msep(G, m, union(setdiff(setdiff(joint$D, m), e), s), e)) {
    return(NULL)
  }
  # Condition (a): the joint must not change when conditioned on E as well.
  if (!msep(G, joint$J, setdiff(e, joint$D), joint$D)) {
    return(NULL)
  }
  list(
    J = c(joint$J, m),
    D = setdiff(union(joint$D, e), m),
    Q = c(joint$Q, m)
  )
}

#' Sum a variable out of an assembled joint distribution
#'
#' Algorithm 4: sum `s` out of the assembled joint by the chain rule in the
#' order of assembly and divide by the inserted terms, which cancel the
#' chain-rule factors of the inserted variables.
#'
#' @noRd
sum_factorize <- function(joint, s, topo, G) {
  J <- joint$J
  m <- length(J)
  out <- list()
  for (i in seq_len(m)) {
    if (J[i] == s || J[i] %in% joint$Q) {
      next
    }
    later <- if (i < m) J[(i + 1):m] else character(0)
    cond <- setdiff(union(joint$D, later), s)
    out[[length(out) + 1]] <- probability(
      var = J[i],
      cond = minimize_cond(J[i], cond, G, topo)
    )
  }
  out
}

#' Merge and simplify nested summations
#'
#' Minimizing terms can move a term out of an inner summation, which leaves
#' Sum_a f(a) (Sum_b g(a, b)) where Sum_{a, b} f(a) g(a, b) could be simplified.
#' This merges inner sums of plain atomic terms into the product `P` whenever
#' their summation variables are not free anywhere else in `P`, simplifies the
#' merged product and keeps the result only if a summation was removed.
#' Returns NULL when nothing was gained.
#'
#' @noRd
simplify_nested_sums <- function(P, topo, G) {
  flat <- P
  repeat {
    merged <- FALSE
    for (i in seq_along(flat$children)) {
      child <- flat$children[[i]]
      # A product without a summation is spliced in as it is.
      if (child$product && length(child$sumset) == 0) {
        flat$children <- c(flat$children[-i], child$children)
        merged <- TRUE
        break
      }
      if (!is_plain_sum(child)) {
        next
      }
      others <- unlist(lapply(flat$children[-i], free_variables))
      if (length(intersect(child$sumset, union(others, flat$sumset))) == 0) {
        flat$sumset <- union(flat$sumset, child$sumset)
        flat$children <- c(flat$children[-i], child$children)
        merged <- TRUE
        break
      }
    }
    if (!merged) {
      break
    }
  }
  if (!all(vapply(flat$children, is_plain_term, logical(1)))) {
    return(NULL)
  }
  simplified <- simplify_sums(flat, topo, G, minimized = TRUE)
  if (length(simplified$sumset) == length(flat$sumset)) {
    return(NULL)
  }
  simplified
}

#' Test whether an expression is a summation of plain terms
#'
#' A summation over a product of plain atomic terms.
#'
#' @noRd
is_plain_sum <- function(P) {
  P$product &&
    length(P$sumset) > 0 &&
    all(vapply(P$children, is_plain_term, logical(1)))
}

#' Free variables of an expression
#'
#' The variables of an expression that are not bound by one of its summations.
#'
#' @noRd
free_variables <- function(P) {
  if (P$fraction) {
    vars <- union(free_variables(P$num), free_variables(P$den))
  } else if (P$product || P$sum) {
    vars <- unique(unlist(lapply(P$children, free_variables)))
  } else {
    vars <- unique(c(P$var, P$cond, P$do))
  }
  setdiff(vars, P$sumset)
}

#' Minimize the conditioning sets of all terms of an expression
#'
#' Minimize the conditioning set of every atomic term of an expression,
#' including terms outside summations and in denominators. Equal terms in a
#' numerator and its denominator then stay equal, so cancel_out() can still
#' remove them.
#'
#' @noRd
minimize_terms <- function(P, topo, G) {
  if (is.null(P)) {
    return(P)
  }
  if (P$fraction) {
    P$num <- minimize_terms(P$num, topo, G)
    P$den <- minimize_terms(P$den, topo, G)
    return(P)
  }
  if (P$product || P$sum) {
    P$children <- lapply(P$children, minimize_terms, topo = topo, G = G)
    return(P)
  }
  if (
    length(P$var) > 0 &&
    length(P$sumset) == 0 &&
    length(P$do) == 0 &&
    isTRUE(all(P$domain == 0))
  ) {
    P$cond <- minimize_cond(P$var, P$cond, G, topo)
  }
  P
}

#' Minimal conditioning set of a term
#'
#' Algorithm 5: remove the idle conditions of P(w | cond). Separation is a
#' compositional graphoid. By intersection, an idle condition stays idle when
#' another idle condition is removed, and by contraction, a condition that is
#' not idle never becomes idle. One pass of |cond| tests that drops every
#' condition idle in `cond` therefore gives the unique minimal conditioning set,
#' whatever order the preprint's loop would remove them in.
#'
#' @noRd
minimize_cond <- function(w, cond, G, topo) {
  if (length(cond) == 0) {
    return(cond)
  }
  idle <- vapply(
    cond,
    function(x) msep(G, w, x, setdiff(cond, x)),
    logical(1)
  )
  cond[!idle] %ts% topo
}

#' Separation test with special cases
#'
#' The separation test of the preprint: true if x or y is empty or contained
#' in z, false if x and y share a variable outside z.
#'
#' @noRd
msep <- function(G, x, y, z) {
  x <- setdiff(x, z)
  y <- setdiff(y, z)
  if (length(x) == 0 || length(y) == 0) {
    return(TRUE)
  }
  if (length(intersect(x, y)) > 0) {
    return(FALSE)
  }
  wrap_dsep(G, x, y, z)
}
