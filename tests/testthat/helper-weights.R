# Weights of the variables of an expression, used by the tests of the
# trajectories results.
#
# Returns a named numeric vector that gives, for each variable of the
# probability object `P`, the number of terms of which it is the head minus
# the number of summations over it, counting the terms and summations of a
# denominator negatively (Lodato, Hiranandani and Iyer, 2026, "On the
# trajectories of the ID algorithm", Section 4). In every expression of an
# interventional distribution, each outcome has weight one and every other
# variable weight zero, and the rewritings of the simplification procedures
# preserve the weights. Variables with weight zero are dropped. Weighted sums
# over source domains are not supported.
#
expression_weights <- function(P) {
  w <- numeric(0)
  add <- function(w, vars, a) {
    for (v in vars) {
      w[v] <- (if (is.na(w[v])) 0 else w[v]) + a
    }
    w
  }
  if (P$sum) {
    stop("Weighted sums are not supported.", call. = FALSE)
  }
  if (P$fraction) {
    w <- expression_weights(P$num)
    d <- expression_weights(P$den)
    for (v in names(d)) {
      w <- add(w, v, -d[[v]])
    }
  } else if (P$product) {
    for (child in P$children) {
      cw <- expression_weights(child)
      for (v in names(cw)) {
        w <- add(w, v, cw[[v]])
      }
    }
  } else {
    w <- add(w, P$var, 1)
  }
  w <- add(w, P$sumset, -1)
  w[w != 0]
}
