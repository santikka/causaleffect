#' Prime superscripts for summation variables
#'
#' Updates the counter `counter`, named by variable, for the variables
#' `vars`: when `new = TRUE` (a new summation over `vars`), the count of each
#' variable is increased, and otherwise variables not yet seen are added with
#' count zero. Returns a list with the updated `counter` and the LaTeX
#' superscripts `super` for each variable, used by `get_expression()` with
#' `primes = TRUE`. The instance with count \eqn{k + 1} gets \eqn{k} primes,
#' written as `^{\prime}`, `^{\prime\prime}` and `^{\prime\prime\prime}` for
#' \eqn{k \le 3} and as `^{(k)}` for \eqn{k > 3}.
#'
#' @noRd
set_primes <- function(vars, new, counter) {
  primed <- intersect(vars, names(counter))
  initial <- setdiff(vars, names(counter))
  if (new) {
    counter[primed] <- counter[primed] + 1
    counter[initial] <- 1
  } else {
    counter[initial] <- 0
  }
  super <- vapply(counter, prime_superscript, character(1))
  list(counter = counter, super = stats::setNames(super, names(counter)))
}

#' Superscript of the instance with the given count
#'
#' @noRd
prime_superscript <- function(count) {
  k <- count - 1
  if (k < 1) {
    return("")
  }
  if (k > 3) {
    return(paste0("^{(", k, ")}"))
  }
  paste0("^{", strrep("\\prime", k), "}")
}
