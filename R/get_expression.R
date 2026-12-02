#' Get the expression of a probability object
#'
#' @description
#' Converts an object of class `probability`, returned by [causal_effect()],
#' [generalize()], [transport()], [meta_transport()], [aux_effect()],
#' [surrogate_outcome()] or [recover()] with `expr = FALSE`, into a character
#' string that represents the expression in LaTeX syntax.
#'
#' `get.expression()` is an alias of `get_expression()`, kept for backward
#' compatibility.
#'
#' @details
#' A term \eqn{P(y \mid x)} is written as `P(y|x)`, and summations and
#' fractions are written with the LaTeX commands `sum` and `frac`. In
#' transport formulas, terms of the target domain carry an asterisk
#' superscript and terms of the source domains carry the index of the domain
#' as a superscript in parentheses (the index is omitted when there is only
#' one source domain). Experimental distributions show the intervened
#' variables as a subscript. Weighted sums over alternative source domains,
#' produced by [generalize()] and [meta_transport()], have weights
#' \eqn{w_i^{(j)}}.
#'
#' A summation extends over the factors that follow it, up to the end of the
#' argument of `frac` or of the parentheses that contain it. It is written in
#' parentheses only when a factor that follows contains one of its summation
#' variables, and a weighted sum only when it is multiplied by other factors
#' or summed over.
#'
#' With `primes = TRUE`, a variable that is summed over in a nested summation
#' gets prime symbols, so that it is distinguished from the instantiations of
#' the same variable outside the summation. One to three primes are written
#' as prime symbols, and \eqn{k > 3} primes as the superscript \eqn{(k)}, as
#' in `X^{(4)}`. A summation over primed variables needs no parentheses.
#'
#' @param x An object of class `probability`, an internal list structure that
#'   describes a probabilistic expression.
#' @param primes A logical value. If `TRUE`, prime symbols are appended to
#'   summation variables to distinguish them from other instantiations of
#'   the same variables.
#' @returns A character string containing the expression in LaTeX syntax.
#' @author Santtu Tikka
#' @seealso [causal_effect()], [generalize()], [transport()],
#'   [meta_transport()], [aux_effect()], [surrogate_outcome()], [recover()]
#' @examples
#' # A bidirected edge between X and Z
#' g <- "X -> Y; Z -> X; Z -> Y; X <-> Z"
#' x <- causal_effect(y = "Y", x = "X", z = NULL, G = g, expr = FALSE)
#' get_expression(x, primes = FALSE)
#' get_expression(x, primes = TRUE)
#' @export
get_expression <- function(x, primes = FALSE) {
  if (!inherits(x, "probability")) {
    stop("Argument 'x' must be an object of class 'probability'.", call. = FALSE)
  }
  check_flags(primes = primes)
  query <- unique(unlist(attr(x, "query")))
  prime_counter <- setNames(rep(1, length(query)), query)
  target_sym <- "^*("
  single_source <- FALSE
  if (!is.null(attr(x, "algorithm"))) {
    if (attr(x, "algorithm") == "zid") target_sym <- "("
  }
  if (!is.null(attr(x, "sources"))) {
    if (attr(x, "sources") == 1) single_source <- TRUE
  }
  get_expression_internal(x, primes, prime_counter, target_sym, single_source)
}

#' @rdname get_expression
#' @usage NULL
#' @export
get.expression <- get_expression

#' Convert a probability object into a LaTeX string
#'
#' Recursively builds the LaTeX representation of the probability object `x`
#' for [get_expression()]. `prime_counter` keeps track of the primes added to
#' summation variables when `primes = TRUE`, `target_sym` is the symbol used
#' for terms of the target domain, and `single_source` omits the domain index
#' when there is only one source domain.
#'
#' A summation extends over everything that follows it up to the end of the
#' enclosing argument of `frac`, parenthesis or term of a weighted sum.
#' `trailing` holds the free variables of the factors that follow `x` there,
#' and a summation of `x` is written in parentheses only if one of these
#' factors contains one of its summation variables. With `primes = TRUE`, a
#' summation variable that already has an instance is primed and differs from
#' the variables that follow, so it needs no parentheses. `factor` tells that
#' `x` is multiplied by something, in which case a weighted sum is written in
#' parentheses.
#'
#' @noRd
get_expression_internal <- function(x, primes, prime_counter, target_sym,
                                    single_source, trailing = character(0),
                                    factor = FALSE) {
  recurse <- function(y, trailing, factor) {
    get_expression_internal(
      y, primes, prime_counter, target_sym, single_source, trailing, factor
    )
  }
  sum_string <- ""
  wrap <- FALSE
  if (length(x$sumset) > 0) {
    clash <- intersect(x$sumset, trailing)
    if (primes) {
      clash <- setdiff(clash, names(prime_counter))
    }
    wrap <- length(clash) > 0
    if (wrap) {
      trailing <- character(0)
    }
    sum_vars <- x$sumset
    if (primes) {
      update <- set_primes(x$sumset, TRUE, prime_counter)
      prime_counter <- update$counter
      sum_vars <- paste0(x$sumset, update$super[x$sumset])
    }
    sum_string <- paste0("\\sum_{", paste0(sum_vars, collapse = ","), "}")
  }
  if (x$fraction) {
    body <- paste0(
      "\\frac{", recurse(x$num, character(0), FALSE),
      "}{", recurse(x$den, character(0), FALSE), "}"
    )
  } else if (x$sum) {
    terms <- vapply(
      seq_along(x$children),
      function(i) {
        paste0(
          "w_{", i, "}^{(", x$weight, ")}",
          recurse(x$children[[i]], character(0), TRUE)
        )
      },
      character(1)
    )
    body <- paste0(terms, collapse = " + ")
    if (length(x$sumset) > 0 || factor) {
      body <- paste0("\\left(", body, "\\right)")
    }
  } else if (x$product) {
    n <- length(x$children)
    if (n == 0) {
      body <- "1"
    } else {
      child_factor <- n > 1 || length(x$sumset) > 0 || factor
      free <- lapply(x$children, free_variables)
      body <- paste0(
        vapply(
          seq_len(n),
          function(i) {
            after <- unlist(free[seq_len(n) > i])
            recurse(x$children[[i]], union(after, trailing), child_factor)
          },
          character(1)
        ),
        collapse = ""
      )
    }
  } else {
    body <- term_expression(x, primes, prime_counter, target_sym, single_source)
  }
  out <- paste0(sum_string, body)
  if (wrap) {
    out <- paste0("\\left(", out, "\\right)")
  }
  out
}

#' Convert a term into a LaTeX string
#'
#' Writes the term `x` as `P(var|cond)`, with the intervened variables as a
#' subscript and the domain as a superscript; see [get_expression_internal()].
#'
#' @noRd
term_expression <- function(x, primes, prime_counter, target_sym,
                            single_source) {
  names_of <- function(vars) {
    if (!primes || length(vars) == 0) {
      return(paste0(vars, collapse = ","))
    }
    update <- set_primes(vars, FALSE, prime_counter)
    paste0(vars, update$super[vars], collapse = ",")
  }
  P <- "P"
  if (length(x$do) > 0) {
    P <- paste0(P, "_{", names_of(x$do), "}")
  }
  var_string <- names_of(x$var)
  if (x$domain == 1) {
    P <- paste0(P, target_sym, var_string)
  } else if (x$domain > 1 && !single_source) {
    P <- paste0(P, "^{(", x$domain - 1, ")}(", var_string)
  } else {
    P <- paste0(P, "(", var_string)
  }
  if (length(x$cond) > 0) {
    paste0(P, "|", names_of(x$cond), ")")
  } else {
    paste0(P, ")")
  }
}
