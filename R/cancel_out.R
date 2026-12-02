#' Cancel common terms of fractions
#'
#' Recursively simplifies the fractions of the probability object `P` by
#' removing factors that appear in both the numerator and the denominator.
#' Returns `NULL` when a fraction reduces to one, and the numerator alone when
#' the denominator cancels out completely.
#'
#' @noRd
cancel_out <- function(P) {
  if (P$product) {
    # A child that cancels to one is NULL. Assigning NULL to an element of a
    # list would delete it and shift the remaining children, so the NULLs are
    # removed after all children have been processed.
    children <- lapply(P$children, cancel_out)
    P$children <- children[!vapply(children, is.null, logical(1))]
  }
  if (P$fraction) {
    P$num <- one_if_null(cancel_out(P$num))
    P$den <- one_if_null(cancel_out(P$den))
    if (identical(P$num, P$den, attrib.as.set = TRUE)) {
      return(NULL)
    }
    i <- 1
    k <- 0
    if (
      length(P$num$sumset) == 0 &&
      length(P$den$sumset) == 0 &&
      P$num$product &&
      P$den$product
    ) {
      while (
        i <= length(P$num$children) &&
        length(P$num$children) > 0 &&
        length(P$den$children) > 0
      ) {
        is_element <- FALSE
        for (j in seq_along(P$den$children)) {
          if (
            identical(
              P$num$children[[i]],
              P$den$children[[j]],
              attrib.as.set = TRUE
            )
          ) {
            is_element <- TRUE
            k <- j
            break
          }
        }
        if (is_element) {
          P$num$children <- P$num$children[-i]
          P$den$children <- P$den$children[-k]
          i <- 0
        }
        i <- i + 1
      }
    }
    # An atomic term has no children either, so an empty list of children
    # alone does not mean that the denominator has cancelled out.
    if (is_one(P$den)) {
      P$num$sumset <- union(P$num$sumset, P$sumset)
      return(P$num)
    }
    if (length(P$den$children) == 1) {
      P$den$children[[1]]$sumset <- union(
        P$den$sumset,
        P$den$children[[1]]$sumset
      )
      P$den <- P$den$children[[1]]
    }
    if (P$num$product && length(P$num$sumset) == 0) {
      j <- 1
      while (j <= length(P$num$children)) {
        if (identical(P$num$children[[j]], P$den, attrib.as.set = TRUE)) {
          P$num$children <- P$num$children[-j]
          if (length(P$num$children) == 1) {
            P$num <- P$num$children[[1]]
          }
          # Keep any summation of the remaining term itself.
          P$num$sumset <- union(P$num$sumset, P$sumset)
          return(P$num)
        }
        j <- j + 1
      }
    }
    if (length(P$num$children) == 1) {
      P$num$children[[1]]$sumset <- union(
        P$num$sumset,
        P$num$children[[1]]$sumset
      )
      P$num <- P$num$children[[1]]
    }
    if (identical(P$num, P$den, attrib.as.set = TRUE)) {
      return(NULL)
    }
  }
  return(P)
}

#' Test whether a probability expression is identically one
#'
#' Returns `TRUE` when `P` is `NULL` (a fraction that `cancel_out()` reduced
#' to one), a product whose factors have all cancelled, or a single term
#' summed over its own variables.
#'
#' @noRd
is_one <- function(P) {
  # cancel_out() returns NULL for a fraction that reduces to one.
  if (is.null(P)) {
    return(TRUE)
  }
  if (P$product) {
    return(length(P$children) == 0)
  }
  if (P$fraction || P$sum) {
    return(FALSE)
  }
  length(P$var) > 0 && setequal(P$sumset, P$var)
}

#' Replace NULL by the expression one
#'
#' [cancel_out()] returns `NULL` for an expression that reduces to one. Inside
#' a quotient, `NULL` would remove the numerator or the denominator from the
#' list, so it is replaced by an empty product, which is one.
#'
#' @noRd
one_if_null <- function(P) {
  if (is.null(P)) {
    return(probability(product = TRUE))
  }
  P
}
