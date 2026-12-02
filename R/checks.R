#' Check that arguments are single logical values
#'
#' Signals an error unless every argument given in `...` is `TRUE` or
#' `FALSE`. The arguments are named by their names in `...`.
#'
#' @noRd
check_flags <- function(...) {
  args <- list(...)
  for (arg in names(args)) {
    x <- args[[arg]]
    if (!is.logical(x) || length(x) != 1L || is.na(x)) {
      stop("Argument '", arg, "' must be TRUE or FALSE.", call. = FALSE)
    }
  }
  invisible(TRUE)
}

#' Check that an argument is a set of variable names
#'
#' Signals an error unless `x` is a character vector of nonempty, distinct
#' variable names. `NULL` is accepted when `null = TRUE`, and an empty vector
#' is accepted unless `empty = FALSE`. `arg` is the name of the argument in
#' the error messages.
#'
#' @noRd
check_variables <- function(x, arg, null = FALSE, empty = TRUE) {
  if (is.null(x) && null) {
    return(invisible(TRUE))
  }
  if (!is.character(x) || anyNA(x) || any(!nzchar(x))) {
    stop(
      "Argument '", arg, "' must be a character vector of variable names.",
      call. = FALSE
    )
  }
  if (!empty && length(x) == 0L) {
    stop(
      "Argument '", arg, "' must contain at least one variable.",
      call. = FALSE
    )
  }
  if (anyDuplicated(x) > 0L) {
    stop(
      "Argument '", arg, "' contains duplicated variables: ",
      toString(unique(x[duplicated(x)])), ".",
      call. = FALSE
    )
  }
  invisible(TRUE)
}

#' Check that variables are present in a graph
#'
#' Signals an error if the set `x`, named `arg`, contains variables that are
#' not in `v`. `where` describes the graph in the error message.
#'
#' @noRd
check_present <- function(x, arg, v, where = "the graph") {
  missing <- setdiff(x, v)
  if (length(missing) > 0L) {
    stop(
      "Set '", arg, "' contains variables not present in ", where, ": ",
      toString(missing), ".",
      call. = FALSE
    )
  }
  invisible(TRUE)
}

#' Check that two sets of variables are disjoint
#'
#' Signals an error if the sets `x` and `y`, named `arg_x` and `arg_y`, have
#' variables in common.
#'
#' @noRd
check_disjoint <- function(x, y, arg_x, arg_y) {
  if (length(intersect(x, y)) > 0L) {
    stop(
      "Sets '", arg_x, "' and '", arg_y, "' are not disjoint.",
      call. = FALSE
    )
  }
  invisible(TRUE)
}

#' Check that a set of variables contains no selection variables
#'
#' Signals an error if the set `x`, named `arg`, contains any of the
#' selection variables `s`.
#'
#' @noRd
check_not_selection <- function(x, arg, s) {
  found <- intersect(x, s)
  if (length(found) > 0L) {
    stop(
      "Set '", arg, "' cannot contain selection variables: ",
      toString(found), ".",
      call. = FALSE
    )
  }
  invisible(TRUE)
}
