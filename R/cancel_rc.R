#' Cancel terms in a product of recovered c-factors
#'
#' Combines the list of probability objects `product_list` produced by the
#' selection bias recovery algorithm into a single product or fraction,
#' cancelling denominators that are identical to numerators of other factors.
#'
#' @noRd
cancel_rc <- function(product_list) {
  is_fraction <- vapply(product_list, function(p) p$fraction, logical(1))
  nums <- lapply(product_list, function(p) if (p$fraction) p$num else p)
  dens <- lapply(product_list[is_fraction], function(p) p$den)
  # Each denominator cancels at most one equal numerator, and every
  # denominator is compared with every numerator that is still left.
  used_num <- logical(length(nums))
  used_den <- logical(length(dens))
  for (i in seq_along(dens)) {
    for (j in seq_along(nums)) {
      if (!used_num[j] && identical(dens[[i]], nums[[j]])) {
        used_num[j] <- TRUE
        used_den[i] <- TRUE
        break
      }
    }
  }
  nums <- nums[!used_num]
  dens <- dens[!used_den]
  if (length(dens) == 0) {
    if (length(nums) == 1) {
      return(nums[[1]])
    }
    return(probability(product = TRUE, children = nums))
  }
  probability(
    fraction = TRUE,
    num = probability(product = TRUE, children = nums),
    den = probability(product = TRUE, children = dens)
  )
}
