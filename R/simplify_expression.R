#' Simplify a probability expression by removing summed terms
#'
#' Simplifies the fraction `P_num / P_den` (or `P_num` alone when `P_den` is
#' `NULL`) by removing leading factors of products whose variables are summed
#' over, and by cancelling common trailing factors of the numerator and the
#' denominator. Used by the transportability algorithms `trmz()` and
#' `trso()`; `causal_effect()` uses `parse_expression()` instead.
#'
#' @noRd
simplify_expression <- function(P_num, P_den) {
  if (is.null(P_den)) {
    if (P_num$fraction) {
      P_new <- simplify_expression(P_num$num, P_num$den)
      if (P_new$product && length(P_new$children) == 1) {
        ss <- P_new$sumset
        P_new <- P_new$children[[1]]
        P_new$sumset <- union(P_new$sumset, ss)
      }
      return(P_new)
    }
    P <- P_num
    if (P$product) {
      parse_children <- sapply(P$children, FUN = function(x) (x$product || length(x$sumset) > 0 || x$fraction || x$sum))
      if (sum(parse_children) > 0) return(P)
      while (length(P$sumset) > 0) {
        if (P$children[[1]]$var %in% P$sumset) {
          P$sumset <- setdiff(P$sumset, P$children[[1]]$var)
          P$children <- P$children[-1]
        } else break
      }
      if (length(P$children) == 1) {
        ch <- P$children[[1]]
        return(probability(var = ch$var, cond = ch$cond, sumset = P$sumset,
          domain = ch$domain, do = ch$do))
      }
      if (length(P$children) == 0) {
        return(probability())
      } else return(P)
    } else {
      # return(probability(var = setdiff(P$var, P$sumset), cond = P$cond, sumset = c(),
      #   domain = P$domain, do = P$do))
    }
  } else {
    P_num <- simplify_expression(P_num, NULL)
    P_den <- simplify_expression(P_den, NULL)
    if (length(P_den$sumset) > 0) {
      P_new <- probability(fraction = TRUE)
      P_new$num <- P_num
      P_new$den <- P_den
      return(P_new)
    } else {
      # A denominator without summations that is no term at all sums to one.
      if (!P_den$product && !P_den$fraction && length(P_den$var) == 0) {
        return(P_num)
      }
      if (!P_num$product) {
        return(probability(fraction = TRUE, num = P_num, den = P_den))
      }
      if (P_num$product) {
        parse_children_num <- sapply(P_num$children, FUN = function(x) (x$product || length(x$sumset) > 0 || x$fraction || x$sum))
        # if (sum(parse_children_num) > 0) {
        #   P_new <- probability(fraction = TRUE)
        #   P_new$num <- P_num
        #   P_new$den <- P_den
        #   return(P_new)
        # }
        if (P_den$product) {
          parse_children_den <- sapply(P_den$children, FUN = function(x) (x$product || length(x$sumset) > 0 || x$fraction || x$sum))
          if (sum(parse_children_den) > 0) {
            # P_new <- probability(fraction = TRUE)
            # P_new$num <- P_num
            # P_new$den <- P_den
            # return(P_new)
          } else {
            last_num <- length(P_num$children)
            last_den <- length(P_den$children)
            while (length(P_den$children) > 0) {
              P_num$children <- P_num$children[-last_num]
              P_den$children <- P_den$children[-last_den]
              last_num <- last_num - 1
              last_den <- last_den - 1
            }
            #if (length(P_den$children) == 1) P_den <- P_den$children[[1]]
            if (length(P_den$children) == 0) {
              return(P_num)
            } else {
              # P_new <- probability(fraction = TRUE)
              # P_new$num <- P_num
              # P_new$den <- P_den
              # return(P_new)
            }
          }
        } else {
          P_num$children <- P_num$children[-length(P_num$children)]
          if (length(P_num$children) == 1) {
            ch <- P_num$children[[1]]
            ch$sumset <- P_num$sumset
            return(ch)
          }
          return(P_num)
        }
      }
    }
  }
}
