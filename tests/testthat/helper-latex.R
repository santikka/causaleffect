# Reading printed expressions back. A string returned by get_expression() is
# parsed under its reading convention: a summation extends over the factors
# that follow it up to the end of the enclosing argument of \frac or
# parenthesis. The parsed expression is evaluated on a structural causal
# model, so a missing or misplaced parenthesis shows up as a numerical error.

# The position of the character that closes the bracket opened at `i`.
closing_bracket <- function(s, i, open = "{", close = "}") {
  depth <- 0
  for (k in i:nchar(s)) {
    ch <- substr(s, k, k)
    if (ch == open) depth <- depth + 1
    if (ch == close) {
      depth <- depth - 1
      if (depth == 0) return(k)
    }
  }
  stop("Unbalanced brackets in ", s)
}

# The position of the \right) that closes the \left( at `i`.
closing_parenthesis <- function(s, i) {
  depth <- 0
  k <- i
  repeat {
    rest <- substr(s, k, nchar(s))
    if (startsWith(rest, "\\left(")) {
      depth <- depth + 1
      k <- k + 6
    } else if (startsWith(rest, "\\right)")) {
      depth <- depth - 1
      if (depth == 0) return(k)
      k <- k + 7
    } else if (k > nchar(s)) {
      stop("Unbalanced parentheses in ", s)
    } else {
      k <- k + 1
    }
  }
}

# Split a list of variable names at the commas outside braces.
split_names <- function(s) {
  out <- character(0)
  depth <- 0
  current <- ""
  for (ch in strsplit(s, "")[[1]]) {
    if (ch == "{") depth <- depth + 1
    if (ch == "}") depth <- depth - 1
    if (ch == "," && depth == 0) {
      out <- c(out, current)
      current <- ""
    } else {
      current <- paste0(current, ch)
    }
  }
  if (nzchar(current)) out <- c(out, current)
  out
}

# Parse a product of factors; a summation takes the rest of the product.
parse_latex <- function(s) {
  factors <- list()
  i <- 1
  n <- nchar(s)
  while (i <= n) {
    rest <- substr(s, i, n)
    if (startsWith(rest, "\\sum_{")) {
      j <- closing_bracket(s, i + 5)
      factors[[length(factors) + 1]] <- list(
        type = "sum",
        vars = split_names(substr(s, i + 6, j - 1)),
        body = parse_latex(substr(s, j + 1, n))
      )
      return(factors)
    }
    if (startsWith(rest, "\\frac{")) {
      j <- closing_bracket(s, i + 5)
      k <- closing_bracket(s, j + 1)
      factors[[length(factors) + 1]] <- list(
        type = "frac",
        num = parse_latex(substr(s, i + 6, j - 1)),
        den = parse_latex(substr(s, j + 2, k - 1))
      )
      i <- k + 1
    } else if (startsWith(rest, "\\left(")) {
      j <- closing_parenthesis(s, i)
      factors[[length(factors) + 1]] <- list(
        type = "group",
        body = parse_latex(substr(s, i + 6, j - 1))
      )
      i <- j + 7
    } else if (startsWith(rest, "P")) {
      k <- i + 1
      do <- character(0)
      if (substr(s, k, k) == "_") {
        j <- closing_bracket(s, k + 1)
        do <- split_names(substr(s, k + 2, j - 1))
        k <- j + 1
      }
      # The closing parenthesis of the term, skipping superscripts such as
      # ^{(4)}.
      j <- k + 1
      depth <- 0
      repeat {
        ch <- substr(s, j, j)
        if (ch == "{") depth <- depth + 1
        if (ch == "}") depth <- depth - 1
        if (ch == ")" && depth == 0) break
        j <- j + 1
      }
      parts <- strsplit(substr(s, k + 1, j - 1), "|", fixed = TRUE)[[1]]
      factors[[length(factors) + 1]] <- list(
        type = "term",
        var = split_names(parts[1]),
        cond = if (length(parts) > 1) split_names(parts[2]) else character(0),
        do = do
      )
      i <- j + 1
    } else if (startsWith(rest, "1")) {
      factors[[length(factors) + 1]] <- list(type = "one")
      i <- i + 1
    } else {
      stop("Cannot parse ", rest)
    }
  }
  factors
}

# The variable of a possibly primed name such as X^{\prime} or X^{(4)}.
unprimed <- function(x) sub("\\^\\{.*\\}$", "", x)

evaluate_latex <- function(factors, values, model) {
  value <- 1
  for (f in factors) {
    value <- value * switch(f$type,
                            one = 1,
                            group = evaluate_latex(f$body, values, model),
                            frac = evaluate_latex(f$num, values, model) /
                              evaluate_latex(f$den, values, model),
                            sum = {
                              grid <- expand.grid(rep(list(0:1), length(f$vars)))
                              total <- 0
                              for (r in seq_len(nrow(grid))) {
                                values[f$vars] <- as.list(grid[r, , drop = FALSE])
                                total <- total + evaluate_latex(f$body, values, model)
                              }
                              total
                            },
                            term = {
                              printed <- c(f$var, f$cond, f$do)
                              unbound <- setdiff(printed, names(values))
                              if (length(unbound) > 0) {
                                stop("Unbound variable(s): ", toString(unbound))
                              }
                              vals <- stats::setNames(values[printed], unprimed(printed))
                              joint <- model_distribution(model, 1, unprimed(f$do))
                              marginal(joint, unprimed(printed), vals) /
                                marginal(joint, unprimed(c(f$cond, f$do)), vals)
                            }
    )
  }
  value
}

# Largest difference between the printed expression `s` of P(y | do(x), z),
# read under the convention, and the true effect in `scm`.
printed_effect_error <- function(s, scm, y, x, z = character(0)) {
  factors <- parse_latex(s)
  model <- scm_model(list(scm))
  free <- union(c(y, x, z), scm$observed)
  grid <- expand.grid(rep(list(0:1), length(free)))
  names(grid) <- free
  errors <- vapply(seq_len(nrow(grid)), function(r) {
    values <- as.list(grid[r, , drop = FALSE])
    abs(
      evaluate_latex(factors, values, model) -
        true_effect(model, y, x, z, values)
    )
  }, numeric(1))
  max(errors)
}
