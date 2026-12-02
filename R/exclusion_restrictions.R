#' Exclusion restrictions of a causal model
#'
#' @description
#' Lists the exclusion restrictions that the causal diagram `G` implies for
#' the potential responses of its variables (Pearl, 1995). For every variable
#' \eqn{Y} with parents \eqn{Pa(Y)} and every nonempty set \eqn{S} of
#' variables other than \eqn{Y} and its parents,
#' \deqn{Y_{pa(Y)} = Y_{pa(Y), s},}{Y_pa(Y) = Y_pa(Y),s,}
#' that is, once the parents of \eqn{Y} are fixed by an intervention, an
#' intervention on \eqn{S} does not change \eqn{Y}. The restrictions follow
#' from the missing directed edges of `G`.
#'
#' @details
#' The number of sets grows exponentially: a variable with \eqn{k} variables
#' that are neither the variable itself nor its parents has \eqn{2^k - 1} sets
#' `Z`. The function is therefore practical only for small graphs.
#'
#' @param G The causal diagram: a character string in the syntax of the
#'   dosearch package, a `caugi` DAG or ADMG, or an `igraph` graph in the
#'   syntax of the package, as in [causal_effect()]. Bidirected edges do not
#'   affect the result.
#' @returns A named list with one element for each variable of `G` that has at
#'   least one variable other than itself and its parents, in a topological
#'   order of `G`. Each element is a list with the elements
#' * `pa`: a character vector of the parents of the variable, and
#' * `Z`: a list of character vectors, the nonempty sets of variables that are
#'   neither the variable nor its parents.
#'
#' The list is empty if no variable has such variables, which happens only
#' when `G` has a single vertex.
#' @references
#' Pearl J. 1995 On the Testability of Causal Models with Latent and
#' Instrumental Variables. *Proceedings of the Eleventh Conference on
#' Uncertainty in Artificial Intelligence*, 435--443.
#' @author Santtu Tikka
#' @seealso [independence_restrictions()] for the independence restrictions
#'   and [verma_constraints()] for the constraints that a model implies on
#'   the observational distribution.
#' @examples
#' # An instrumental variable model: z -> x -> y with a bidirected edge
#' # between x and y.
#' ex <- exclusion_restrictions("z -> x; x -> y; x <-> y")
#'
#' # The response of y to its parent x does not change when z is also set:
#' # y_x = y_{x,z}.
#' ex$y
#' @export
exclusion_restrictions <- function(G) {
  input <- prepare_causal_graph(G)
  topo <- input$topo
  if (length(topo) == 0L) {
    stop("Graph 'G' must have at least one vertex.", call. = FALSE)
  }
  G_obs <- observed_graph(input$graph)
  ex <- lapply(topo, function(y) {
    pa <- setdiff(parents(y, G_obs, topo), y)
    z <- setdiff(topo, union(y, pa))
    if (length(z) == 0L) {
      return(NULL)
    }
    list(pa = pa, Z = powerset(z)[-1])
  })
  names(ex) <- topo
  Filter(Negate(is.null), ex)
}
