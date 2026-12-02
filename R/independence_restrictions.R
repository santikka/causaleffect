#' Independence restrictions between c-components
#'
#' @description
#' Lists the independence restrictions between the c-components of the causal
#' diagram `G`, where a c-component is a maximal set of variables connected
#' by paths of bidirected edges. Two variables \eqn{X} and \eqn{Y} that are
#' not connected by a bidirected edge share no latent variable, so their
#' potential responses to their parents are independent (Pearl, 1995):
#' \deqn{Y_{pa(Y)} \perp X_{pa(X)}.}{Y_pa(Y) _||_ X_pa(X).}
#' For every variable \eqn{Y}, the function returns the variables of the
#' other c-components, whose potential responses are jointly independent of
#' that of \eqn{Y}.
#'
#' @details
#' The restrictions of Pearl (1995) hold for every pair of variables that are
#' not connected by a bidirected edge. The function reports the pairs in
#' different c-components, which are connected by no path of bidirected
#' edges. Two variables of the same c-component that are not adjacent through
#' a bidirected edge also satisfy the restriction but are not reported.
#'
#' @param G The causal diagram: a character string in the syntax of the
#'   dosearch package, a `caugi` DAG or ADMG, or an `igraph` graph in the
#'   syntax of the package, as in [causal_effect()].
#' @returns A named list with one element for each variable of `G`, in a
#'   topological order of `G`. The element of a variable is a character
#'   vector, in the same order, of the variables of the other c-components.
#'   The list is empty if `G` has a single c-component.
#' @references
#' Pearl J. 1995 On the Testability of Causal Models with Latent and
#' Instrumental Variables. *Proceedings of the Eleventh Conference on
#' Uncertainty in Artificial Intelligence*, 435--443.
#' @author Santtu Tikka
#' @seealso [exclusion_restrictions()] for the exclusion restrictions and
#'   [verma_constraints()] for the constraints that a model implies on the
#'   observational distribution.
#' @examples
#' # An instrumental variable model: z -> x -> y with a bidirected edge
#' # between x and y. The c-components are {z} and {x, y}, so the response
#' # of z is independent of the responses of x and y.
#' independence_restrictions("z -> x; x -> y; x <-> y")
#' @export
independence_restrictions <- function(G) {
  input <- prepare_causal_graph(G)
  topo <- input$topo
  if (length(topo) == 0L) {
    stop("Graph 'G' must have at least one vertex.", call. = FALSE)
  }
  cc <- c_components(input$graph, topo)
  if (length(cc) < 2L) {
    return(list())
  }
  indep <- stats::setNames(vector(mode = "list", length = length(topo)), topo)
  for (i in seq_along(cc)) {
    others <- Reduce(union, cc[-i]) %ts% topo
    indep[cc[[i]]] <- list(others)
  }
  indep
}
