#' @description
#' Do-calculus is concerned with estimating the interventional distribution of
#' some action from the observed joint probability distribution of the
#' variables in a given causal structure. All identifiable causal effects can
#' be derived using the rules of do-calculus, but the rules themselves do not
#' give any direct indication whether the effect in question is identifiable or
#' not. Shpitser and Pearl (2006a) constructed an algorithm for identifying
#' joint interventional distributions in causal models, which contain
#' unobserved variables and induce directed acyclic graphs. A highly similar
#' algorithm was constructed earlier by Tian (2002). The algorithm of Shpitser
#' and Pearl (2006a) can be seen as a repeated application of the rules of
#' do-calculus and known properties of probabilities, and it ultimately either
#' derives an expression for the causal distribution or fails to identify the
#' effect, in which case the effect is unidentifiable. Shpitser and Pearl
#' (2006b) also presented a generalized algorithm for identification of
#' conditional causal effects. causaleffect provides an implementation of this
#' algorithm. In addition to ordinary identifiability, implementations of
#' several other algorithms in causal inference are provided. These include
#' algorithms for z-identifiability, transportability, z-transportability and
#' meta-transportability of causal effects by Bareinboim and Pearl (2012,
#' 2013a, 2013b, 2013c). Recently, many of these algorithms were combined under
#' a single algorithm by Bareinboim and Pearl (2014), which is also provided
#' along with an implementation of an algorithm for recovering from selection
#' bias by Bareinboim and Tian (2015).
#'
#' @section Functions:
#' * [causal_effect()] identifies joint and conditional causal effects with the
#'   ID and IDC algorithms, optionally with pruning and simplification.
#' * [generalize()] derives transport formulas from multiple domains with
#'   limited experiments. [transport()], [meta_transport()] and
#'   [aux_effect()] are special cases for transportability between two
#'   domains, meta-transportability and z-identifiability.
#' * [surrogate_outcome()] identifies causal effects using surrogate outcomes.
#' * [recover()] recovers causal effects from selection bias.
#' * [verma_constraints()] derives the Verma constraints of a causal model.
#' * [get_expression()] converts the results into LaTeX expressions, and
#'   [parse_graphml()] reads causal diagrams from GraphML files.
#'
#' The earlier names of the functions, such as `causal.effect()`, remain
#' available as aliases.
#'
#' @section Graphs:
#' Every function that takes a causal diagram or a selection diagram accepts
#' it in three forms:
#' * A character string in the syntax of the dosearch package, with one edge
#'   on each line (or separated by semicolons): `X -> Y` for a directed edge
#'   and `X <-> Y` or `X -- Y` for a bidirected edge, which stands for an
#'   unobserved confounder. A line with a single name adds a vertex without
#'   edges. This form needs no other packages.
#' * A `caugi` DAG or ADMG, whose `-->` edges are directed and whose `<->`
#'   edges are bidirected.
#' * An `igraph` graph in the syntax of earlier versions of the package, where
#'   a bidirected edge is a pair of reciprocal directed edges, both with the
#'   edge attribute `description = "U"`:
#'
#' ```
#' g <- igraph::graph_from_literal(X -+ Y, Y -+ X)
#' g <- igraph::set_edge_attr(g, "description", index = 1:2, value = "U")
#' ```
#'
#' The same graph is `"X <-> Y"` as a string.
#'
#' Selection variables of selection diagrams, used by [generalize()],
#' [transport()], [meta_transport()] and [recover()], are named in the
#' argument `selection` of these functions. In `igraph` graphs they can
#' instead be marked by the vertex attribute `description = "S"`:
#'
#' ```
#' d <- igraph::graph_from_literal(S -+ Y)
#' d <- igraph::set_vertex_attr(d, "description", index = 1, value = "S")
#' ```
#'
#' @section Graph computations:
#' The graphs are converted into an internal representation in base R, and
#' the computations on them use the caugi package if it is installed and base
#' R otherwise. Neither caugi nor igraph is required. The option
#' `causaleffect.backend` selects the backend explicitly: `"auto"` (the
#' default) for the choice above, or `"caugi"`, `"base"` or `"igraph"`. The
#' igraph backend is used only when the option selects it, because base R is
#' faster than igraph for the graphs of typical causal models. The results are
#' the same for every backend. Graphs in the derivation steps returned with
#' `steps = TRUE` have the form of the input graph.
#'
#' @references
#' Bareinboim E., Pearl J. 2012 Causal Inference by Surrogate Experiments:
#' z-identifiability. *Proceedings of the 28th Conference on Uncertainty in
#' Artificial Intelligence*, 113--120.
#'
#' Bareinboim E., Pearl J. 2013a A General Algorithm for Deciding
#' Transportability of Experimental Results. *Journal of Causal Inference*,
#' **1**, 107--134.
#'
#' Bareinboim E., Pearl J. 2013b Meta-Transportability of Causal Effects: A
#' Formal Approach. *Proceedings of the 16th International Conference on
#' Artificial Intelligence and Statistics*, 135--143.
#'
#' Bareinboim E., Pearl J. 2013c Causal Transportability with Limited
#' Experiments. *Proceedings of the 27th AAAI Conference on Artificial
#' Intelligence*, 95--101.
#'
#' Bareinboim E., Pearl J. 2014 Transportability from Multiple Environments
#' with Limited Experiments: Completeness Results. *Proceedings of the 27th
#' Annual Conference on Neural Information Processing Systems*, 280--288.
#'
#' Bareinboim E., Tian J. 2015 Recovering Causal Effects From Selection Bias.
#' *In Proceedings of the 29th AAAI Conference on Artificial Intelligence*,
#' 3475--3481.
#'
#' Pearl J. 2009 *Causality: Models, Reasoning and Inference*, New York:
#' Cambridge University Press.
#'
#' Shpitser I., Pearl J. 2006a Identification of Joint Interventional
#' Distributions in Recursive semi-Markovian Causal Models. *Proceedings of the
#' 21st National Conference on Artificial Intelligence*, **2**, 1219--1226.
#'
#' Shpitser I., Pearl J. 2006b Identification of Conditional Interventional
#' Distributions. *Proceedings of the 22nd Conference on Uncertainty in
#' Artificial Intelligence*, 437--444.
#'
#' Lodato I., Hiranandani S., Iyer A. V. 2026a A Fast and Sound Algorithm to
#' Simplify Summations in Interventional Queries Expressions.
#' arXiv:2611.18416.
#'
#' Lodato I., Hiranandani S., Iyer A. V. 2026b On the Trajectories of the ID
#' Algorithm. arXiv:2611.25877.
#'
#' Tian J. 2002 Studies in Causal Reasoning and Learning. PhD thesis,
#' Department of Computer Science, University of California, Los Angeles.
#'
#' Tian, J., Pearl J. 2002 On Testable Implications of Causal Models with
#' Hidden variables. *Proceedings of the Eighteenth Conference on Uncertainty
#' in Artificial Intelligence*, 519--527.
#'
#' Tikka, S., Karvanen J. 2017 Identifying Causal Effects with the R Package
#' causaleffect. Journal of Statistical Software, **76(12)**, 1--30.
#'
#' Tikka, S., Karvanen J. 2017 Simplifying Probabilistic Expressions in Causal
#' Inference. Journal of Machine Learning Research, **18(36)**, 1--30.
#'
#' Tikka, S., Karvanen J. 2018 Enhancing Identification of Causal Effects by
#' Pruning. Journal of Machine Learning Research, **18(194)**, 1--23.
"_PACKAGE"

## usethis namespace: start
#' @importFrom stats setNames
#' @importFrom utils combn
## usethis namespace: end
NULL
