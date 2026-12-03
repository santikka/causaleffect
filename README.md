
<!-- README.md is generated from README.Rmd. Please edit that file. -->

# causaleffect: an R package for causal effect identification

<!-- badges: start -->

[![Project Status: Active – The project has reached a stable, usable
state and is being actively
developed.](https://www.repostatus.org/badges/latest/active.svg)](https://www.repostatus.org/#active)
[![R-CMD-check](https://github.com/santikka/causaleffect/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/santikka/causaleffect/actions/workflows/R-CMD-check.yaml)
[![Codecov test
coverage](https://codecov.io/gh/santikka/causaleffect/graph/badge.svg)](https://app.codecov.io/gh/santikka/causaleffect)
[![CRAN
version](https://www.r-pkg.org/badges/version/causaleffect)](https://CRAN.R-project.org/package=causaleffect)
<!-- badges: end -->

causaleffect decides whether a causal effect can be computed from the
available data and, when it can, derives a formula for it. The causal
model is described by a causal diagram, a directed acyclic graph in
which bidirected edges stand for unobserved confounders, and the effect
of interest is an interventional distribution such as $P(y \mid do(x))$.
The package implements the ID and IDC algorithms of Shpitser and Pearl
(2006a, 2006b) for joint and conditional interventional distributions,
the transportability algorithm of Bareinboim and Pearl (2014) for
combining experimental and observational data from multiple domains, and
the selection bias recovery algorithm of Bareinboim and Tian (2015), all
of which build on the identification algorithm of Tian (2002). The
identification and transportability algorithms are complete: when they
fail, the effect cannot be identified from the given data without
further assumptions. Formulas are returned as LaTeX expressions or as R
objects that describe them, and from version 1.4.0 the package needs no
other packages to run.

Main features:

- Identification of joint and conditional causal effects with
  `causal_effect()`, which reports the hedge (the graphical obstacle to
  identification) when an effect is not identifiable.
- Shorter formulas through pruning (Tikka and Karvanen, 2018),
  simplification of summations (Tikka and Karvanen, 2017a; Lodato,
  Hiranandani and Iyer, 2026a) and topological orders that avoid
  quotients (Lodato, Hiranandani and Iyer, 2026b).
- Transport formulas from multiple domains with limited experiments with
  `generalize()`, and its special cases `transport()`,
  `meta_transport()` and `aux_effect()` (z-identifiability; Bareinboim
  and Pearl, 2012).
- Identification from experiments with surrogate outcomes with
  `surrogate_outcome()` (Tikka and Karvanen, 2019).
- Recovery of causal effects from selection bias with `recover()`.
- Verma constraints and the exclusion and independence restrictions
  implied by a causal diagram with `verma_constraints()`,
  `exclusion_restrictions()` and `independence_restrictions()`.
- Causal diagrams as character strings in the syntax of the dosearch
  package, as caugi graphs or as igraph graphs, or read from GraphML
  files with `parse_graphml()`.
- The full derivation of each formula with `steps = TRUE`, and
  conversion of results into LaTeX with `get_expression()`.

To cite causaleffect in publications, please use the article of Tikka
and Karvanen (2017b) in the Journal of Statistical Software. The same
reference is printed by `citation("causaleffect")`:

``` r
citation("causaleffect")
#> To cite causaleffect in publications use:
#> 
#>   Santtu Tikka, Juha Karvanen (2017). Identifying Causal Effects with
#>   the R Package causaleffect. Journal of Statistical Software, 76(12),
#>   1-30. doi:10.18637/jss.v076.i12
#> 
#> A BibTeX entry for LaTeX users is
#> 
#>   @Article{,
#>     title = {Identifying Causal Effects with the {R} Package {causaleffect}},
#>     author = {Santtu Tikka and Juha Karvanen},
#>     journal = {Journal of Statistical Software},
#>     year = {2017},
#>     volume = {76},
#>     number = {12},
#>     pages = {1--30},
#>     doi = {10.18637/jss.v076.i12},
#>   }
```

When you use one of the algorithms of the package, please also cite the
article that introduced it; see the [References](#references).

## Installation

You can install the latest release version of causaleffect from CRAN:

``` r
install.packages("causaleffect")
```

Alternatively, you can install the latest development version from
GitHub by using the devtools package:

``` r
install.packages("devtools")
devtools::install_github("santikka/causaleffect")
```

The development version requires R 4.2 or later and no other packages.
The following packages are optional:

- [caugi](https://CRAN.R-project.org/package=caugi) (1.4.0 or later)
  lets you give causal diagrams as caugi graphs. When it is installed,
  the graph computations use it.
- [igraph](https://CRAN.R-project.org/package=igraph) lets you give
  causal diagrams as igraph graphs, as in earlier versions of the
  package.
- [XML](https://CRAN.R-project.org/package=XML) and igraph are needed by
  `parse_graphml()` to read graphs from GraphML files.

## Examples

``` r
library("causaleffect")
```

The package vignettes describe the algorithms and their options in more
detail: `vignette("causaleffect")`, `vignette("simplification")` and
`vignette("new-features")`. From version 1.4.0, the functions have snake
case names, such as `causal_effect()` and `get_expression()`. The
earlier names with dots, such as `causal.effect()`, remain available as
aliases.

### Graph interface

#### Character strings

The simplest way to describe a causal diagram is a character string in
the syntax of the dosearch package. Each line, or each part separated by
a semicolon, is a directed edge `X -> Y` or a bidirected edge `X <-> Y`
(also written `X -- Y`), and a line with a single name adds a vertex
without edges. Vertex names cannot contain whitespace. The front-door
graph, for example, is:

``` r
frontdoor <- "x -> m; m -> y; x <-> y"
fd <- causal_effect(y = "y", x = "x", G = frontdoor)
fd
#> [1] "\\sum_{m}\\left(\\sum_{x}P(y|x,m)P(x)\\right)P(m|x)"
```

The result is a LaTeX expression, which renders as

$$\sum_{m}\left(\sum_{x}P(y|x,m)P(x)\right)P(m|x)$$

Longer graphs are easier to read one edge per line. The following graph
has an isolated vertex `w` and a bidirected edge written with `--`:

``` r
backdoor <- "
  z -> x
  z -> y
  x -> y
  x -- z
  w
"
causal_effect(y = "y", x = "x", G = backdoor)
#> [1] "\\sum_{z}P(y|z,x)P(z)"
```

#### caugi graphs

A caugi DAG or ADMG can be used as such. Its `-->` edges are directed
and its `<->` edges bidirected. The argument `simple = FALSE` allows a
directed and a bidirected edge between the same pair of vertices.

``` r
cg <- caugi::caugi(
  from = c("x", "m", "x"),
  edge = c("-->", "-->", "<->"),
  to = c("m", "y", "y"),
  class = "ADMG",
  simple = FALSE
)
causal_effect(y = "y", x = "x", G = cg)
```

All vertices of a graph are treated as observed variables. A DAG with
explicit latent variables is first projected onto its observed
variables, for example with `caugi::latent_project()`. Here the latent
variable `u` confounds `x` and `y`, which gives the front-door graph
above:

``` r
dag <- caugi::caugi(
  from = c("u", "u", "x", "m"),
  edge = c("-->", "-->", "-->", "-->"),
  to = c("x", "y", "m", "y"),
  class = "DAG"
)
admg <- caugi::latent_project(dag, latents = "u")
causal_effect(y = "y", x = "x", G = admg)
```

#### igraph graphs

igraph graphs follow the syntax of earlier versions of the package: a
bidirected edge is a pair of reciprocal directed edges, both with the
edge attribute `description = "U"`.

``` r
ig <- igraph::graph_from_literal(
  x -+ m, m -+ y, x -+ y, y -+ x,
  simplify = FALSE
)
ig <- igraph::set_edge_attr(ig, "description", index = 3:4, value = "U")
causal_effect(y = "y", x = "x", G = ig)
#> [1] "\\sum_{m}\\left(\\sum_{x}P(y|x,m)P(x)\\right)P(m|x)"
```

#### Selection diagrams

Selection diagrams, used for transportability and selection bias, add
selection variables to a causal diagram. For character strings and caugi
graphs, the selection variables are named by the argument `selection` of
`generalize()`, `transport()`, `meta_transport()` and `recover()`. In
igraph graphs, they can instead be marked by the vertex attribute
`description = "S"`. The following two calls are equivalent:

``` r
d <- "
  x -> z; z -> w; w -> v; v -> y; s -> v
  x <-> z; v <-> y; x <-> y
"
transport(y = "y", x = "x", D = d, selection = "s", primes = TRUE)
#> [1] "\\sum_{z,w,v}\\sum_{x^{\\prime},z^{\\prime}}P^*(y|x^{\\prime},z^{\\prime},w,v)P^*(v|w)P^*(z^{\\prime}|x^{\\prime})P^*(x^{\\prime})P^*(w|z)P_{x}(z)"
```

``` r
dg <- igraph::graph_from_literal(
  x -+ z, z -+ w, w -+ v, v -+ y, s -+ v,
  x -+ z, z -+ x, v -+ y, y -+ v, x -+ y, y -+ x,
  simplify = FALSE
)
dg <- igraph::set_edge_attr(dg, "description", index = 6:11, value = "U")
dg <- igraph::set_vertex_attr(dg, "description", index = "s", value = "S")
transport(y = "y", x = "x", D = dg, primes = TRUE)
#> [1] "\\sum_{z,w,v}\\sum_{x^{\\prime},z^{\\prime}}P^*(y|x^{\\prime},z^{\\prime},w,v)P^*(v|w)P^*(z^{\\prime}|x^{\\prime})P^*(x^{\\prime})P^*(w|z)P_{x}(z)"
```

#### Graphs in the derivation steps

With `steps = TRUE`, the functions also return the derivation of the
formula as a tree of the recursive calls of the algorithm. Each call
records the line of the algorithm that it applied and the graph that it
operated on, and the graphs have the form of the input graph. For the
front-door graph, the first call applies line 4 of the ID algorithm, and
a call two levels deeper applies line 2 to the subgraph induced by `x`
and `y`, again returned as a character string:

``` r
res <- causal_effect(y = "y", x = "x", G = frontdoor, steps = TRUE)
names(res)
#> [1] "P"     "steps" "id"
res$steps$call$line
#> [1] 4
step <- res$steps$branch[[1]]$branch[[1]]$call
step$line
#> [1] 2
cat(step$G)
#> x <-> y
```

For an igraph input, the graphs of the derivation are igraph graphs:

``` r
res <- causal_effect(y = "y", x = "x", G = ig, steps = TRUE)
class(res$steps$call$G)
#> [1] "igraph"
```

#### Graph backends

The graph computations use caugi when it is installed and base R
otherwise. The option `causaleffect.backend` (`"auto"`, `"caugi"`,
`"base"` or `"igraph"`) selects the backend explicitly, and the results
are the same for every backend:

``` r
op <- options(causaleffect.backend = "base")
causal_effect(y = "y", x = "x", G = frontdoor)
#> [1] "\\sum_{m}\\left(\\sum_{x}P(y|x,m)P(x)\\right)P(m|x)"
options(op)
```

### Identification suite

#### Causal effects

`causal_effect()` identifies the interventional distribution of `y`
under the intervention `do(x)` with the ID algorithm. With
`primes = TRUE`, the summation variables are primed when the same
variable also appears free:

``` r
causal_effect(y = "y", x = "x", G = frontdoor, primes = TRUE)
#> [1] "\\sum_{m}\\sum_{x^{\\prime}}P(y|x^{\\prime},m)P(x^{\\prime})P(m|x)"
```

The ID algorithm also identifies effects for which no adjustment formula
exists. In the napkin graph, the effect of `x` on `y` is identifiable
although no set of observed variables satisfies the back-door criterion:

``` r
napkin <- "w2 -> w1; w1 -> x; x -> y; w2 <-> x; w2 <-> y"
causal_effect(y = "y", x = "x", G = napkin)
#> [1] "\\frac{\\sum_{w2}P(y|w2,w1,x)P(x|w2,w1)P(w2)}{\\sum_{w2}P(x|w2,w1)P(w2)}"
```

#### Conditional causal effects

Conditional interventional distributions $P(y \mid do(x), z)$ are
identified with the IDC algorithm when the argument `z` is given:

``` r
g <- "x -> y; w -> x; w -> z; z -> y"
causal_effect(y = "y", x = "x", z = "w", G = g)
#> [1] "\\frac{\\sum_{z}P(y|x,z)P(z|w)}{\\sum_{z,y}P(y|x,z)P(z|w)}"
```

#### Simplification and pruning

The formulas of the ID algorithm often contain summations that can be
removed. `simplify = TRUE` removes them:

``` r
causal_effect(y = "y", x = "x", G = g)
#> [1] "\\sum_{w,z}P(y|x,z)P(z|w)P(w)"
causal_effect(y = "y", x = "x", G = g, simplify = TRUE)
#> [1] "\\sum_{w}P(y|w,x)P(w)"
causal_effect(y = "y", x = "x", z = "w", G = g, simplify = TRUE)
#> [1] "P(y|w,x)"
```

`prune = TRUE` uses the pruning algorithm of Tikka and Karvanen (2018),
which removes the vertices that are not needed for identification before
deriving the formula:

``` r
p <- "
  x -> z_4; z_4 -> y; z_1 -> x; z_2 -> z_1; z_3 -> z_2; z_3 -> x
  z_5 -> z_1; z_5 -> z_4; x <-> z_2; z_2 <-> z_3; z_2 <-> y
  z_4 <-> y; z_4 <-> z_5
"
causal_effect(y = "y", x = "x", G = p)
#> [1] "\\sum_{z_5,z_4}\\frac{\\sum_{z_2}P(y|z_3,z_5,z_2,z_1,x,z_4)P(z_4|z_5,x)P(x|z_3,z_2,z_1)P(z_2|z_3)P(z_5)P(z_3)}{\\sum_{z_2}P(x|z_3,z_2,z_1)P(z_2|z_3)P(z_5)P(z_3)}P(z_5)"
causal_effect(y = "y", x = "x", G = p, prune = TRUE)
#> [1] "\\frac{\\sum_{z_3,z_5,z_2,z_4}P(y|z_3,z_5,z_2,z_1,x,z_4)P(z_4|z_5,x)P(x|z_3,z_2,z_1)P(z_2|z_3)P(z_5)P(z_3)}{\\sum_{z_3,z_2}P(x|z_3,z_2,z_1)P(z_2|z_3)P(z_3)}"
```

#### Non-identifiable effects

When an effect is not identifiable, `causal_effect()` signals an error.
With `stop_on_nonid = FALSE`, it returns an empty string instead, and
with `steps = TRUE` the derivation steps record the hedge that prevents
identification. The bow arc graph is the simplest example:

``` r
bow <- "x -> y; x <-> y"
causal_effect(y = "y", x = "x", G = bow, stop_on_nonid = FALSE)
#> [1] ""
res <- causal_effect(
  y = "y", x = "x", G = bow,
  steps = TRUE, stop_on_nonid = FALSE
)
res$id
#> [1] FALSE
res$steps$call[c("line", "v", "s")]
#> $line
#> [1] 5
#> 
#> $v
#> [1] "x" "y"
#> 
#> $s
#> [1] "y"
```

#### Expressions as objects

With `expr = FALSE`, the result is an object of class `probability`,
which `get_expression()` converts into a LaTeX string:

``` r
e <- causal_effect(y = "y", x = "x", G = backdoor, expr = FALSE)
class(e)
#> [1] "probability"
get_expression(e)
#> [1] "\\sum_{z}P(y|z,x)P(z)"
```

#### Transportability

`generalize()` derives a transport formula for the effect in a target
domain from data of several source domains, in each of which experiments
on some variables may be available (Bareinboim and Pearl, 2014). The
selection variables of each selection diagram point to the variables
whose mechanisms differ from those of the target domain. In the formula,
$P^*$ denotes a distribution of the target domain and $P^{(i)}$ a
distribution of the $i$th source domain, and the weights $w$ combine the
domains in which a term is identifiable.

``` r
d0 <- "
  Z_1 -> X; Z_2 -> X; X -> Z_3; Z_3 -> W; Z_3 -> U; U -> Y; W -> U
  Z_1 -> Z_3; Z_1 <-> Z_2; Z_1 <-> X; Z_2 <-> Z_3; Z_2 <-> U; W <-> Y
"
d1 <- paste(d0, "S_1 -> Z_2; S_2 -> Z_3; S_3 -> W", sep = ";")
d2 <- paste(d0, "S_1 -> Z_1; S_2 -> W; S_3 -> U", sep = ";")
generalize(
  y = "Y", x = "X",
  Z = list("Z_1", "Z_2", "Z_1"),
  D = list(d0, d1, d2),
  selection = c("S_1", "S_2", "S_3")
)
#> [1] "\\sum_{Z_1,Z_3,W,U}P^*(Y|Z_3,W,U)P^*(W|Z_3)\\left(w_{1}^{(1)}\\frac{\\sum_{Z_2}P_{Z_1}^*(U|Z_2,X,Z_3,W)P_{Z_1}^*(Z_3|Z_2,X)P^*(Z_2)}{\\sum_{Z_2,U}P_{Z_1}^*(U|Z_2,X,Z_3,W)P_{Z_1}^*(Z_3|Z_2,X)P^*(Z_2)} + w_{2}^{(1)}P_{Z_2}^{(1)}(U|Z_3,W)\\right)\\left(w_{1}^{(2)}\\sum_{Z_2}P_{Z_1}^*(Z_3|Z_2,X)P^*(Z_2) + w_{2}^{(2)}\\sum_{Z_2}P_{Z_1}^{(2)}(Z_3|Z_2,X)P^{(2)}(Z_2)\\right)P^*(Z_1)"
```

`transport()`, used in the example on selection diagrams above, is the
special case of a single source domain without experiments (Bareinboim
and Pearl, 2013a), and `meta_transport()` combines observational data
from several source domains without experiments (Bareinboim and Pearl,
2013b):

``` r
m0 <- "
  X -> Z; W_1 -> W_2; W_2 -> Z; W_3 -> Z; X -> W_3; W_2 -> X; Z -> Y
  X <-> W_3; X <-> W_2; X <-> W_1; W_1 <-> Z
"
m1 <- paste(m0, "S_1 -> X; S_2 -> W_2; S_3 -> W_3; S_4 -> Y", sep = ";")
m2 <- paste(
  m0, "S_1 -> X; S_2 -> W_2; S_3 -> W_1; S_4 -> Y; S_5 -> Z",
  sep = ";"
)
meta_transport(
  y = "Y", x = "X", D = list(m1, m2),
  selection = "S_1, S_2, S_3, S_4, S_5"
)
#> [1] "\\sum_{W_1,W_2,W_3,Z}P_{W_2,X,W_3}^{(1)}(W_1,Z)P^*(Y|Z)P_{X}^{(2)}(W_3)P^*(W_2|W_1)"
```

#### Surrogate experiments and surrogate outcomes

The effect of `X` on `Y` in the following graph is not identifiable from
observational data alone, but `aux_effect()` identifies it when an
experiment on `Z` is available (z-identifiability):

``` r
ga <- "W -> Z; Z -> X; X -> Y; W -> Y; W <-> Y; Z <-> Y; Z <-> X"
causal_effect(y = "Y", x = "X", G = ga, stop_on_nonid = FALSE)
#> [1] ""
aux_effect(y = "Y", x = "X", z = "Z", G = ga)
#> [1] "\\sum_{W}P_{Z}(Y|W,X)P(W)"
```

`surrogate_outcome()` uses experiments in which the outcome of interest
was not measured. Here an experiment on `X` measured only the surrogate
outcome `Z`:

``` r
gs <- "W -> X; W -> Z; X -> Z; Z -> Y; X <-> Z"
experiments <- list(list(Z = "X", W = "Z"))
surrogate_outcome(y = "Y", x = "X", S = experiments, G = gs)
#> [1] "\\sum_{W,Z}P(Y|Z)P_{X}(Z|W)P(W)"
```

#### Selection bias

`recover()` derives a formula for the causal effect from data that were
collected under selection, that is, conditionally on $S = 1$ for a
selection variable $S$ (Bareinboim and Tian, 2015). Here the selection
depends on `W_2`. Note that `causaleffect::recover()` masks the
debugging function `utils::recover()` when the package is attached.

``` r
gr <- "W_1 -> X; W_2 -> X; X -> Y; W_2 -> S; W_1 <-> W_2; W_1 <-> Y"
recover(y = "Y", x = "X", G = gr, selection = "S")
#> [1] "\\frac{\\sum_{W_1}\\frac{P(W_1,W_2,X,Y|S = 1)}{P(X|W_1,W_2,S = 1)}}{\\sum_{W_1,Y}\\frac{P(W_1,W_2,X,Y|S = 1)}{P(X|W_1,W_2,S = 1)}}"
```

#### Verma constraints

`verma_constraints()` lists the Verma constraints of a causal diagram,
the equality constraints that are not conditional independences. In the
graph of Verma and Pearl, the c-factor of `{b, d}` summed over `b` does
not depend on `a`:

``` r
verma_constraints("a -> b; b -> c; c -> d; b <-> d")
#> [[1]]
#> [[1]]$rhs.cfactor
#> [1] "Q[\\{d\\}](c,d)"
#> 
#> [[1]]$rhs.expr
#> [1] "\\sum_{u_{1}}P(d|c,u_{1})P(u_{1})"
#> 
#> [[1]]$lhs.cfactor
#> [1] "\\sum_{b}Q[\\{b,d\\}](a,b,c,d)"
#> 
#> [[1]]$lhs.expr
#> [1] "\\sum_{b}P(d|a,b,c)P(b|a)"
#> 
#> [[1]]$vars
#> [1] "a"
```

## Related packages

- [dosearch](https://CRAN.R-project.org/package=dosearch) identifies
  causal effects from arbitrary combinations of observational and
  experimental distributions with a search over the rules of do-calculus
  and probability theory (Tikka, Hyttinen and Karvanen, 2021). It also
  handles selection bias, transportability, missing data, case-control
  designs and context-specific independences. The string syntax of the
  causal diagrams of causaleffect is that of dosearch.
- [cfid](https://CRAN.R-project.org/package=cfid) identifies
  counterfactual queries with the ID\* and IDC\* algorithms of Shpitser
  and Pearl (2007, 2008), the counterfactual counterparts of the ID and
  IDC algorithms, and builds the parallel worlds and counterfactual
  graphs automatically (Tikka, 2023).
- [R6causal](https://CRAN.R-project.org/package=R6causal) implements an
  R6 class for structural causal models (Karvanen, 2024). It defines,
  simulates and intervenes on structural causal models with missing data
  mechanisms, performs counterfactual inference by simulation, and
  checks the identifiability of queries with causaleffect, dosearch and
  cfid.

## References

Bareinboim, E., & Pearl, J. (2012). Causal inference by surrogate
experiments: z-identifiability. In *Proceedings of the 28th Conference
on Uncertainty in Artificial Intelligence* (pp. 113–120). AUAI Press.

Bareinboim, E., & Pearl, J. (2013a). A general algorithm for deciding
transportability of experimental results. *Journal of Causal Inference*,
*1*(1), 107–134. <https://doi.org/10.1515/jci-2012-0004>

Bareinboim, E., & Pearl, J. (2013b). Meta-transportability of causal
effects: A formal approach. In *Proceedings of the 16th International
Conference on Artificial Intelligence and Statistics* (pp. 135–143).

Bareinboim, E., & Pearl, J. (2014). Transportability from multiple
environments with limited experiments: Completeness results. In
*Advances in Neural Information Processing Systems 27 (NIPS 2014)*
(pp. 280–288).

Bareinboim, E., & Tian, J. (2015). Recovering causal effects from
selection bias. *Proceedings of the AAAI Conference on Artificial
Intelligence*, *29*(1). <https://doi.org/10.1609/aaai.v29i1.9679>

Karvanen, J. (2024). *R6causal: R6 class for structural causal models*.
R package version 0.8.3. <https://CRAN.R-project.org/package=R6causal>

Lodato, I., Hiranandani, S., & Iyer, A. V. (2026a). A fast and sound
algorithm to simplify summations in interventional queries expressions.
arXiv:2611.18416.

Lodato, I., Hiranandani, S., & Iyer, A. V. (2026b). On the trajectories
of the ID algorithm. arXiv:2611.25877.

Shpitser, I., & Pearl, J. (2006a). Identification of joint
interventional distributions in recursive semi-Markovian causal models.
In *Proceedings of the 21st National Conference on Artificial
Intelligence (AAAI-06)* (Vol. 2, pp. 1219–1226). AAAI Press.

Shpitser, I., & Pearl, J. (2006b). Identification of conditional
interventional distributions. In *Proceedings of the 22nd Conference on
Uncertainty in Artificial Intelligence (UAI 2006)* (pp. 437–444).

Shpitser, I., & Pearl, J. (2007). What counterfactuals can be tested. In
*Proceedings of the 23rd Conference on Uncertainty in Artificial
Intelligence (UAI 2007)* (pp. 352–359).

Shpitser, I., & Pearl, J. (2008). Complete identification methods for
the causal hierarchy. *Journal of Machine Learning Research*, *9*(64),
1941–1979.

Tian, J. (2002). *Studies in causal reasoning and learning* \[Doctoral
dissertation, University of California, Los Angeles\].

Tikka, S. (2023). Identifying counterfactual queries with the R package
cfid. *The R Journal*, *15*(2), 330–343.
<https://doi.org/10.32614/RJ-2023-053>

Tikka, S., Hyttinen, A., & Karvanen, J. (2021). Causal effect
identification from multiple incomplete data sources: A general
search-based approach. *Journal of Statistical Software*, *99*(5), 1–40.
<https://doi.org/10.18637/jss.v099.i05>

Tikka, S., & Karvanen, J. (2017a). Simplifying probabilistic expressions
in causal inference. *Journal of Machine Learning Research*, *18*(36),
1–30.

Tikka, S., & Karvanen, J. (2017b). Identifying causal effects with the R
package causaleffect. *Journal of Statistical Software*, *76*(12), 1–30.
<https://doi.org/10.18637/jss.v076.i12>

Tikka, S., & Karvanen, J. (2018). Enhancing identification of causal
effects by pruning. *Journal of Machine Learning Research*, *18*(194),
1–23.

Tikka, S., & Karvanen, J. (2019). Surrogate outcomes and
transportability. *International Journal of Approximate Reasoning*,
*108*, 21–37. <https://doi.org/10.1016/j.ijar.2019.02.007>
