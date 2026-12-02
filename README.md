# causaleffect: an R package for causal effect identification

<!-- badges: start -->
[![Project Status: Active – The project has reached a stable, usable state and is being actively developed.](https://www.repostatus.org/badges/latest/active.svg)](https://www.repostatus.org/#active)
[![R-CMD-check](https://github.com/santikka/causaleffect/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/santikka/causaleffect/actions/workflows/R-CMD-check.yaml)
[![Codecov test coverage](https://codecov.io/gh/santikka/causaleffect/graph/badge.svg)](https://app.codecov.io/gh/santikka/causaleffect)
[![CRAN version](https://www.r-pkg.org/badges/version/causaleffect)](https://CRAN.R-project.org/package=causaleffect)
<!-- badges: end -->


Functions for identification and transportation of causal effects. 
Provides a conditional causal effect identification algorithm (IDC) by Shpitser, I. and Pearl, J. (2006) <http://ftp.cs.ucla.edu/pub/stat_ser/r329-uai.pdf>, 
an algorithm for transportability from multiple domains with limited experiments by Bareinboim, E. and Pearl, J. (2014) <http://ftp.cs.ucla.edu/pub/stat_ser/r443.pdf> 
and a selection bias recovery algorithm by Bareinboim, E. and Tian, J. (2015) <http://ftp.cs.ucla.edu/pub/stat_ser/r445.pdf>. 
All of the previously mentioned algorithms are based on a causal effect identification algorithm by Tian, J. (2002) <http://ftp.cs.ucla.edu/pub/stat_ser/r309.pdf>.

For details, see the [package vignettes at CRAN](https://cran.r-project.org/package=causaleffect) and the paper [Identifying Causal Effects with the R Package causaleffect](https://www.jstatsoft.org/article/view/v076i12).
The vignette "New features in causaleffect 1.4.0" describes the changes of version 1.4.0.

## Installation
You can install the latest release version from CRAN:
```R
install.packages("causaleffect")
```

Alternatively, you can install the latest development version by using the devtools package:
```R
install.packages("devtools")
devtools::install_github("santikka/causaleffect")
```

The development version requires R 4.2 or later and no other packages. The
graph computations use the caugi package (1.4.0 or later) if it is installed,
otherwise the igraph package if it is installed, and otherwise base R; the
results are the same in every case. The option `causaleffect.backend`
(`"auto"`, `"caugi"`, `"igraph"` or `"base"`) selects the backend explicitly.

## Graph inputs

Every function that takes a graph accepts it as a character string in the
syntax of the dosearch package, as a caugi DAG or ADMG, or as an igraph graph.
For example, these graphs describe the same front-door model:

```R
s <- "x -> m; m -> y; x <-> y"

cg <- caugi::caugi(
  from = c("x", "m", "x"), edge = c("-->", "-->", "<->"), to = c("m", "y", "y"),
  nodes = c("x", "m", "y"), class = "ADMG", simple = FALSE
)

g <- igraph::graph_from_literal(x -+ m, m -+ y, x -+ y, y -+ x,
                                simplify = FALSE)
g <- igraph::set_edge_attr(g, "description", index = 3:4, value = "U")

causaleffect::causal_effect("y", "x", G = s)
causaleffect::causal_effect("y", "x", G = cg)
causaleffect::causal_effect("y", "x", G = g)
```

In a character string, each line, or each part separated by a semicolon, is a
directed edge `X -> Y` or a bidirected edge `X <-> Y` (also `X -- Y`), and a
line with a single name adds a vertex without edges. In igraph graphs, a
bidirected edge is a pair of reciprocal edges with the edge attribute
`description = "U"`. Selection variables of selection diagrams are named by the
argument `selection` of `generalize()`, `transport()`, `meta_transport()` and
`recover()`, or, in igraph graphs, marked by the vertex attribute
`description = "S"`. Graphs returned with `steps = TRUE` have the form of the
input graph.

All vertices are treated as observed variables. For a DAG with explicit latent
vertices, project them out, for example with `caugi::latent_project()`, before
passing the graph to the package.

## Function names

From version 1.4.0, the functions use snake case names, such as
`causal_effect()` and `get_expression()`. The earlier names with dots, such as
`causal.effect()`, remain available as aliases.
