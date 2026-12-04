# causaleffect 1.4.1

* Fixed a rare bug in `deconstruct()`.

# causaleffect 1.4.0

* Graphs can be given as character strings in the syntax of the dosearch
  package, with one edge on each line or separated by semicolons: `X -> Y`
  for a directed edge and `X <-> Y` or `X -- Y` for a bidirected edge. A
  line with a single name adds a vertex without edges. Every function that
  takes a graph accepts strings, `caugi` DAGs and ADMGs, and `igraph` graphs
  in the syntax of earlier versions.
* The new argument `selection` of generalize(), transport(),
  meta_transport() and recover() names the selection variables of
  selection diagrams given as strings or `caugi` graphs. In `igraph` graphs,
  vertices with `description = "S"` remain selection variables.
* caugi and igraph are no longer required. Graphs are converted into an
  internal representation in base R, and the graph computations use caugi
  if it is installed and base R otherwise. The option
  `causaleffect.backend` (`"auto"`, `"caugi"`, `"base"` or `"igraph"`)
  selects the backend. The igraph backend is used only when the option
  selects it, because base R is faster than igraph for the graphs of typical
  causal models: in the timing study of the vignette, igraph took 1.5 to 2.5
  times as long as base R. The results are the same for every backend and
  every form of the input graph. All the code that operates on graphs is in
  R/graph.R.
* Graphs in the derivation steps returned with `steps = TRUE` have the form
  of the input graph: character strings, `caugi` ADMGs or `igraph` graphs.
* parse_graphml() signals an error when the XML or igraph package is not
  installed, instead of showing a message and returning `NULL`.
* New vignette "New features in causaleffect 1.4.0", which describes the
  graph interfaces, the expressions and the simplification procedure of
  this version and its performance.
* The script `scripts/new-features-timing.R`, installed with the package,
  repeats the timing study of the vignette for version 1.3.17 and for each
  backend of this version. Its location is given by
  `system.file("scripts", "new-features-timing.R", package = "causaleffect")`.
* The vignettes are now R Markdown documents built with knitr and rmarkdown
  instead of LaTeX documents built with R.rsp. The package suggests knitr and
  rmarkdown in place of R.rsp.
* causal_effect() now writes the factors that lines 6 and 7 of the ID
  algorithm (lines 9 and 10 of the pruning algorithm) form for each vertex
  with the minimal conditioning sets of Lemma 1 of Tian and Pearl (2003): the
  c-component of the vertex among the preceding vertices and the parents of
  that c-component, instead of all preceding vertices. Expressions are
  shorter, and the summation simplifier no longer has to minimize the terms
  of the algorithm.
* After a summation, the factors of the next line 6 or 7 are formed from the
  earlier factors by truncating their product, as in Lemma 4 of Tian and Pearl
  (2003), with the trivial summations carried out, instead of dividing sums of
  the whole product. Following Lodato, Hiranandani and Iyer (2026, "On the
  trajectories of the ID algorithm", arXiv:2611.25877), a factor is a
  quotient only when a summed
  vertex precedes the last vertex of its conditioning set (an entangled round),
  consecutive quotients cancel, and summations of rounds that are not
  entangled merge into one. The expressions are equal to the earlier ones but
  differ in form.
* New arguments `order_strategy` and `order` of causal_effect() select the
  topological order of the vertices. `"simplify"` (the default) changes the
  order of igraph::topo_sort(), when the ancestry test of Lodato, Hiranandani
  and Iyer (2026) allows it, so that no round is entangled and the expression
  has no quotients. `"igraph"` keeps the order of earlier versions, and
  `"user"` uses the order given in `order`.
* With `simplify = TRUE`, a quotient whose denominator is a summed product of
  terms of its numerator is simplified by removing the summations of the
  denominator and replaying the removal in the numerator (Theorem 4.1 of
  Lodato, Hiranandani and Iyer, 2026), which removes the quotient when the
  denominator loses all its summations.
* Expressions have fewer parentheses. A summation extends over the factors
  that follow it, and it is written in parentheses only when one of them
  contains one of its summation variables, as in
  \sum_{m}\left(\sum_{x}P(y|x,m)P(x)\right)P(m|x); with primes = TRUE, a
  summation over primed variables needs none. Weighted sums of transport
  formulas are in parentheses only when they are multiplied by other factors
  or summed over. A summed single term followed by a factor that contains its
  summation variable, which was written without parentheses and could be
  misread, now gets them.
* With primes = TRUE, more than three primes are written as a number in
  parentheses, as in X^{(4)} in place of four primes, and intervened
  variables are primed like the other instances of a variable.
* exclusion_restrictions() and independence_restrictions(), which were
  internal, are now exported and documented. They list the exclusion and
  independence restrictions (Pearl, 1995) that a causal diagram implies for
  the potential responses of its variables, and accept igraph and caugi
  graphs.
* Removed the unused internal functions soid(), generalize_ex(), trmz_ex(),
  simplify_trmz(), zero_children(), causal_parents(), is_prefix() and
  probability_kind().
* Faster c-component computations. For igraph graphs, used by the
  transportability, surrogate outcome and selection bias algorithms, the
  c-components are found from the reciprocal edges instead of a dense
  adjacency matrix, which made transport() about twice as fast in random
  tests. The identification and transportability algorithms no longer compute
  c-components whose result is known by construction, which saved a third of
  the computations. The results are unchanged.
* Functions now have snake case names: causal_effect(), get_expression(),
  meta_transport(), parse_graphml(), surrogate_outcome(), verma_constraints()
  and aux_effect(). The earlier names with dots, such as causal.effect(),
  remain available as aliases. Internal functions, variables and R source
  files were renamed in the same way. Argument names such as `use.names` and
  the element names of returned lists, such as those of the derivation steps
  and of verma_constraints(), are unchanged.
* The `simp` argument of causal_effect() is renamed to `simplify`. Calls that
  use `simp` still work through partial argument matching.
* Removed the `simp` argument of generalize(), transport(), meta_transport(),
  aux_effect() and recover(), which had no effect.
* transport() and meta_transport() now return the same values as
  causal_effect() for effects that are not transportable when
  `stop_on_nonid = FALSE`: with `steps = TRUE`, the list of derivation steps
  is returned instead of an empty string.
* aux_effect() now signals the error "Not identifiable." instead of
  "Not transportable." for effects that are not identifiable.
* aux_effect() now returns the same values as causal_effect() for effects
  that are not identifiable when `stop_on_nonid = FALSE`: with
  `steps = TRUE`, `P` is an empty `probability` object instead of an empty
  string, and with `expr = FALSE`, the value is `NULL` instead of an empty
  `probability` object.
* The exported functions now check their arguments and give informative
  errors for invalid input:
  * Sets of variables must be character vectors of distinct variable names
    that are present in the graph, and `y` must contain at least one
    variable. The sets `y` and `x` must be disjoint (and `z` from both in
    causal_effect()).
  * Logical arguments such as `expr` and `steps` must be `TRUE` or `FALSE`.
  * igraph graphs must be directed, with unique vertex names, no self-loops,
    no directed cycles, and bidirected edges given as reciprocal pairs of
    edges with description "U".
  * In generalize(), transport() and meta_transport(), selection variables
    cannot have incoming edges and cannot be part of the query or of the
    experiments, and the selection diagrams must share the variables of the
    causal diagram. In recover(), the selection variable cannot have
    children.
  * surrogate_outcome() requires a nonempty list of experiments, each with
    disjoint, nonempty sets `Z` and `W`. Earlier, an empty list caused an
    obscure error.
  * get_expression() requires an object of class "probability", and
    parse_graphml() requires `nodes` when `use.names = FALSE`.
* With `prune = TRUE`, the derivation steps of a non-identifiable effect now
  record the c-component of the hedge in `s`, as the ID algorithm does,
  instead of the whole vertex set.
* Separation is tested as m-separation in the graph with its bidirected
  edges in conditional identification and simplification, instead of as
  d-separation in a graph with explicit latent vertices.
* Require R >= 4.2. caugi (>= 1.4.0) and igraph are suggested.
* The package no longer uses deprecated igraph functions, and every call of
  an igraph function names its optional arguments, which the development
  version of igraph (3.0) deprecates passing by position.
* Fixed the default simplification procedure (simplify = TRUE) adding the
  terms that are irrelevant to a summation a second time when the
  cancellation of inserted variables failed, which gave incorrect expressions,
  and stopping with an error when a summed variable was the head of no term.
* Fixed the default simplification procedure (simplify = TRUE) leaving a
  summed variable in the conditioning set of a term that it moved out of the
  summation as irrelevant, so that the variable was left in the result, for
  example P(v3|v4,v1)P(v5|v1,v3) instead of P(v3|v1)P(v5|v1,v3). The values
  were correct.
* Fixed simplification stopping with an error or dropping factors when a
  factor of a product cancelled to one, and dropping a single term summed
  over a variable other than its own.
* Fixed recover() comparing the sets of the Identify procedure by their order,
  which could report a recoverable effect as not recoverable, and missing
  cancellations between the c-factors that it computes.
* meta_transport() now respects `primes`, which it ignored.
* surrogate_outcome() now writes each experimental term with all the
  variables intervened on in the experiment that it comes from, for example
  P_{v1,v3}(v2) instead of P_{v1}(v2) for the experiment do(v1, v3), when the
  rules of do-calculus show that the two are equal. The surrogate outcomes of
  a term are taken from that experiment.
* generalize(), transport(), meta_transport(), aux_effect() and
  surrogate_outcome() now write the factors of a c-component with the minimal
  conditioning sets of Lemma 1 of Tian and Pearl (2003), as causal_effect()
  does. Terms no longer condition on the variables that line 3 of the
  algorithms adds to the interventions: for the effect of v2 on v3 in the
  chain v1 -> v2 -> v3, transport() gives P^*(v3|v2) instead of
  P^*(v3|v1,v2).
* The experimental terms of the transport formulas of generalize(),
  transport(), meta_transport() and aux_effect() are reduced by rules 1 and 3
  of do-calculus to the conditioning variables and interventions that they
  depend on, so that a formula uses the smallest experiments, for example
  P_{v3}(v4) instead of P_{v2,v3}(v4) or P_{v3}(v4|v2).
* The derivation steps of the pruning algorithm now record in `vi` every
  vertex projected out at line 5, instead of the last vertex examined.
* In the derivation steps of recover(), the ancestors of the selection
  variable are now recorded in `an.s` instead of the misspelled `and.s`.
* Fixed an undefined index in the single-vertex branch of line 8 of the
  transportability algorithms.
* Fixed two errors of simplification (simplify = TRUE) that could give
  incorrect expressions: a factor was dropped when the other factors of a
  summed product were moved out of the summation and the factor left was a
  quotient or a single term, and a quotient that reduced to its numerator could
  lose its summation.
* Fixed simplification (simplify = TRUE) dropping summations and denominators
  when a denominator was a single term, which could give incorrect expressions.
* Fixed pruning (prune = TRUE) removing only part of a set of redundant
  variables that contained variables of the query, which could give incorrect
  expressions.
* Fixed generalize(), transport(), meta_transport(), aux_effect() and
  surrogate_outcome() returning incorrect expressions for graphs that had
  edge attributes (such as "weight") but no 'description' attribute. Graphs
  without edges no longer produce a warning.
* Fixed generalize(), transport(), meta_transport(), aux_effect() and
  surrogate_outcome() dropping the factor of the first vertex of a graph when
  they formed the factors of a c-component from the factorization of an
  earlier line of the algorithm, which gave incorrect expressions for some
  graphs. For example, the formula for the effect of v5 on v6 in the graph
  v1 -> v4, v2 -> v5, v4 -> v6, v5 -> v6, v1 <-> v2, v1 <-> v6, v2 <-> v4
  lacked the factor P(v1).
* Fixed verma_constraints() treating observed parents as latent variables in
  the right-hand side expressions of the constraints.
* Fixed parse_graphml() reversing an edge whose only arrow is at its source
  end, that is, an edge drawn towards its source in yEd. With
  `format = "standard"`, such an edge now points at its arrow head.
* causal_effect(simplify = TRUE) now uses a new summation simplifier, based
  on Algorithms 1-5 of Lodato, Hiranandani and Iyer (2026, arXiv:2611.18416).
  Each step uses a fixed number of separation tests instead of a search over
  subsets, and the conditioning sets of all terms are minimized. The
  procedure of Tikka and Karvanen (2017), the default of earlier versions, is
  selected with options(causaleffect.simplify = "tk"). A summation over terms
  that form a chain-rule factorization, such as the terms that the
  simplification of a quotient sets aside, is also removed. In random tests
  the new simplifier removed every summation that the earlier one removed,
  and more in some conditional effects, and it was about twice as fast on
  graphs with seven vertices. Simplified expressions can differ in form from
  those of earlier versions.
* Added tests that check identified expressions and transport formulas
  numerically against the interventional distributions of random structural
  causal models, and tests for verma_constraints(). parse_graphml() is tested
  on GraphML files drawn with yEd, including the example file of the
  vignette.
* The documentation is now written as roxygen2 comments (with markdown) in the
  R source files, and the Rd files and NAMESPACE are generated by roxygen2.
* The help pages of the exported functions describe their arguments, return
  values and algorithms in more detail, and parse_graphml() and
  verma_constraints() now have examples. Every internal function has a short
  description in the source code.

# causaleffect 1.3.17

* Incorporated tests and improved documentation by @hmhummel and @djinnome
* Replaced deprecated igraph functions

# causaleffect 1.3.16

* Fix reported hedge structure nodes in the non-identifiable case.

# causaleffect 1.3.15

* Replaced deprecated igraph edge indexing to avoid future warnings.

# causaleffect 1.3.14

* Fixed a rare issue when using pruning.
* Fixed issue with d-separation for large graphs.

# causaleffect 1.3.13

* Fixed an incorrect graph definition in the IDC algorithm.

# causaleffect 1.3.12

* The package no longer depends on the 'ggm' package.
* The package no longer requires the 'XML' package, now suggests instead.

# causaleffect 1.3.11

* Fixed inconsistency with function arguments when computing causal effects with surrogate experiments using 'aux.effect'.
* Fixed a rare issue with simplification.

# causaleffect 1.3.10

* Fixed a bug with simplification.

# causaleffect 1.3.9

* Added a new parameter 'stop_on_nonid' to all identifiability algorithms. Value 'TRUE' mimics old functionality, where an error is produced when a non-identifiable effect is discovered. Value 'FALSE' continues the recursion.
* Fixed a bug in the recoverability algorithm.
* Fixed a bug in the transportability algorithm.
* Fixed a bug related to identification using surrogate outcomes.

# causaleffect 1.3.8

* Added a new function 'surrogate.outcome' to compute causal effects using surrogate outcomes.

# causaleffect 1.3.7

* Fixed an issue with simplification introduced in version 1.3.6.

# causaleffect 1.3.6

* Fixed a bug regarding graphs where zero edges had the 'description' attribute.
* Fixed a bug when attempting to simplify conditional causal effects.

# causaleffect 1.3.5

* Added a new identification algorithm. This can be enabled via the new 'prune' argument in the 'causal.effect' function. Examples on usage can be found in the documentation for the 'causal.effect' function.

# causaleffect 1.3.4

* Updated vignettes.
* Fixed an issue with identification.
* Fixed an issue with simplification where expressions were not being simplified even when it was feasible.

# causaleffect 1.3.3

* Updated citation.
* Disabled causal effect simplification by default.

# causaleffect 1.3.2

* Added a new parameter called 'primes' which can be used to separate summation variables from other variables in the expressions.
* Added a new function to derive Verma constraints.
* Cleaner output for aux.effect and transport functions.

# causaleffect 1.3.1

* Fixed some bugs in identification and transportability derivations.

# causaleffect 1.3.0

* Now implements a transportability algorithm from multiple domains with limited experiments. This function replaces the following functions: 'aux.effect', 'transport' and 'meta.transport'. These functions can still be called and they serve as wrappers for the new function 'generalize'.
* Now implements a selection bias recovery algorithm in the function 'recover'.
* Added vignette for the simplification procedure.
* Fixed several bugs related to the simplification procedure.

# causaleffect 1.2.4

* Fixed an issue regarding the simplification of conditional causal effects.

# causaleffect 1.2.3

* Fixed an issue in the simplification procedure.

# causaleffect 1.2.2

* Added package vignette. Updated the simplification procedure to handle more situations.

# causaleffect 1.2.1

* Revised the simplification algorithm. The structure of the graph is now utilized.

# causaleffect 1.2.0

* Major revision which adds more algorithms for causal inference.

# causaleffect 1.1.3

* Fixed an error related to function definitions.
* Fixed compatibility with igraph package version 1.0.1.

# causaleffect 1.1.1

* Fixed an issue that caused the results of some conditional causal effects to be erroneous.

# causaleffect 1.1.0

* Added functionality to identify conditional causal effects.
