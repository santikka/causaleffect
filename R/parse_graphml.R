#' Read a causal diagram from a GraphML file
#'
#' @description
#' Reads a GraphML file that describes a causal diagram, for example one drawn
#' with the graph editor yEd, and converts it into an `igraph` graph in the
#' syntax used by the functions of the package. The file is parsed with the
#' XML package and read with the igraph package, which must both be
#' installed.
#'
#' `parse.graphml()` is an alias of `parse_graphml()`, kept for backward
#' compatibility.
#'
#' @details
#' With `format = "standard"`, an edge drawn with an arrow at both ends, or
#' with no arrows at all, is a bidirected edge and is replaced by two directed
#' edges with the edge attribute `description = "U"`. An edge with a single
#' arrow is a directed edge into the vertex at its arrow head, whichever way
#' the edge was drawn. With `format = "internal"`, the file must already use
#' the syntax of the package: every bidirected edge is a pair of directed
#' edges whose `description` is `"U"`, and selection variables are vertices
#' whose `description` is `"S"`.
#'
#' The vertex names are read from the node labels of the file when
#' `use.names = TRUE`, and otherwise taken from `nodes`, in the order in which
#' the nodes appear in the file. Graphical information such as the layout and
#' colors of the vertices and edges is discarded.
#'
#' @param file The path or URL of the GraphML file to read.
#' @param format A character string describing how bidirected edges are given
#'   in the file: `"standard"` (the default) or `"internal"`. See Details.
#' @param nodes A character vector of the names of the vertices, in the order
#'   of the nodes in the file. Required when `use.names = FALSE` and ignored
#'   otherwise.
#' @param use.names A logical value. If `TRUE` (the default), the names of the
#'   vertices are read from the node labels of the file.
#' @returns An `igraph` graph that describes the causal diagram, which can be
#'   used as the graph argument of the other functions of the package. An
#'   error is signalled if the XML or igraph package is not installed.
#' @author Santtu Tikka
#' @seealso [causal_effect()]
#' @examples
#' if (requireNamespace("XML", quietly = TRUE) &&
#'     requireNamespace("igraph", quietly = TRUE)) {
#'   # The graph x -> y, z -> x, z -> y with a bidirected edge between x and z
#'   # in the internal format of the package
#'   graphml <- c(
#'     '<?xml version="1.0" encoding="UTF-8"?>',
#'     '<graphml xmlns="http://graphml.graphdrawing.org/xmlns">',
#'     '  <key id="d9" for="edge" attr.name="description" attr.type="string"/>',
#'     '  <graph id="G" edgedefault="directed">',
#'     '    <node id="n0"/>',
#'     '    <node id="n1"/>',
#'     '    <node id="n2"/>',
#'     '    <edge source="n0" target="n1"/>',
#'     '    <edge source="n2" target="n0"/>',
#'     '    <edge source="n2" target="n1"/>',
#'     '    <edge source="n0" target="n2"><data key="d9">U</data></edge>',
#'     '    <edge source="n2" target="n0"><data key="d9">U</data></edge>',
#'     '  </graph>',
#'     '</graphml>'
#'   )
#'   file <- tempfile(fileext = ".graphml")
#'   writeLines(graphml, file)
#'   g <- parse_graphml(
#'     file,
#'     format = "internal",
#'     nodes = c("x", "y", "z"),
#'     use.names = FALSE
#'   )
#'   print(causal_effect("y", "x", G = g))
#'   unlink(file)
#' }
#' @export
parse_graphml <- function(file, format = c("standard", "internal"), nodes = c(), use.names = TRUE) {
  if (!is.character(file) || length(file) != 1L || is.na(file)) {
    stop("Argument 'file' must be a single file name.", call. = FALSE)
  }
  if (!grepl("^[A-Za-z][A-Za-z0-9+.-]*://", file) && !file.exists(file)) {
    stop("File '", file, "' does not exist.", call. = FALSE)
  }
  format <- match.arg(format)
  check_variables(nodes, "nodes", null = TRUE)
  check_flags(use.names = use.names)
  if (!use.names && length(nodes) == 0L) {
    stop(
      "Argument 'nodes' must give the vertex names when 'use.names = FALSE'.",
      call. = FALSE
    )
  }
  for (pkg in c("XML", "igraph")) {
    if (!requireNamespace(pkg, quietly = TRUE)) {
      stop(
        "Package '", pkg, "' is required for importing GraphML files.",
        call. = FALSE
      )
    }
  }
  switch(
    format,
    standard = parse_graphml_standard(file, nodes, use.names),
    internal = parse_graphml_internal(file, nodes, use.names)
  )
}

#' @rdname parse_graphml
#' @usage NULL
#' @export
parse.graphml <- parse_graphml


#' Read a GraphML file in the internal format
#'
#' Reads the GraphML file `file`, in which bidirected edges are already
#' represented by two directed edges with `description = "U"`, removes the
#' graphical information of the editor, and returns the graph as an `igraph`
#' object with vertex names read from the file (`use_names = TRUE`) or taken
#' from `nodes`. Called by [parse_graphml()] with `format = "internal"`.
#'
#' @noRd
parse_graphml_internal <- function(file, nodes, use_names) {
  doc <- XML::xmlParse(file, useInternalNodes = TRUE)
  top <- XML::xmlRoot(doc)
  graph <- top[["graph"]]
  if (!use_names) {
    if (XML::xmlSize(which(XML::xmlSApply(graph, XML::xmlName) == "node")) != length(nodes)) stop("Incorrect number of node names")
  }
  ns <- c(ns = "http://graphml.graphdrawing.org/xmlns")
  if (use_names) {
    node_data <- XML::getNodeSet(doc, "//ns:data[contains(@key,'d6')]/*", ns)
    for (i in seq_along(node_data)) nodes[i] <- XML::xmlValue(node_data[[i]]["NodeLabel"]$NodeLabel[1]$text)
  }
  all <- XML::getNodeSet(doc, "//*[position() > 1]", ns)
  keep <- XML::getNodeSet(doc, "//ns:edge | //ns:node | //ns:graph | //ns:key[@attr.name = 'description'] | //ns:data[contains(@key,'d9')]", ns)
  remove <- XML::getNodeSet(doc, "//ns:key[@for='port'] | //ns:key[@for='graphml'] | //ns:data[@key='d4'] | //ns:data[@key='d6']
 | //ns:data[@key='d7'] | //ns:data[@key='d8'] | //ns:data[@key='d10']" , ns)
  XML::removeNodes(union(setdiff(all, keep), remove))
  temp <- tempfile(fileext = ".graphml")
  temp_xml <- XML::saveXML(doc, file = temp)
  XML::free(doc)
  read_graphml_igraph(temp_xml, nodes)
}

#' Read a GraphML file in the standard format
#'
#' Reads the GraphML file `file` created by a graphical editor such as yEd,
#' replaces each edge drawn with an arrow at both ends or with no arrows by
#' two directed edges with `description = "U"`, points each edge with a single
#' arrow at its arrow head, removes the graphical information of the editor,
#' and returns the graph as an `igraph` object with vertex names read from the
#' file (`use_names = TRUE`) or taken from `nodes`. Called by
#' [parse_graphml()] with `format = "standard"`.
#'
#' @noRd
parse_graphml_standard <- function(file, nodes, use_names) {
  doc <- XML::xmlParse(file, useInternalNodes = TRUE)
  top <- XML::xmlRoot(doc)
  graph <- top[["graph"]]
  if (!use_names) {
    if (XML::xmlSize(which(XML::xmlSApply(graph, XML::xmlName) == "node")) != length(nodes)) stop("Incorrect number of node names")
  }
  ns <- c(ns = "http://graphml.graphdrawing.org/xmlns")
  edges <- which(XML::xmlSApply(graph, XML::xmlName) == "edge")
  remove_id <- 0
  removals <- list()
  for (i in seq_along(edges)) {
    current_edge <- graph[[edges[i]]]
    edge_attr <- XML::xmlAttrs(current_edge)
    datas <- which(XML::xmlSApply(current_edge, XML::xmlName) == "data")
    for (j in seq_along(datas)) {
      current_data <- current_edge[[datas[j]]]
      if (XML::xmlAttrs(current_data) == "d10") {
        arc <- current_data[[1]]
        arw_attr <- XML::xmlAttrs(arc[["Arrows"]])
        src <- edge_attr[["source"]]
        trgt <- edge_attr[["target"]]
        source_arrow <- !identical(arw_attr[["source"]], "none")
        target_arrow <- !identical(arw_attr[["target"]], "none")
        if (source_arrow && !target_arrow) {
          # The edge was drawn towards its source: point it at the arrow head.
          XML::addAttributes(current_edge, source = trgt, target = src)
        }
        if (source_arrow == target_arrow) {
          remove_id <- remove_id + 1
          removals[[remove_id]] <- current_edge
          e1 <- XML::newXMLNode("edge", parent = doc, attrs = c(id = "e", source = src, target = trgt),
                                XML::newXMLNode("data", attrs = c(key = "d9"), cdata = TRUE, "U" ))
          e2 <- XML::newXMLNode("edge", parent = doc, attrs = c(id = "e", source = trgt, target = src),
                                XML::newXMLNode("data", attrs = c(key = "d9"), cdata = TRUE, "U" ))
          XML::addChildren(graph, kids = list(e1, e2))
        }
      }
    }
  }
  XML::removeNodes(removals)
  if (use_names) {
    node_data <- XML::getNodeSet(doc, "//ns:data[contains(@key,'d6')]/*", ns)
    for (i in seq_along(node_data)) nodes[i] <- XML::xmlValue(node_data[[i]]["NodeLabel"]$NodeLabel[1]$text)
  }
  all <- XML::getNodeSet(doc, "//*[position() > 1]", ns)
  keep <- XML::getNodeSet(doc, "//ns:edge | //ns:node | //ns:graph | //ns:key[@attr.name = 'description'] | //ns:data[contains(@key,'d9')]", ns)
  remove <- XML::getNodeSet(doc, "//ns:key[@for='port'] | //ns:key[@for='graphml'] | //ns:data[@key='d4'] | //ns:data[@key='d6'] | //ns:data[@key='d7'] | //ns:data[@key='d8'] | //ns:data[@key='d10']" , ns)
  XML::removeNodes(union(setdiff(all, keep), remove))
  temp <- tempfile(fileext = ".graphml")
  temp_xml <- XML::saveXML(doc, file = temp)
  XML::free(doc)
  read_graphml_igraph(temp_xml, nodes)
}
