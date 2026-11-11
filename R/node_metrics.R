.node_metrics <- function(graph, params) {
  .memory(as.numeric(object.size(graph)) * 2 +
    length(graph$nodes) * 1024 + length(graph$edges) * 64, params$memory_bytes)
  weights <- .edge_numeric(graph, params$weight_attribute)
  if (any(weights < 0)) .fail("Node metric strengths must be nonnegative")

  topology <- graph$topology
  degree <- function(mode) as.integer(igraph::degree(topology, mode=mode, loops=TRUE))
  strength <- function(mode) as.double(igraph::strength(topology, mode=mode, weights=weights, loops=TRUE))
  if (graph$direction == "directed") {
    in_degree <- degree("in")
    out_degree <- degree("out")
    in_strength <- strength("in")
    out_strength <- strength("out")
    total_degree <- in_degree + out_degree
    total_strength <- in_strength + out_strength
  } else {
    total_degree <- degree("all")
    total_strength <- strength("all")
  }
  if (any(!is.finite(total_strength))) .fail("Node metric strength overflow")

  membership <- igraph::components(topology, mode="weak")$membership
  component <- sprintf("component.%06d", match(membership, unique(membership)))
  result <- data.frame(node_id=graph$nodes, degree=total_degree, strength=total_strength,
    component_id=component, isolate=total_degree == 0L, stringsAsFactors=FALSE)
  if (graph$direction == "directed") {
    result$in_degree <- in_degree
    result$out_degree <- out_degree
    result$in_strength <- in_strength
    result$out_strength <- out_strength
  }
  result
}

.graph_node_metrics <- function(readers, writers, params, context) {
  graph <- .read_graph(readers$source(), params$memory_bytes)
  .table(writers, "metrics", .node_metrics(graph, params))
  invisible(NULL)
}
