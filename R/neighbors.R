# A graph built from a complete within-population search. Keep the query order,
# including nodes that lose all edges under mutual symmetrization.
.neighbor_edges <- function(rows, k, symmetrize, weighting, memory_bytes) {
  .memory(as.numeric(object.size(rows)) + nrow(rows) * 512, memory_bytes)
  q <- .ids(.column(rows, "query_cell_id"))
  target <- .ids(.column(rows, "cell_id"))
  rank <- .column(rows, "neighbor_rank")
  distance <- .column(rows, "distance")
  if (!length(q) || !is.numeric(distance) || any(!is.finite(distance) | distance < 0))
    .fail("Expected nonempty neighbor rows and finite nonnegative distances")
  nodes <- unique(q)
  i <- match(q, nodes)
  j <- match(target, nodes)
  if (anyNA(j)) .fail("Neighbor IDs must belong to the query population")
  if (!is.numeric(rank) || anyNA(rank) ||
      !identical(i, rep(seq_along(nodes), tabulate(i))) ||
      any(rank != sequence(tabulate(i))) ||
      any(diff(i) == 0L & diff(distance) < 0))
    .fail("Neighbors must be grouped in ascending rank and distance order")
  if (anyDuplicated(paste(i, j))) .fail("Duplicate directed neighbor")
  if (any(distance[i == j] != 0)) .fail("Self distances must be zero")
  other <- which(i != j)
  counts <- tabulate(i[other], nbins = length(nodes))
  if (any(counts == 0L)) .fail("Each query needs at least one other neighbor")
  if (!is.null(k) && any(counts < k))
    .fail("Insufficient other neighbors. Reduce k or request more neighbors in knn_neighbors.")
  take <- if (is.null(k)) other else other[sequence(counts) <= k]
  lo <- pmin(i[take], j[take])
  hi <- pmax(i[take], j[take])
  pair <- paste(lo, hi)
  first <- match(pair, pair)
  d <- distance[take]
  if (any(abs(d - d[first]) > 1e-12 * pmax(1, d, d[first])))
    .fail("Reciprocal neighbors disagree on distance")
  use <- first == seq_along(first)
  if (symmetrize == "mutual") use <- use & duplicated(pair, fromLast = TRUE)
  d <- d[use]
  w <- if (weighting == "binary") rep(1, length(d)) else 1 / (1 + d)
  list(nodes = data.frame(node_id = nodes),
       edges = data.frame(source = nodes[lo[use]], target = nodes[hi[use]],
                          weight = w, distance = d))
}

.graph_from_neighbors <- function(readers, writers, params, context) {
  g <- .neighbor_edges(readers$neighbors()$table, params$k, params$symmetrize,
                       params$weighting, params$memory_bytes)
  .publish_edges(g$edges, g$nodes, writers,
    list(source_column = "source", target_column = "target", node_id_column = "node_id",
         edge_attributes = c("weight", "distance"), direction = "undirected",
         memory_bytes = params$memory_bytes))
}

.communities_to_cells <- function(readers, writers, params, context) {
  rows <- readers$memberships()$table
  nodes <- .ids(.column(rows, "node_id"), unique = TRUE)
  groups <- .ids(.column(rows, "community_id"))
  cells <- as.character(context$effective_cells)
  if (!length(cells) || !setequal(nodes, cells))
    .fail("Expected one community per selected cell with exactly matching node IDs")
  readers$space()
  clusters <- scworkbench::wb_prim_cell_vector(
    stats::setNames(groups[match(cells, nodes)], cells),
    value_type = "categorical", meta = list(label = "Leiden communities"))
  writers$write_terminal_primitive("clusters", clusters)
  invisible(NULL)
}
