run_node_metrics_contracts <- function(root) {
  dir.create(root, recursive=TRUE)
  b <- wb_init_bundle(file.path(root, "metrics.bundle"))
  source <- list(inputs=list(wb_source_input(source_id="hand_computable_multigraph",
    role="nodes_and_edges", format="wb_primitive", scope="in_memory")))
  nodes <- data.frame(node_id=c("z", "b", "a", "c", "d", "s"))
  edges <- data.frame(edge_id=paste0("edge", 1:5), source=c("b", "b", "a", "a", "s"),
    target=c("a", "a", "a", "c", "s"), weight=c(2, 0, 3, 0, 4),
    sign=c(-1L, 1L, -1L, 1L, -1L), missing=c(2, NA, 3, 0, 4),
    overflow=c(0, 0, 1e308, 0, 0), annotation=letters[1:5])
  import <- function(x, id, key) wb_import_table(b, wb_prim_obs_table(x), id, source, key)
  nr <- import(nodes, "nodes", "node_id")
  er <- import(edges, "edges", "edge_id")
  en <- import(nodes[FALSE, , drop=FALSE], "empty_nodes", "node_id")
  ee <- import(edges[FALSE, ], "empty_edges", "edge_id")
  expected <- data.frame(node_id=nodes$node_id, degree=c(0L, 2L, 5L, 1L, 0L, 2L),
    strength=c(0, 2, 8, 0, 0, 8), component_id=sprintf("component.%06d", c(1, 2, 2, 2, 3, 4)),
    isolate=c(TRUE, FALSE, FALSE, FALSE, TRUE, FALSE))
  directed <- transform(expected, in_degree=c(0L, 0L, 3L, 1L, 0L, 1L),
    out_degree=c(0L, 2L, 2L, 0L, 0L, 1L), in_strength=c(0, 0, 5, 0, 0, 4),
    out_strength=c(0, 2, 3, 0, 0, 4))
  graph <- function(session, direction, nodes=nr, edges=er) {
    wb_session_run_op(session, b, "scwbnetworks::graph_from_edge_table", inputs=list(
      nodes=nodes, edges=edges, direction=direction, edge_id_column="edge_id",
      edge_attributes=c("weight", "sign", "missing", "overflow", "annotation")))
  }
  result_ref <- function(run) wb_ref_run(run$run$run_id, "result")
  metrics_ref <- function(run) wb_ref_run(run$run$run_id, "metrics")
  metrics <- function(session, ref, ...) wb_session_run_op(session, b,
    "scwbnetworks::graph_node_metrics", inputs=c(list(source=ref), list(...)))
  table <- function(run) run$run$outputs$metrics$table
  d <- graph(wb_session_new(), "directed")
  dm <- metrics(d$session, result_ref(d), weight_attribute="weight")
  stopifnot(identical(table(dm), directed))
  u <- graph(dm$session, "undirected")
  um <- metrics(u$session, result_ref(u), weight_attribute="weight")
  stopifnot(identical(table(um), expected))
  unit <- metrics(um$session, result_ref(u))
  stopifnot(identical(table(unit), transform(expected, strength=as.double(degree))))
  invalid <- c(absent="Missing edge attribute", sign="must be nonnegative",
    missing="missing values", overflow="strength overflow", annotation="must be numeric")
  for (name in names(invalid)) {
    err <- tryCatch(metrics(unit$session, result_ref(d), weight_attribute=name), error=identity)
    stopifnot(inherits(err, "error"), grepl(invalid[[name]], conditionMessage(err), fixed=TRUE))
  }
  read_graph <- getFromNamespace(".read_graph", "scwbNetworks")
  unsupported <- function(direction, parts) {
    counts <- setNames(integer(5), c("nodes", "edges", "incidences", "attribute_values", "attribute_fields"))
    for (part in parts) {
      if (!is.null(part) && part$component %in% names(counts)) counts[[part$component]] <- length(part$rows)
    }
    reader <- list(header=list(direction_mode=direction, component_counts=counts),
      next_part=function() {
        part <- parts[[1L]]
        parts <<- parts[-1L]
        part
      })
    tryCatch(read_graph(reader, 1048576), error=identity)
  }
  hyperedge <- list(component="edges",
    rows=list(list(edge_id="hyper", kind="hyper", direction="undirected")))
  binding <- list(component="bindings", rows=list(list()))
  stopifnot(grepl("Only homogeneous ordinary graphs", conditionMessage(unsupported("mixed", list(NULL)))),
    grepl("Only homogeneous ordinary graphs", conditionMessage(unsupported("undirected", list(hyperedge, NULL)))),
    grepl("Bound graphs unsupported", conditionMessage(unsupported("undirected", list(binding, NULL)))))
  empty <- graph(unit$session, "directed", en, ee)
  em <- metrics(empty$session, result_ref(empty))
  stopifnot(identical(table(em), directed[FALSE, ]))
  kept <- wb_session_promote_current(b, em$session,
    outputs=list(result_ref(d), result_ref(u), metrics_ref(dm), metrics_ref(um)))
  artifact <- function(run, output) {
    rows <- kept$promoted
    id <- rows$artifact_id[rows$run_id == run$run$run_id & rows$output == output]
    stopifnot(length(id) == 1L, !is.na(id))
    id
  }
  tables <- setNames(list(directed, expected), c(artifact(dm, "metrics"), artifact(um, "metrics")))
  graph_info <- function(id) wb_art_graph_info(b, id)[c("content_identity", "binding_identity", "descriptor_identity")]
  graph_ids <- c(artifact(d, "result"), artifact(u, "result"))
  graphs <- setNames(lapply(graph_ids, graph_info), graph_ids)
  for (id in names(tables)) stopifnot(identical(wb_art_load(b, id)$table, tables[[id]]))
  retained <- metrics(wb_session_new(), wb_ref_artifact(graph_ids[1], "result"), weight_attribute="weight")
  stopifnot(identical(table(retained), directed), identical(graph_info(graph_ids[1]), graphs[[1]]))
  wb_session_discard(retained$session)
  wb_session_discard(em$session)
  stopifnot(wb_finalize_recipient_bundle(b)$ready)
  wb_close_bundle(b)
  saveRDS(list(tables=tables, graphs=graphs), file.path(root, "expected.rds"))
  cat("NODE_METRICS_PUBLIC_SCIENCE_PROMOTION_AND_READBACK_PASS\n")
  invisible(TRUE)
}
