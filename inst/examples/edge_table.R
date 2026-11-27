# Rscript --vanilla edge_table.R [new-output-root] [pack-library]
library(scworkbench)

edge_table <- function(root = tempfile("network-example-"), lib.loc = NULL) {
  wb_operation_pack_load("scwbNetworks", lib.loc = lib.loc)
  stopifnot(!file.exists(root))
  b <- wb_init_bundle(root)
  session <- wb_session_new()
  on.exit({
    if (!is.null(session)) wb_session_discard(session)
    wb_close_bundle(b)
  })

  source <- list(inputs = list(wb_source_input(source_id = "owned_network_example",
    role = "edge_table", format = "wb_primitive", scope = "in_memory")))
  edges <- data.frame(edge_id = c("ab", "bc", "ab.parallel", "cc.loop"),
    source = c("a", "b", "a", "c"), target = c("b", "c", "b", "c"),
    confidence = c(0.9, 0.8, 0.7, 0.6), evidence = "owned")
  nodes <- data.frame(node_id = c("a", "b", "c", "isolate"),
    reviewed = c(TRUE, TRUE, FALSE, NA), rank = c(1L, 2L, 3L, NA_integer_))
  er <- wb_import_table(b, wb_prim_obs_table(edges), "owned_edges", source, "edge_id")
  nr <- wb_import_table(b, wb_prim_obs_table(nodes), "owned_nodes", source, "node_id")

  imported <- wb_session_run_op(session, b, "scwbnetworks::graph_from_edge_table",
    inputs = list(edges = er, nodes = nr, edge_id_column = "edge_id",
      edge_attributes = c("confidence", "evidence"), node_attributes = c("reviewed", "rank")))
  session <- imported$session
  subgraph <- wb_session_run_op(session, b, "scwbnetworks::graph_subgraph",
    inputs = list(source = wb_ref_run(imported$run$run_id, "result"),
      node_ids = c("a", "b", "c")))
  session <- subgraph$session

  test_inputs <- list(node_ids = c("a", "b"), draws = 99L, seed = 42L)
  staged <- wb_session_run_op(session, b, "scwbnetworks::graph_connectivity_test",
    inputs = c(list(source = wb_ref_run(subgraph$run$run_id, "result")), test_inputs))
  session <- staged$session
  expected <- staged$run$outputs$summary$table
  retained <- wb_session_promote_current(b, session,
    outputs = list(wb_ref_run(subgraph$run$run_id, "result")))
  kept <- subset(retained$promoted, run_id == subgraph$run$run_id & output == "result")
  stopifnot(nrow(kept) == 1L, identical(kept$status, "ok"))
  graph_id <- kept$artifact_id[[1L]]
  wb_session_discard(session)
  session <- wb_session_new()

  records <- wb_art_graph_slice(b, graph_id, "nodes")
  stopifnot(identical(vapply(records, `[[`, character(1), "node_id"), c("a", "b", "c")))
  fresh <- wb_session_run_op(session, b, "scwbnetworks::graph_connectivity_test",
    inputs = c(list(source = wb_ref_artifact(graph_id, "result")), test_inputs))
  session <- fresh$session
  stopifnot(identical(fresh$run$outputs$summary$table, expected))
  print(expected)
  invisible(graph_id)
}

args <- commandArgs(TRUE)
edge_table_result <- edge_table(
  if (length(args)) args[[1L]] else tempfile("network-example-"),
  if (length(args) > 1L) args[[2L]] else NULL)
cat("SDK_INSTALLED_GRAPH_STAGED_AND_RETAINED_OK\n")
