# A within-population embedding with 30 cells. Requires scwbRepresentation.
library(scworkbench)
wb_operation_pack_load("scwbRepresentation")
wb_operation_pack_load("scwbNetworks")
set.seed(22)
ids <- paste0("cell", 1:30)
z <- matrix(rnorm(90), nrow = 30, dimnames = list(ids, NULL))
b <- wb_init_bundle(tempfile())
wb_define_cells(b, ids)
wb_add_space(b, "latent", z)
nn <- wb_session_run_op(wb_session_new(), b, "scwbrepresentation::knn_neighbors",
  inputs = list(space = "latent", query_cells = ids, candidate_cells = ids,
    include_query = TRUE, k = 6L, backend = "rann_exact"))
g <- wb_session_run_op(nn$session, b, "scwbnetworks::graph_from_neighbors",
  inputs = list(neighbors = wb_ref_run(nn$run$run_id, "neighbors"), k = 5L))
part <- wb_session_run_op(g$session, b, "scwbnetworks::graph_communities",
  inputs = list(source = wb_ref_run(g$run$run_id, "result"), weight_attribute = "weight",
    seed = 37L, iterations = 2L, resolution = 0.8))
out <- wb_session_run_op(part$session, b, "scwbnetworks::communities_to_cells",
  inputs = list(memberships = wb_ref_run(part$run$run_id, "memberships"), space = "latent"))
print(table(out$run$outputs$clusters$value))
invisible(wb_session_discard(out$session))
wb_close_bundle(b)
