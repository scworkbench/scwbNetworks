# Public route. Requires the companion corrected core and this pack installed.
library(scworkbench)
wb_operation_pack_validate("scwbNetworks")
wb_operation_pack_load("scwbNetworks")
b <- wb_init_bundle(tempfile("network-example-"))
source <- list(inputs=list(wb_source_input(source_id="owned_network_example",
  role="edge_table",format="wb_primitive",scope="in_memory")))
edges <- data.frame(edge_id=c("ab","bc","ab.parallel","cc.loop"),
  source=c("a","b","a","c"),target=c("b","c","b","c"),
  confidence=c(0.9,0.8,0.7,0.6),evidence=c("owned","owned","owned","owned"))
nodes <- data.frame(node_id=c("a","b","c","isolate"),
  reviewed=c(TRUE,TRUE,FALSE,NA),rank=c(1L,2L,3L,NA_integer_))
er <- wb_import_table(b,wb_prim_obs_table(edges),"owned_edges",source,"edge_id")
nr <- wb_import_table(b,wb_prim_obs_table(nodes),"owned_nodes",source,"node_id")
a <- wb_session_run_op(wb_session_new(),b,"scwbnetworks::graph_from_edge_table",
  inputs=list(edges=er,nodes=nr,edge_id_column="edge_id",
    edge_attributes=c("confidence","evidence"),node_attributes=c("reviewed","rank")))
s <- wb_session_run_op(a$session,b,"scwbnetworks::graph_subgraph",
  inputs=list(source=wb_ref_run(a$run$run_id,"result"),node_ids=c("a","b","c")))
t <- wb_session_run_op(s$session,b,"scwbnetworks::graph_connectivity_test",
  inputs=list(source=wb_ref_run(s$run$run_id,"result"),node_ids=c("a","b"),draws=99L,seed=42L))
print(t$run$outputs$summary$table)
wb_session_discard(t$session)
wb_close_bundle(b)
