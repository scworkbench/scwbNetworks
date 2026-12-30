# Preserve parallel edges, a loop and an isolated node.
library(scworkbench)
path <- tempfile()
b <- wb_init_bundle(path)
source <- list(inputs=list(wb_source_input(source_id="owned_network_example",
  role="edge_table",format="wb_primitive",scope="in_memory")))
edges <- data.frame(edge_id=c("ab","bc","ab.parallel","cc.loop"),
  source=c("a","b","a","c"),target=c("b","c","b","c"),
  confidence=c(0.9,0.8,0.7,0.6),evidence=c("owned","owned","owned","owned"))
nodes <- data.frame(node_id=c("a","b","c","isolate"),
  reviewed=c(TRUE,TRUE,FALSE,NA),rank=c(1L,2L,3L,NA_integer_))
er <- wb_import_table(b,wb_prim_obs_table(edges),"owned_edges",source,"edge_id")
nr <- wb_import_table(b,wb_prim_obs_table(nodes),"owned_nodes",source,"node_id")
wb_close_bundle(b)
wb <- scwbClient::scwb_open(path, packs = "scwbNetworks")
graph <- wb$ops$graph_from_edge_table(edges = er, nodes = nr, edge_id_column = "edge_id",
  edge_attributes = c("confidence", "evidence"), node_attributes = c("reviewed", "rank"))
sub <- wb$ops$graph_subgraph(source = graph$result, node_ids = c("a", "b", "c"))
test <- wb$ops$graph_connectivity_test(source = sub$result, node_ids = c("a", "b"),
                                       draws = 99L, seed = 42L)
print(test$summary$data())
saved <- wb$keep(test)
wb$close()
