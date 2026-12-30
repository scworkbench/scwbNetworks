# Two triangles with a bridge. Keep isolated nodes in the explicit node table.
library(scworkbench)
path <- tempfile()
b <- wb_init_bundle(path)
nodes <- data.frame(node_id = LETTERS[1:6], label = rep(c("X", "Y"), each = 3),
                    score = c(1, 2, 1, 5, 6, 4))
edges <- data.frame(id = paste0("e", 1:7), source = c("A","B","C","D","E","F","C"),
                    target = c("B","C","A","E","F","D","D"))
import <- function(x, id, key) {
  source <- list(inputs = list(wb_source_input(source_id = id, role = "network",
                  format = "wb_primitive", scope = "in_memory")))
  wb_import_table(b, wb_prim_obs_table(x), id, source, key)
}
n <- import(nodes, "nodes", "node_id")
e <- import(edges, "edges", "id")
e2 <- import(head(edges, 6), "unlinked", "id")
wb_close_bundle(b)

wb <- scwbClient::scwb_open(path, packs = "scwbNetworks")
g <- wb$ops$graph_from_edge_table(edges = e, nodes = n, edge_id_column = "id")
graph <- g$result
metrics <- wb$ops$graph_node_metrics(source = graph)
part <- wb$ops$graph_subgraph(source = graph, node_ids = c("A","C"), hops = 1L)
clusters <- wb$ops$graph_communities(source = graph)
flow <- wb$ops$graph_propagate(source = graph, scores = n)
connect <- wb$ops$graph_connectivity_test(source = graph, node_ids = LETTERS[1:3])
labels <- wb$ops$graph_label_enrichment(source = graph, annotations = n)
numeric <- wb$ops$graph_numeric_autocorrelation(source = graph,
               annotations = n, variables = "score")
compare <- wb$ops$network_compare(a_nodes = n, b_nodes = n,
               a_edges = e, b_edges = e2, a_node_key = "node_id", b_node_key = "node_id",
               a_edge_key = "id", b_edge_key = "id", a_source = "source", b_source = "source",
               a_target = "target", b_target = "target", a_direction = "undirected",
               b_direction = "undirected", node_namespace = "letters", edge_namespace = "links",
               node_universe = "union")
print(compare$summary$data())
saved <- wb$keep(memberships = clusters$memberships, comparison = compare$summary)
wb$close()
