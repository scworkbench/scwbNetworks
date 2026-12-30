# Build and reuse a graph

With scwbRepresentation and scwbNetworks active, start from a space
reference `space` with more than 16 cells. For example, use the fitted
PCA space. Choose the dimensions and settings for your question.

```r
nn <- wb$ops$knn_neighbors(space = space, k = 15L, backend = "rann_exact")
g <- wb$ops$graph_from_neighbors(neighbors = nn, symmetrize = "union",
                                  weighting = "inverse_distance")
cl <- wb$ops$graph_communities(source = g, weight_attribute = "weight",
                                resolution = 0.8, iterations = 2L, seed = 37L)
groups <- wb$ops$communities_to_cells(memberships = cl, space = space)$clusters
saved <- wb$keep(nn, graph = g$result, import_summary = g$import_summary, cl, groups = groups)
saveRDS(wb$keys(saved), "cluster-keys.rds")
wb$export(saved$graph, "edges.tsv.gz")
```

Keep the neighbor table, graph import summary and whole community result alongside the graph
and cell labels. This preserves the memberships and summaries for later review.
Use `wb$plan_keep(nn, graph = g$result, import_summary = g$import_summary, cl, groups = groups)` before saving
to check the selection.

Use `source = g` for this ordinary undirected graph without bindings. For a directed graph, select `source = g$result` explicitly and check the operation's projection requirements. Choose the weight attribute and resolution deliberately.

Omit graph `k` to use all supplied neighbors or specify a smaller limit. For another resolution,
supply `saved$graph` as `source` and keep the weight choice fixed. Record
the retained keys. In a new client on the same bundle use
`saved <- wb$reopen(readRDS("cluster-keys.rds"))`. A saved reference belongs
to its original client. The graph export includes both endpoint IDs, edge
ID, direction and recorded weights and distances. Isolated nodes remain
in the bundle.

The example uses 15 non-self neighbors. Inspect the graph before interpreting node IDs as cells. Use `saved$graph$nodes()` and `saved$graph$bindings()` after retention.
