# Build and reuse a graph

With scwbRepresentation and scwbNetworks active, start from a space
reference `space` with more than 16 cells. For example, use the fitted
PCA space. Choose the dimensions and settings for your question.

```r
ids <- space$cells()
nets <- wb$ops$scwbnetworks
nn <- wb$ops$scwbrepresentation$knn_neighbors(space = space,
  query_cells = ids, candidate_cells = ids, k = 16L,
  include_query = TRUE, backend = "rann_exact")
g <- nets$graph_from_neighbors(neighbors = nn, k = 15L,
  symmetrize = "union", weighting = "inverse_distance")
cl <- nets$graph_communities(source = g, weight_attribute = "weight",
  resolution = 0.8, iterations = 2L, seed = 37L)
groups <- nets$communities_to_cells(memberships = cl,
                                     space = space)$clusters
plan <- wb$plan_keep(graph = g$result, groups = groups)
print(plan[!plan$selected, c("operation", "output", "key")])
extra <- plan$key[plan$output %in% c("memberships", "communities", "run_summary")]
saved <- wb$keep(graph = g$result, groups = groups, .include = extra)
saveRDS(wb$keys(saved), "cluster-keys.rds")
wb$export(saved$graph, "edges.tsv.gz")
```

Use `source = g` for this ordinary undirected graph without bindings. For a directed graph, select `source = g$result` explicitly and check the operation's projection requirements. Choose the weight attribute and resolution deliberately.

The extra candidate allows removal of self matches. For another resolution,
supply `saved$graph` as `source` and keep the weight choice fixed. Record
the retained keys. In a new client on the same bundle use
`saved <- wb$reopen(readRDS("cluster-keys.rds"))`. A saved reference belongs
to its original client. The graph export includes both endpoint IDs, edge
ID, direction and recorded weights and distances. Isolated nodes remain
in the bundle.

The example uses 15 non-self neighbors. Inspect the graph before interpreting node IDs as cells. Use `saved$graph$nodes()` and `saved$graph$bindings()` after retention.
