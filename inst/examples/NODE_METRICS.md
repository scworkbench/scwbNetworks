# Node metrics

`scwbnetworks::graph_node_metrics` accepts a completed staged or retained homogeneous ordinary graph with no axis binding. It returns the typed generic `metrics` table with one row per `node_id` in native graph order. The core graph reader rejects mixed-direction graphs, hyperedges and graph bindings. The source topology is preserved.

The default `weight_attribute=NULL` assigns each edge unit strength. An explicit weight attribute must contain a finite, nonmissing, nonnegative numeric strength for every edge. Selected int64 values follow the pack's exact binary64 range guard. Sign attributes remain separate from strength. A missing field, null selected value, negative weight or overflowing vertex sum fails explicitly.

Parallel edges each count toward degree and strength. A loop counts twice in undirected degree and strength. On directed graphs a loop counts once each for incoming and outgoing metrics. The directed table adds `in_degree`, `out_degree`, `in_strength` and `out_strength`. The total columns add those two directions.

Zero-weight edges contribute to degree and connected components and contribute zero strength. Isolates are vertices with degree zero and receive their own component. Components are weak on directed graphs and ordinary connected components on undirected graphs, using all edges. Labels follow the first node in each component in source order. Empty graphs produce a typed empty table. Supply `memory_bytes` only if you want to limit estimated memory for materialisation.

For a completed graph run, use the public operation interface:

```r
metrics <- wb_session_run_op(session, bundle, "scwbnetworks::graph_node_metrics",
  inputs = list(source = wb_ref_run(graph_run_id, "result"), weight_attribute = "strength"))
wb_session_promote_current(bundle, metrics$session, outputs = list(wb_ref_run(metrics$run$run_id, "metrics")))
```

The qualified environment uses igraph 2.3.3. [Degree](https://r.igraph.org/reference/degree.html) · [Strength](https://r.igraph.org/reference/strength.html) · [Components](https://r.igraph.org/reference/components.html)
