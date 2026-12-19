# Network comparison

`scwbnetworks::network_compare` consumes four provenance-bound observation tables,
`a_nodes`, `b_nodes`, `a_edges` and `b_edges`. Declare the node ID column,
edge record ID column and source/target columns for each network. All IDs must
satisfy the pack's ordinary graph ID contract. Node IDs and edge record IDs must
be unique within their respective tables, and each endpoint must appear in its
network's node table. Namespaces for nodes and edge records are explicit required
parameters. Matching IDs therefore assert correspondence in the declared
namespaces.

The operation compares edge records. Parallel edges keep their distinct record
IDs and separate membership rows. A shared edge record ID must have the same
endpoints. Directedness is required independently for A and B and must agree.
Reversing a directed edge changes its endpoints. Undirected records admit reversed
endpoint order. Self-loops remain records. Repeated edge IDs reject the input.
The operation preserves supplied edge records throughout the calculation.

Choose `node_universe="union"` to compare all supplied nodes or
`"intersection"` to compare their common nodes. Only edges with both endpoints
in the selected universe participate. The summary reports excluded record counts
for both networks. Isolates are represented by the explicit node tables.

Outputs `nodes` and `edges` report shared and unique memberships. They follow A
order, then B-only order. Shared undirected edges use A's endpoint orientation.
The summary gives intersection and union counts, A-only and B-only counts and
Jaccard for nodes and edge records separately. An empty union yields missing
Jaccard with `status="empty_universe"`. Every summary row also carries the
run-level universe, direction, namespace, field-selection and exclusion audit.

Select both `a_weight` and `b_weight` or neither. Selected strengths must be
plain finite nonnegative numeric values. Select both `a_sign` and `b_sign` or
neither. Signs must be numeric -1 or +1, separately from strength. Shared record
IDs with verified endpoint correspondence receive A-minus-B strength differences
and sign agreement. Unique records retain their available values with missing
differences/agreement. The summary reports the number of comparable shared pairs.
Inputs with invalid selected values reject even when the row would be excluded
by the chosen node universe.

The runner reads each authenticated table once. Core materializes table inputs
before the callback. The pack uses vector matching over explicit IDs.
Supply `memory_bytes` to check a conservative estimate after reading the inputs.
Omitting it leaves the pack estimate unrestricted. It computes membership and arithmetic without per-value JSON encoding.

For existing edge/node sources, use their retained references directly:

```r
comparison <- wb_session_run_op(session, bundle, "scwbnetworks::network_compare",
  inputs = list(a_nodes = nodes_a, b_nodes = nodes_b, a_edges = edges_a, b_edges = edges_b,
    a_node_key = "node_id", b_node_key = "node_id",
    a_edge_key = "edge_id", b_edge_key = "edge_id",
    a_source = "source", a_target = "target", b_source = "source", b_target = "target",
    node_namespace = "supplied_gene_ids", edge_namespace = "supplied_evidence_records",
    a_direction = "directed", b_direction = "directed", node_universe = "union",
    a_weight = "strength", b_weight = "strength", a_sign = "sign", b_sign = "sign"))
wb_session_promote_current(bundle, comparison$session,
  outputs = list(wb_ref_run(comparison$run$run_id, "summary")))
```

For native retained graphs, `graph_record_tables.R` provides a bounded public
export using `wb_art_graph_info` and `wb_art_graph_slice`. It rejects bindings,
hyperedges, incompatible direction and excessive component counts. It preserves
native node/edge IDs, incidence endpoints and selected numeric weight/sign
fields. Supply the original direction explicitly, including for an empty graph.
The graph certificate and identity triple accompany the tables. Use
`wb_import_table` with the returned source declaration and the appropriate
node/edge key. That ingestion certifies imported content and records the
attribution. Core labels upstream script derivation as unobserved. Prefer the
original staged or retained node/edge source tables when available.

```r
source(system.file("examples", "graph_record_tables.R", package = "scwbNetworks"))
export <- graph_record_tables(bundle, graph_artifact_id, "directed",
  weight_attribute = "strength", sign_attribute = "sign")
nodes <- wb_import_table(bundle, wb_prim_obs_table(export$nodes), "exported_nodes",
  export$source_identity, "node_id")
edges <- wb_import_table(bundle, wb_prim_obs_table(export$edges), "exported_edges",
  export$source_identity, "edge_id")
```

Jaccard and weight/sign agreement describe correspondence within the declared
universe. Significance and causal interpretation require separately specified
models and evidence.
