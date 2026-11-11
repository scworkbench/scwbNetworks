# Fixed-graph annotation statistics

Activate `scwbNetworks`, import an annotation table with unique node keys, and use a staged or retained ordinary graph reference. Keys are arbitrary external strings. By default every graph node must have annotations and extra keys are rejected. `missing="omit"` explicitly uses the complete-case induced graph; `node_domain` records every original node and exclusion.

```r
wb_operation_pack_load("scwbNetworks")
# graph_ref: wb_ref_artifact(graph_id, "result") or wb_ref_run(run_id, "result")
# annotation_ref: wb_import_table(...), columns node_id, label, score1, score2
labels <- wb_session_run_op(wb_session_new(), b,
  "scwbnetworks::graph_label_enrichment", inputs=list(
    source=graph_ref, annotations=annotation_ref,
    label_column="label", categories=c("A", "B", "absent"),
    draws=999L, seed=1L, memory_bytes=2147483647L))
numeric <- wb_session_run_op(labels$session, b,
  "scwbnetworks::graph_numeric_autocorrelation", inputs=list(
    source=graph_ref, annotations=annotation_ref,
    variables=c("score1", "score2"), normalization="row",
    draws=999L, seed=1L, memory_bytes=2147483647L))
kept <- wb_session_promote_current(b, numeric$session, outputs=list(
  wb_ref_run(labels$run$run_id, "summary"),
  wb_ref_run(numeric$run$run_id, "summary")))
# Each summary selection closes over all tables for its own operation.
wb_session_discard(if (is.null(kept$session)) numeric$session else kept$session)
```

Both operations accept `node_id_column`, optional `weight_attribute` (nonnegative edge strength, otherwise unit weights), optional `stratum_column` (within-stratum permutations), and `missing="error"` or `"omit"`. Strata must be supplied as nonempty character values. Numeric variables must be plain numeric; label values must be nonempty character. See the prospective contract at the package source root for exact equations, tails, numerical dispositions and resource bounds.

Label outputs are `pairs`, `node_domain`, `summary`. Undirected edges contribute once per unordered pair, directed edges to oriented pairs; loops count once and parallel records contribute separately. `observed_edges` is the unweighted count, `observed_mass` the selected strength sum. Null moments, effect and ratio concern mass. Explicit absent categories remain in the declared pair family.

Numeric outputs are `statistics`, `local_contributions`, `node_domain`, `summary`. Directed graphs and loops are rejected. Parallel strengths sum in the sparse operator. `row` standardizes each nonzero row; `raw` preserves strengths. Isolates stay in the mean, variance and n with zero lag. `local_I` uses population variance SS/n and is descriptive: no local p-values or validated hotspots. Constant variables, n<3 and zero total strength have explicit undefined statuses. Numerical overflow or nonconstant variance underflow/subnormal squared deviations fails with a useful error.

Both nulls fix the graph and permute the annotation distribution, optionally within supplied strata. Upper/lower p-values use inclusive plus-one Monte Carlo tails; the two-sided value doubles the smaller tail, capped at one. BH adjustments are separate across all declared pairs or selected variables for each tail, including undefined members in family size. Tail intervals describe finite-draw uncertainty in the underlying inclusive probability. `invariant_sampled_null` returns NA inference. These operations measure label mixing or numeric smoothness on a graph, not causal regulation or physical interactions.
