# scwbNetworks — blocked first-slice prototype

This first-slice candidate requires the companion core table-to-graph correction
(`63729c89eef4245b36548eb41a7565a52d314b4d`) based on scworkbench `18023cfb3f09fa610b50c8e1a91ffa7550a7a8e9` (0.1.8).
The accepted base alone rejects table-to-graph declarations; see the historical
`BLOCKER.md`. The correction reuses existing primitive owners. Combined
qualification and independent review status are recorded in the delivery handoff.

The interface contains three current native R operations:

- `scwbnetworks::graph_from_edge_table`: provenance-bound ordinary observation
  edge table, explicit source/target column selectors, optional edge ID column,
  optional node table, homogeneous directed/undirected graph and import summary.
- `scwbnetworks::graph_subgraph`: induced selection with optional k-hop expansion (0–1000 hops),
  `in`/`out`/`all` traversal, preserving source order and native identities.
- `scwbnetworks::graph_connectivity_test`: summary, null statistics, sampled-node
  membership and stratum tables from an explicitly simple undirected analysis.

## Scientific contract

IDs are nonmissing UTF-8 strings of 1–256 bytes without control characters. They
are never trimmed or normalized. Explicit edge IDs must be unique. Repeated
edges and loops remain distinct. Without a node table, nodes follow first
encounter in interleaved source/target edge-row order. With a node table, its
unique node-ID order controls the graph, including isolates; unknown endpoints
are errors. Omitted edge IDs become `edge.000000001`, etc. Selected logical,
integer, finite double and character columns map to native typed attributes;
missing values remain null. NaN, infinity and classed/list columns are rejected.
Resource/version/citation columns are preserved only when supplied and selected.

Subgraphs support unbound homogeneous ordinary graphs. Bound, mixed and hyper
structures are explicitly rejected. Empty selections produce empty topology
with retained field declarations and graph attributes. Known seeds are retained
at hop zero; unknown seeds error unless `unknown="omit"`. Nodes and edges retain
source order, their IDs, incidence IDs/roles/ordinals and retained native scalar
attributes. Node, edge and incidence attribute entity ordinals are remapped.

Connectivity uses largest connected component size as its prespecified primary
statistic. Loops are removed and parallel edges collapsed only in the analysis
projection. Directed graphs require explicit `projection="simple_undirected"`;
mixed/hyper graphs are unsupported. No regulation or biological significance is
inferred from topology. Eligible background defaults to all graph nodes. Unknown
or ineligible selections error by default; explicit omission is reported, along
with duplicates. Duplicate IDs count once in selection. An empty selected set
has zero nodes, edges, components and LCC, with p=1.

Degree is measured on the full simple projection for both observed and null
sets, including when eligibility is restricted. Matching strata are
`floor(log2(degree + 1))`: degree 0; 1–2; 3–6; etc. Each draw takes exactly the
observed count from each stratum without replacement. Selection remains eligible
unless `exclude_selected=TRUE`. Infeasible strata error without relaxation.
Matching is by bins, not exact degrees; achieved mean-degree differences and
stratum sizes are reported. Every sampled node, its degree and stratum are
retained for independent reconstruction. Eligibility follows graph node order.

RNG is Mersenne-Twister / Inversion / Rejection with the explicit seed; caller
RNG state is restored. The inclusive upper tail uses
`(1 + sum(null_lcc >= observed_lcc)) / (draws + 1)` and never reports zero.
Low draw counts limit p-value resolution. This is a conditional graph null,
not a calibrated biological association test.

The implementation builds one igraph topology per invocation, without
a duplicate JSON graph carrier or rebuilding the full graph per permutation.
It is bounded **in-memory**, not an above-RAM algorithm. `memory_bytes` defaults
to 512 MiB (supported range 1 MiB–2 GiB) and checks conservative topology/attribute and draw-membership
estimates; native output quotas additionally limit resources. Estimates are
admission checks, not a measured hard process-RSS guarantee. Large attributes or
many draws may require a larger supported budget or refusal.

igraph is imported under its GPL (>=2) license; this package uses GPL (>=3).
Algorithms use official [ego traversal](https://r.igraph.org/reference/ego.html),
[induced subgraphs](https://r.igraph.org/reference/subgraph.html) and
[components](https://r.igraph.org/reference/components.html). Qualified runtime
inspection found igraph 2.3.3; the retained tests include native public lifecycle and independent scientific oracles.

`inst/examples/edge_table.R` supplies an honest owned edge table and the intended
public chain. Run it with the companion corrected core and this pack in a private library.


## Run locally

Install the companion core Git archive and this package into a private R library,
then activate explicitly with `wb_operation_pack_load("scwbNetworks")`. Namespace
loading alone does not register operations. For example:

```sh
R CMD INSTALL --library=/path/to/private-lib /path/to/core-archive.tar
R CMD INSTALL --library=/path/to/private-lib /path/to/scwbNetworks-archive.tar
R_LIBS_USER=/path/to/private-lib Rscript inst/examples/edge_table.R
R_LIBS_USER=/path/to/private-lib Rscript inst/examples/benchmark.R /path/to/new-results
```

The benchmark owns 20,000 synthetic nodes, 250,000 edges, 200 selected nodes and
19 null draws. It compares identical direct and registered scientific tables,
records graph construction/compute/import/promotion/finalize/reopen timings and
result sizes, and makes no production-scale or above-RAM claim. An external
process monitor supplies peak RSS in the delivery evidence. The contract tests
also use a tiny separately registered native graph fixture solely for authority
and matrix/graph positive controls.
