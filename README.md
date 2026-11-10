# scwbNetworks — blocked first-slice prototype

This local prototype is **not a qualified operation pack**. Accepted scworkbench
0.1.8, commit `18023cfb3f09fa610b50c8e1a91ffa7550a7a8e9`, rejects observation-table
inputs on graph operations during public manifest validation. Therefore the
required edge-table → graph → table route cannot run. No scientific runner,
composed lifecycle chain or benchmark has passed. No core changes or private
storage bypass are included. See `BLOCKER.md`.

The draft interface contains three current native R operations:

- `scwbnetworks::graph_from_edge_table`: provenance-bound ordinary observation
  edge table, explicit source/target column selectors, optional edge ID column,
  optional node table, homogeneous directed/undirected graph and import summary.
- `scwbnetworks::graph_subgraph`: induced selection with optional k-hop expansion,
  `in`/`out`/`all` traversal, preserving source order and native identities.
- `scwbnetworks::graph_connectivity_test`: summary, null statistics, sampled-node
  membership and stratum tables from an explicitly simple undirected analysis.

## Frozen scientific contract for completing the prototype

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

The intended implementation builds one igraph topology per invocation, without
a duplicate JSON graph carrier or rebuilding the full graph per permutation.
It is bounded **in-memory**, not an above-RAM algorithm. `memory_bytes` defaults
to 512 MiB and checks conservative topology/attribute and draw-membership
estimates; native output quotas additionally limit resources. Estimates are
admission checks, not a measured hard process-RSS guarantee. Large attributes or
many draws may require a larger supported budget or refusal.

igraph is imported under its GPL (>=2) license; this package uses GPL (>=3).
Algorithms use official [ego traversal](https://r.igraph.org/reference/ego.html),
[induced subgraphs](https://r.igraph.org/reference/subgraph.html) and
[components](https://r.igraph.org/reference/components.html). Qualified runtime
inspection found igraph 2.3.3; these prototype algorithms remain untested here.

`inst/examples/edge_table.R` supplies an honest owned edge table and the intended
public chain. Current core rejects registration before its runner executes.
