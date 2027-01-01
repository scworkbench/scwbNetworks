# scwbNetworks

[Start here with scwbClient](https://github.com/scworkbench/scwbClient/blob/candidate/release-01/START-HERE.md) · Open a synthetic investigation and compare two analyses.


## Start with scwbClient

Open an existing bundle and inspect a method. The example uses its own synthetic data.

```r
wb <- scwbClient::scwb_open(path, packs = "scwbNetworks")
wb$guide("graph_from_neighbors")
wb$example("graph_from_neighbors")
wb$close()
```

## Pack reference

Native graph operations for the current R operation-pack contract.
Install the pack with compatible dependencies and activate it in each R
process with `wb$activate("scwbNetworks")`.

The interface contains eleven current native R operations.

- `scwbnetworks::graph_from_neighbors` creates a weighted union or mutual graph from a ranked neighbor table.
- `scwbnetworks::communities_to_cells` maps memberships onto a checked cell axis.

- `scwbnetworks::graph_from_edge_table`: provenance-bound ordinary observation
  edge table, explicit source/target column selectors, optional edge ID column,
  optional node table, homogeneous directed/undirected graph and import summary.
- `scwbnetworks::graph_subgraph`: induced selection with optional k-hop expansion (0–1000 hops),
  `in`/`out`/`all` traversal, preserving source order and native identities.
- `scwbnetworks::graph_connectivity_test`: summary, null statistics, sampled-node
  membership and stratum tables from an explicitly simple undirected analysis.
- `scwbnetworks::graph_propagate`: keyed continuous/binary node scores, optional
  signed seeds and explicitly signed edges, common-mass channels and residual diagnostics.
- `scwbnetworks::graph_communities`: nonnegative weighted modularity Leiden,
  explicit directed projection and stable membership/summary tables.
- `scwbnetworks::graph_node_metrics`: degree, strength, components and isolate status
  in native node order. See [node metrics](inst/examples/NODE_METRICS.md).
- `scwbnetworks::network_compare`: keyed node/edge table comparison with parallel
  edge identities and explicit alignment semantics.
- `scwbnetworks::graph_label_enrichment`: keyed categorical annotations and
  fixed-graph label-neighbourhood enrichment with an explicit permutation null.
- `scwbnetworks::graph_moran`: keyed numeric annotations with global/local
  Moran statistics and explicit graph projection, isolates and null semantics.
  See [annotation statistics](inst/examples/ANNOTATION_STATISTICS.md).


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
source order, their IDs and native scalar attributes. Endpoint indices are
remapped to the retained node order.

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

Connectivity builds one igraph topology per invocation, without
a duplicate JSON graph carrier or rebuilding the full graph per permutation.
These algorithms run in memory. By default, the pack imposes no working-memory
ceiling. To reject a job whose estimated working memory exceeds your budget,
supply `memory_bytes` explicitly, for example `memory_bytes = 536870912L` for
512 MiB. Estimates cover structures such as topology, attributes and draw
membership. Actual peak memory may differ. Native output quotas and host or
scheduler limits still apply.

igraph is imported under its GPL (>=2) license; this package uses GPL (>=3).
Algorithms use official [ego traversal](https://r.igraph.org/reference/ego.html),
[induced subgraphs](https://r.igraph.org/reference/subgraph.html) and
[components](https://r.igraph.org/reference/components.html). Qualified runtime
inspection found igraph 2.3.3; the retained tests include native public lifecycle and independent scientific oracles.

`inst/examples/edge_table.R` supplies an honest owned edge table and the intended
public chain. Run it with the source-pinned compatible core and this pack in a private library.


## Run locally

Install the companion core Git archive and this package into a private R library,
then activate explicitly with `wb$activate("scwbNetworks")`. Namespace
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

## Small real PPI example

An offline human DNA-repair example uses pinned IntAct/IMEx evidence and UniProt
accessions, the documented import, selection and connectivity operations, a known MRN selection, and a clearly
conditional null. See [the worked example](inst/examples/REAL_PPI.md). Data
attribution and CC BY 4.0 terms are separate from GPL code licensing.

## Propagation and communities

Version 0.2.0 adds `scwbnetworks::graph_propagate` (continuous/binary, signed seeds and explicit signed edges with a shared-mass two-channel walk) and `scwbnetworks::graph_communities` (nonnegative weighted modularity Leiden). See [method contracts](inst/examples/NETWORK_METHODS.md) for selectors, equations, supported graph types, diagnostics and limits. No graph topology is mutated.

The table-based `scwbnetworks::network_compare` compares aligned node and edge
records, retaining parallel-edge identities. See [the comparison contract and
native graph export recipe](inst/examples/NETWORK_COMPARE.md).

## Executable operation examples

* [networks.R](inst/examples/networks.R) — Build two connected triangles, propagate scores, test annotations and compare the graph with its bridge removed.

Each script creates a temporary bundle. The small datasets and computation
budgets demonstrate the interfaces. Choose settings appropriate to the
scientific question before analyzing real data.

After installing the pack and its dependencies, run an example from the
repository root in a fresh process.

```sh
Rscript --vanilla inst/examples/networks.R
```

The [operation index](inst/scworkbench/examples.tsv) links every operation
to its installed example. With this pack active, use
`wb$guide("scwbnetworks::graph_from_edge_table")` in scwbClient to see the call template,
argument guidance and installed script path.

## Cluster cells on a reusable graph

Read the [installed walkthrough](inst/scworkbench/guides/graph_from_neighbors.md) to build a weighted graph from a space and keep the resulting labels. For a retained space, start with `space <- wb$get(key)`.

[Complete core example](inst/examples/neighbors.R). Request k neighbors in
`knn_neighbors`. By default each cell excludes itself and the graph uses
all returned neighbors. Set a smaller graph k to truncate by rank.
Union keeps either direction, mutual requires both. Every query is a
node. Edges store distance d and weight 1/(1+d), or 1 for binary weighting.
Supply `weight_attribute = "weight"` at clustering time. Reuse the retained
graph key to vary resolution without recomputing neighbors. Cell alignment
requires a bijection between graph node IDs and the selected cell axis.

### Table contracts

Any producer may supply a `knn_neighbors` observation table with character
`query_cell_id` and `cell_id`, numeric `neighbor_rank` and numeric `distance`.
For `communities_to_cells`, supply a `network_memberships` observation table
with character `node_id` and `community_id`. Extra columns are allowed.
Tables with generic or different roles are ineligible even if the columns
look right. Rank, distance and population checks still apply at execution.

## Passing graph results to another operation

The seven graph inputs accept result collections through scwbClient. For
example, after constructing an undirected neighbor graph, pass the whole
collection to Leiden.

```r
nets <- wb$ops$scwbnetworks
g <- nets$graph_from_neighbors(neighbors = nn, k = 5L, symmetrize = "union",
                               weighting = "inverse_distance")
cl <- nets$graph_communities(source = g, weight_attribute = "weight",
                             resolution = 0.8, iterations = 2L, seed = 37L)
```

Core must verify one unbound ordinary undirected graph and rule out every
other candidate. For directed input, choose the specific graph and any required
projection explicitly. Parameters and edge weights remain subject to the
operation's own checks.

## Installed walkthroughs

Use the qualified name with `wb$guide(operation, format = "list")$walkthrough` to locate the installed copy.

- [`scwbnetworks::graph_communities`](inst/scworkbench/guides/graph_communities.md)
- [`scwbnetworks::graph_from_neighbors`](inst/scworkbench/guides/graph_from_neighbors.md)

### Native graph column checks

Ordinary directed and undirected graphs use the same immutable HDF5
columns, including empty graphs and nullable fields. Neighbor graphs pass
ordered endpoints, binary64 weights and distances directly to Leiden.
Node order, generated IDs and weighting rules remain unchanged.

With scwbRepresentation and RANN installed, run the installed
`smoke/graph-columns.R` script with a fresh directory, then run
`smoke/graph-columns.py` against that directory to check both readers.
