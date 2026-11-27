# A small real human PPI: a DNA-repair panel and the MRN proteins

This offline example imports real IntAct/IMEx evidence, creates a native graph,
extracts a neighbourhood and runs the existing degree-matched connectivity test.
It is a worked example, not a discovery or a differential-expression analysis.

## Run

Use an installed current scworkbench and scwbNetworks with igraph >=2.3.3
and jsonlite. The tested profile dated 2026-11-26 supplies scworkbench 0.1.14,
scwbNetworks 0.2.0 and igraph 2.3.3. If your R library has only the base pack
profile, install scwbNetworks separately. Both installed drivers explicitly
activate scwbNetworks and use the bundled offline data.

With those packages on R's library path:

```sh
Rscript -e 'source(system.file("examples/real_ppi.R", package="scwbNetworks"))' real-ppi-results
```

The output directory must be empty. The driver verifies pinned file SHA-256
values before importing. It writes the native bundle, all four statistic tables,
PNG/PDF figures, layout coordinates, an exact recipient expectation and a copied
core-only `read_real_ppi.R`. Generated outputs belong outside the package.

```sh
Rscript real-ppi-results/read_real_ppi.R \
  real-ppi-results/dna-repair.bundle real-ppi-results/recipient_expected.rds
```

That recipient needs only scworkbench, not the producing pack. The qualification
also tests a fresh process with the pack and its original source-file paths
unavailable under a kernel read-only mount, with unchanged file hashes/metadata.

## The predeclared question and data

A fixed **41-protein human DNA double-strand-break sensing/repair panel** and the
three known MRN proteins were chosen before data retrieval or connectivity:
**MRE11 (P49959), RAD50 (Q92878), NBN/NBS1 (O60934)**. MRN participates in DNA-break
sensing/checkpoint signalling; see [Lee & Paull, 2004](https://pubmed.ncbi.nlm.nih.gov/15064416/).
The selection is prior biological knowledge, not an observed DE signature.
`extdata/intact_dna_repair/design.json` retains the original design.

A bounded PSI-MITAB2.7 query requested human-human protein records with both
endpoints in this panel and physical/direct-interaction types. It returned
**189 records /2.4 MB uncompressed**, completely retained in `intact.mitab.gz`.
The exact URL, retrieval time (10 November 2026), hashes, service headers and
publication identifiers are recorded. No whole-interactome download occurred.

The explicit local filter retains **183 positive evidence rows** whose endpoints
are both human proteins, whose primary accessions match the fixed panel, and
whose type is MI:0915 physical association or MI:0407 direct interaction. Six
phosphorylation-reaction rows returned by ontology-aware query matching are
excluded. Every row is accounted for in `filter_audit.tsv`. **17 retained rows
are spoke-expanded**, and **35 are marked direct interaction**. Physical
association/co-complex evidence does not establish direct binary binding.

Reviewed human UniProt mappings use exact primary gene-symbol matches. The
query matched six extra alias-only entries, which were excluded; no isoforms or
ambiguous genes were silently collapsed. UniProt release 2026_04 metadata and
raw mapping response are retained. Stable accessions are graph identities;
gene names are display attributes.

IntAct/IMEx and UniProt data are **CC BY4.0**, with attribution and source papers
in [ATTRIBUTION.md](../extdata/intact_dna_repair/ATTRIBUTION.md). Code remains GPL.
Raw records retain source interaction IDs, methods, publications, participant
species/types and expansion metadata. Row-ordinal edge IDs join normalized rows
back to this fixed raw snapshot. Repeated IDs/records are not independent
experiments and have not been counted as such.

For an optional offline normalization audit (Python >=3.9, standard library):

```sh
python3 path/to/examples/prepare_real_ppi.py \
  path/to/extdata/intact_dna_repair normalized-audit
```

The three generated TSV files must match the shipped tables byte-for-byte.
This script only processes this retained snapshot; it is not a database adapter.

## Operation chain and views

1. `wb_import_table()` retains normalized edge and node tables with SHA-bound
   local snapshot source declarations and public retrieval URIs. These are
   `external_file` snapshots, not invented public dataset accessions.
2. `graph_from_edge_table` creates an undirected native graph with all41 panel
   proteins, isolates included, and183 distinct source-row edges. Loops and
   parallel evidence remain in this source graph. Selected source evidence
   and node-label attributes are retained.
3. `graph_subgraph` extracts the fixed MRN one-hop neighbourhood: **5 proteins,
   21 evidence rows**, shown as the inset. The main overview includes the full
   41-protein panel so the eligible background stays visible. This is an
   aesthetic overview plus the originally specified neighbourhood, not a
   changed selection or a p-value search.
4. `graph_connectivity_test` uses the **parent41-protein graph**, explicit
   eligible background of all41 accessions, the fixed MRN3 selection,
   **499 draws /seed572**, default approximate log2 degree bins, and selected
   proteins remaining eligible. Its unweighted simple-undirected projection
   removes28 loop records and collapses113 parallel non-loop evidence rows,
   leaving **42 simple non-loop pairs**. All41 nodes remain eligible; seven
   have zero degree in that projection.
5. Promotion retains the required graph/statistic closure; finalization and a
   fresh core-only read verify the public native artifacts. No private storage
   access, new PPI operation, graph algorithm or core change is used.

The graph PNG/PDF labels proteins, highlights MRN, distinguishes direct-evidence
pairs from other physical associations, and marks spoke-only pairs. Pair lines
summarize evidence, not direction, interaction strength or independent replication.
All retained native endpoints are checked against the input evidence table.

## Read the result cautiously

In this snapshot the three selected MRN proteins have **one simple internal
edge, two components, and observed LCC2/3**. The graph does not manufacture the
missing MRN edges to complete a known complex. The visible MRE11–RAD50 pair and
NBN neighbourhood illustrate what this limited query/evidence policy retains,
not everything known about MRN biology. Absent edges do not prove non-interaction.

The fixed run has **47/499 null draws at least as large**, giving the inclusive
plus-one tail **(47+1)/(499+1)=0.096**, with resolution **1/500=0.002**.
All selected proteins fall in the degree1–2 bin;22 panel proteins are available
in that bin. Matching is approximate, not exact-degree matching; source degree,
strata and sampled memberships are written for inspection. No draw count,
seed, selection, background or filter was tuned after seeing this value.

This tail is **conditional/descriptive** within a handpicked repair panel,
curated database coverage and the specified evidence filters. It cannot establish
whole-interactome enrichment, new biological significance, tissue specificity,
causality or direct binding for every displayed pair. The driver independently
checks observed topology and every draw's LCC/internal-edge count with igraph.
The figures communicate the real source and the conditional reference, not a
significance claim.

## Offline propagation and communities extension

Use the same installed libraries as for the original example:

```sh
Rscript -e 'source(system.file("examples/real_ppi_methods.R", package="scwbNetworks"))' real-ppi-methods
```

This preserves the original driver and its exact499-draw example in `real-ppi-methods/original/`, then produces a separate `methods.bundle` and useful exported generic tables. The real41-protein graph is deliberately projected to its42 distinct unordered non-loop pairs, each unit strength. Original evidence row IDs/counts remain traceable attributes; repeated records are not independent confidence weights. The illustrated MRN prior assigns MRE11=1,RAD50=.5,NBN=.25 and every other node0. These are demonstration choices, not measurements, DE or a discovered signature. Propagation restart.15 preserves combined input L1 mass1.75; disconnected zero-input components remain zero. Leiden uses modularity, resolution1, seed572 and4 finite iterations; isolates are singletons. No parameter search is used.

Outputs `ppi_propagation.png/.pdf`, `ppi_communities.png/.pdf` share the original fixed node layout, include attribution/legends and disclose conditional panel/database limitations. A distinct `signed_toy.png/.pdf` demonstrates signed seeds/edges, cancellation, negative paths and a negative self-loop on an OWNED synthetic4-node graph. The toy's two negative hops through B arrive in the positive channel at C; the negative self-loop at D nearly cancels the net while both channel magnitudes remain substantial. No inhibitory signs are invented for physical PPI edges. These are diffusion and partition examples, not a disease module or causal-regulatory discovery.

The typed `prop_*`, `comm_*`, `signed_*` TSV tables and native artifacts can feed subsequent keyed table/graph operations. See [method contracts](NETWORK_METHODS.md). Fresh core-only reading:

```sh
Rscript real-ppi-methods/read_network_methods.R real-ppi-methods/methods.bundle real-ppi-methods/methods_expected.rds
```

## Historical qualification

The original example was qualified with scworkbench 0.1.8 at
`03e56c595667d25b1a877242b3d69d3fb0286571`, scwbNetworks 0.1.0 and
igraph >=2.0 in a local library for the collaborator image. These pins record
that qualification.
