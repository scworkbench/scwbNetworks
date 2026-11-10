Historical blocker on accepted base; Dirk authorized the narrow correction on
2026-11-10. The corrected candidate has passed the real minimal public chain.
This file preserves the original diagnosis, not the current readiness status.

# Public SDK admission blocker

On accepted core `18023cfb3f09fa610b50c8e1a91ffa7550a7a8e9` / scworkbench 0.1.8:

```r
library(scworkbench)
wb_operation_pack_validate("scwbNetworks", lib.loc = "<private-library>")
# Error: Graph operations require existing graph source and terminal owners.
```

The public current declaration schema accepts an `obs_table` reference input and
native graph output, but current semantic validation in
`R/operation_pack_current.R:296` restricts every graph-route input kind to
`matrix`, `graph`, or `cell_vector`. The required `graph_from_edge_table`
observation-table input is excluded. This rejection occurs before any runner
executes; table contents, graph size and algorithm implementation cannot fix it.

A minimal registration-only pack with just the import declaration reproduces
the same rejection. Removing its graph output, leaving the same observation-table
inputs and summary output, validates successfully. The accepted core's current
`ordinary-open-graph` matrix→graph fixture also validates successfully.

The full requested route needs separately authorized SDK work and qualification,
or an explicitly revised scientific interface. Relabelling a table as a vector,
using private storage, or patching the core within this pack task is not allowed.
No such workaround has been applied.

The prototype is frozen for handoff. It requires focused algorithm tests,
public staged/promote/finalize/relocate/pack-free-read-only tests, rollback/retry,
static checks and the 20k-node benchmark after the blocker is resolved. None of
these unrun checks are represented as passing.
