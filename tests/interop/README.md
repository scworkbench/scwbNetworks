# Network table interoperability

Use a clean R library with core supporting table contracts and
`wb_client_compatibility`, the representation pack, and network pack installed.
From the network pack root, run these steps.

```sh
R CMD INSTALL tests/fixtures/table-source
dir=$(mktemp -d)
Rscript tests/interop/table_contracts.R stage "$dir/bundle" preflight
Rscript tests/interop/table_contracts.R read "$dir/bundle" preflight
```

Omit the last argument to isolate runtime checks on a core without the
preflight API. Use a fresh directory for each pair. The first process
creates a synthetic 12-cell space and keeps table references. The second
process reopens the bundle, repeats eligibility and admission checks and
compares labels. The alternate fixture uses Euclidean distances computed
directly in R and an extra column. Its summary is a synthetic table with
the PeakVI summary role. No PeakVI training or biological data is required.
