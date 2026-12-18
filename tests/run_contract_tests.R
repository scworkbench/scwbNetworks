args <- commandArgs(TRUE)
if (length(args) >= 2L) .libPaths(c(args[[1L]], .libPaths()))
if (!file.exists("scientific_helpers.R")) setwd("tests")
library(scworkbench)
fixture_lib<-tempfile("network-test-library-");dir.create(fixture_lib)
stopifnot(system2(file.path(R.home("bin"),"R"),c("CMD","INSTALL",shQuote(paste0("--library=",fixture_lib)),shQuote("fixtures/owned-graph")))==0L)
.libPaths(c(fixture_lib,.libPaths()))
wb_operation_pack_load("scwbNetworks");wb_operation_pack_load("scwbNetworkOwnedGraph")

for (script in c("scientific_helpers", "network_contracts", "import_contracts",
                 "propagation_contracts", "community_contracts", "method_lifecycle",
                 "node_metrics_contracts", "joint_chain_contracts", "network_compare_contracts",
                 "annotation_statistics_contracts", "neighbor_contracts"))
  source(paste0(script, ".R"))
cases <- list(
  test_scientific_helpers = function() stopifnot(test_scientific_helpers()),
  run_network_contracts = function() run_network_contracts(tempfile("network-contract-")),
  test_import_contracts = function() stopifnot(test_import_contracts(tempfile("import-contract-"))),
  test_propagation_science = function() stopifnot(test_propagation_science()),
  test_community_science = function() stopifnot(test_community_science()),
  run_method_lifecycle = function() run_method_lifecycle(tempfile("methods-contract-")),
  run_node_metrics_contracts = function() run_node_metrics_contracts(tempfile("node-metrics-contract-")),
  run_joint_method_chain = function() run_joint_method_chain(Sys.getenv("SCWB_NETWORKS_JOINT_ROOT", tempfile("joint-contract-"))),
  test_network_compare_science = function() stopifnot(test_network_compare_science()),
  test_label_enrichment_science = function() test_label_enrichment_science(),
  test_numeric_autocorrelation_science = function() test_numeric_autocorrelation_science(),
  test_neighbor_edges = function() stopifnot(test_neighbor_edges()),
  test_community_alignment = function() stopifnot(test_community_alignment())
)
report <- wb_operation_pack_sdk_cases(cases)
if (length(args) >= 2L) saveRDS(report, args[[2L]])
if (!isTRUE(report$qualified)) quit(status=1L)
