library(scworkbench)
fixture_lib<-tempfile("network-test-library-");dir.create(fixture_lib)
stopifnot(system2(file.path(R.home("bin"),"R"),c("CMD","INSTALL",shQuote(paste0("--library=",fixture_lib)),shQuote("fixtures/owned-graph")))==0L)
.libPaths(c(fixture_lib,.libPaths()))
wb_operation_pack_load("scwbNetworks");wb_operation_pack_load("scwbNetworkOwnedGraph")
source("scientific_helpers.R");stopifnot(test_scientific_helpers())
source("network_contracts.R")
run_network_contracts(tempfile("network-contract-"))
source("import_contracts.R");stopifnot(test_import_contracts(tempfile("import-contract-")))

source("propagation_contracts.R");stopifnot(test_propagation_science())
source("community_contracts.R");stopifnot(test_community_science())
source("method_lifecycle.R");run_method_lifecycle(tempfile("methods-contract-"))
source("node_metrics_contracts.R");run_node_metrics_contracts(tempfile("node-metrics-contract-"))

source("joint_chain_contracts.R");joint_result<-run_joint_method_chain(Sys.getenv("SCWB_NETWORKS_JOINT_ROOT",tempfile("joint-contract-")))

source("network_compare_contracts.R");stopifnot(test_network_compare_science())
