#!/usr/bin/env Rscript
# This recipient uses only core; the producer pack is neither loaded nor needed.
args<-commandArgs(TRUE)
if(length(args)<2L)stop('Usage: Rscript read_real_ppi.R BUNDLE_DIRECTORY EXPECTED_RDS')
suppressPackageStartupMessages(library(scworkbench))
proof<-readRDS(args[[2]])
b<-wb_open_bundle(args[[1]],read_only=TRUE)
full<-wb_art_graph_info(b,proof$full_id);sub<-wb_art_graph_info(b,proof$sub_id)
fields<-c('content_identity','binding_identity','descriptor_identity')
stopifnot(identical(full[fields],proof$full_identity),identical(sub[fields],proof$sub_identity),
 full$component_counts$nodes==as.character(proof$full_nodes),full$component_counts$edges==as.character(proof$full_edges),
 sub$component_counts$nodes==as.character(proof$sub_nodes),sub$component_counts$edges==as.character(proof$sub_edges),
 identical(full$source_authority$status,'verified'),identical(sub$source_authority$status,'verified'))
for(name in names(proof$statistics)) {
 row<-proof$promoted[proof$promoted$op_name=='scwbnetworks::graph_connectivity_test' & proof$promoted$output==name,]
 stopifnot(nrow(row)==1L,identical(wb_art_load(b,row$artifact_id)$table,proof$statistics[[name]]))
}
wb_close_bundle(b)
cat('CORE_ONLY_FRESH_RECIPIENT_PPI_IDENTITIES_AND_ALL_STATISTICS_PASS\n')
