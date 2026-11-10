#!/usr/bin/env Rscript
args<-commandArgs(TRUE)
if(length(args)<2L)stop('Usage: Rscript read_network_methods.R BUNDLE_DIRECTORY EXPECTED_RDS')
suppressPackageStartupMessages(library(scworkbench))
proof<-readRDS(args[2]);b<-wb_open_bundle(args[1],read_only=TRUE)
for(id in names(proof$tables))stopifnot(identical(wb_art_load(b,id)$table,proof$tables[[id]]))
for(id in names(proof$graphs)){info<-wb_art_graph_info(b,id);stopifnot(identical(info[names(proof$graphs[[id]])],proof$graphs[[id]]),identical(info$source_authority$status,'verified'))}
wb_close_bundle(b);cat('CORE_ONLY_METHOD_TABLES_GRAPH_IDENTITIES_PASS\n')
