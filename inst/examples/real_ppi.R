#!/usr/bin/env Rscript
# Offline IntAct example. Requires exact qualified local core03e56c5 (not the
# older core in the collaborator SIF) and this installed example pack.
args <- commandArgs(TRUE)
if (!length(args)) stop('Usage: Rscript real_ppi.R OUTPUT_DIRECTORY [DATA_DIRECTORY]')
suppressPackageStartupMessages(library(scworkbench))
stopifnot(requireNamespace('igraph',quietly=TRUE),requireNamespace('jsonlite',quietly=TRUE))
wb_operation_pack_load('scwbNetworks')
root <- normalizePath(args[[1]],mustWork=FALSE)
if(dir.exists(root) && length(list.files(root,all.files=TRUE,no..=TRUE))) stop('Output directory must be empty')
dir.create(root,recursive=TRUE,showWarnings=FALSE)
data <- if(length(args)>1L) normalizePath(args[[2]],mustWork=TRUE) else system.file('extdata/intact_dna_repair',package='scwbNetworks')
stopifnot(nzchar(data))
meta <- jsonlite::read_json(file.path(data,'provenance.json'))
for(name in names(meta$sha256))stopifnot(identical(wb_source_sha256(file.path(data,name)),meta$sha256[[name]]))
node <- read.delim(file.path(data,'nodes.tsv'),stringsAsFactors=FALSE,check.names=FALSE,colClasses='character')
edge <- read.delim(file.path(data,'edges.tsv'),stringsAsFactors=FALSE,check.names=FALSE,colClasses='character')
node$taxid<-as.integer(node$taxid);node$selected_mrn<-node$selected_mrn=='True'
edge$evidence_row<-as.integer(edge$evidence_row)
edge$spoke_expanded<-edge$spoke_expanded=='True';edge$direct_interaction<-edge$direct_interaction=='True'
selected <- node$node_id[node$selected_mrn]
stopifnot(nrow(node)==41L,nrow(edge)==183L,length(selected)==3L,!anyDuplicated(node$node_id),!anyDuplicated(edge$edge_id),all(edge$source %in% node$node_id),all(edge$target %in% node$node_id))
phase<-function(x)writeLines(x,file.path(root,'PHASE'))
b <- wb_init_bundle(file.path(root,'dna-repair.bundle'))
source <- list(inputs=list(
 wb_source_input(path=file.path(data,'edges.tsv'),source_id='intact_fixed_dna_repair_panel',role='edge_table',format='tsv',scope='external_file',uri=meta$requests[[2]]$url),
 wb_source_input(path=file.path(data,'nodes.tsv'),source_id='uniprot_fixed_dna_repair_panel',role='node_table',format='tsv',scope='external_file',uri=meta$mapping$url),
 wb_source_input(path=file.path(data,'intact.mitab.gz'),source_id='intact_psicquic_snapshot',role='interaction_evidence',format='PSI-MITAB-2.7+gzip',scope='external_file',uri=meta$requests[[2]]$url),
 wb_source_input(path=file.path(data,'uniprot-query.tsv'),source_id='uniprot_reviewed_human_mapping',role='identifier_mapping',format='tsv',scope='external_file',uri=meta$mapping$url)))
phase('source_tables')
er <- wb_import_table(b,wb_prim_obs_table(edge),'intact_evidence',source,'edge_id')
nr <- wb_import_table(b,wb_prim_obs_table(node),'repair_panel',source,'node_id')
phase('graph_import')
a <- wb_session_run_op(wb_session_new(),b,'scwbnetworks::graph_from_edge_table',inputs=list(edges=er,nodes=nr,edge_id_column='edge_id',node_attributes=c('symbol','selected_mrn'),edge_attributes=c('intact_id','pubmed_ids','interaction_type','spoke_expanded','direct_interaction'),memory_bytes=67108864))
phase('mrn_neighbourhood')
s <- wb_session_run_op(a$session,b,'scwbnetworks::graph_subgraph',inputs=list(source=wb_ref_run(a$run$run_id,'result'),node_ids=selected,hops=1L,mode='all',memory_bytes=67108864))
phase('conditional_connectivity')
t <- wb_session_run_op(s$session,b,'scwbnetworks::graph_connectivity_test',inputs=list(source=wb_ref_run(a$run$run_id,'result'),node_ids=selected,background_ids=node$node_id,draws=499L,seed=572L,exclude_selected=FALSE,projection='undirected_only',memory_bytes=67108864))
stat <- lapply(t$run$outputs,`[[`,'table')
# Independent topology/null arithmetic uses the retained literal evidence table.
g <- igraph::graph_from_data_frame(edge[c('source','target')],directed=FALSE,vertices=node['node_id'])
simple <- igraph::simplify(g,remove.multiple=TRUE,remove.loops=TRUE)
obs <- igraph::induced_subgraph(simple,selected)
lcc <- function(graph)if(igraph::vcount(graph))max(igraph::components(graph)$csize) else 0L
stopifnot(stat$summary$eligible==41L,stat$summary$input_edges==183L,stat$summary$simple_edges==igraph::ecount(simple),stat$summary$largest_component==lcc(obs),stat$summary$internal_edges==igraph::ecount(obs))
for(i in seq_len(499L)) {
 ids <- stat$null_membership$node_id[stat$null_membership$draw_id==i]
 stopifnot(length(ids)==3L,!anyDuplicated(ids),all(ids %in% node$node_id))
 z <- igraph::induced_subgraph(simple,ids)
 stopifnot(stat$null_stats$largest_component[i]==lcc(z),stat$null_stats$internal_edges[i]==igraph::ecount(z))
}
stopifnot(stat$summary$empirical_p==(1+sum(stat$null_stats$largest_component>=lcc(obs)))/500)
phase('promotion')
kept <- wb_session_promote_current(b,t$session,outputs=list(wb_ref_run(a$run$run_id,'result'),wb_ref_run(s$run$run_id,'result'),wb_ref_run(t$run$run_id,'summary')))
id <- function(run,name)kept$promoted$artifact_id[kept$promoted$run_id==run & kept$promoted$output==name]
full_id <- id(a$run$run_id,'result');sub_id<-id(s$run$run_id,'result')
# Public native graph records, never direct database/storage access.
records <- function(artifact,component) {
 result<-list();offset<-0L
 repeat {part<-wb_art_graph_slice(b,artifact,component,offset=as.character(offset),limit=512L);if(!length(part))break;result<-c(result,part);offset<-offset+length(part)}
 result
}
full_nodes<-records(full_id,'nodes');full_edges<-records(full_id,'edges')
sub_nodes<-records(sub_id,'nodes');sub_edges<-records(sub_id,'edges')
incidences<-records(full_id,'incidences')
by_edge<-split(incidences,vapply(incidences,`[[`,'','edge_id'))
for(i in seq_len(nrow(edge))){part<-by_edge[[edge$edge_id[i]]];part<-part[order(vapply(part,function(r)as.numeric(r$ordinal),numeric(1)))];stopifnot(identical(vapply(part,`[[`,'','node_id'),c(edge$source[i],edge$target[i])))}
expect <- sort(unique(unlist(igraph::ego(simple,order=1L,nodes=selected),use.names=FALSE)))
stopifnot(identical(vapply(full_nodes,`[[`,'','node_id'),node$node_id),identical(vapply(full_edges,`[[`,'','edge_id'),edge$edge_id),setequal(vapply(sub_nodes,`[[`,'','node_id'),igraph::V(simple)$name[expect]))
for(name in names(stat))stopifnot(identical(wb_art_load(b,id(t$run$run_id,name))$table,stat[[name]]))
full_info<-wb_art_graph_info(b,full_id);sub_info<-wb_art_graph_info(b,sub_id)
proof<-list(promoted=kept$promoted,full_id=full_id,sub_id=sub_id,full_identity=full_info[c('content_identity','binding_identity','descriptor_identity')],sub_identity=sub_info[c('content_identity','binding_identity','descriptor_identity')],full_nodes=length(full_nodes),full_edges=length(full_edges),sub_nodes=length(sub_nodes),sub_edges=length(sub_edges),statistics=stat)
saveRDS(proof,file.path(root,'recipient_expected.rds'))
file.copy(system.file('examples/read_real_ppi.R',package='scwbNetworks'),file.path(root,'read_real_ppi.R'))
for(name in names(stat))write.table(stat[[name]],file.path(root,paste0(name,'.tsv')),sep='\t',quote=TRUE,row.names=FALSE,na='NA')
source(system.file('examples/real_ppi_plot.R',package='scwbNetworks'),local=TRUE)
plot_real_ppi(simple,node,edge,selected,vapply(sub_nodes,`[[`,'','node_id'),stat,root)
invisible(wb_session_discard(t$session))
phase('finalization');stopifnot(wb_finalize_recipient_bundle(b)$ready);wb_close_bundle(b)
jsonlite::write_json(list(source=meta$source,retrieved=meta$retrieved_utc,panel_nodes=41,evidence_rows=183,simple_nonloop_edges=igraph::ecount(simple),display_neighbourhood_nodes=length(sub_nodes),display_neighbourhood_evidence=length(sub_edges),selected_symbols=node$symbol[node$selected_mrn],draws=499,seed=572,p_resolution=1/500,empirical_p=stat$summary$empirical_p,observed_lcc=stat$summary$largest_component,null_scope='Conditional on fixed41-protein repair panel and source ascertainment; known MRN selection; not a DE signature or whole-interactome enrichment',direct_igraph_oracle='All499 draw LCC/internal-edge values and observed topology agree',core_version=as.character(packageVersion('scworkbench')),core_path=find.package('scworkbench'),pack_path=find.package('scwbNetworks')),file.path(root,'example_result.json'),auto_unbox=TRUE,pretty=TRUE)
cat('REAL_INTACT_OFFLINE_THREE_OPERATION_EXAMPLE_PASS\n')
