#!/usr/bin/env Rscript
# Advanced direct-core qualification script. For an analyst workflow use
# wb$example("graph_communities") in scwbClient.
# Offline extension. Real physical edges are unsigned; regulatory signs exist ONLY in an owned toy.
args<-commandArgs(TRUE)
if(!length(args))stop('Usage: Rscript real_ppi_methods.R OUTPUT_DIRECTORY [DATA_DIRECTORY]')
suppressPackageStartupMessages(library(scworkbench));wb_operation_pack_load('scwbNetworks')
root<-normalizePath(args[1],mustWork=FALSE)
if(dir.exists(root)&&length(list.files(root,all.files=TRUE,no..=TRUE)))stop('Output directory must be empty')
dir.create(root,recursive=TRUE,showWarnings=FALSE)
data<-if(length(args)>1L)normalizePath(args[2],mustWork=TRUE) else system.file('extdata/intact_dna_repair',package='scwbNetworks')
# Preserve the original driver and its499 draws exactly in a separate output tree.
original<-new.env(parent=environment());original$commandArgs<-function(...)c(file.path(root,'original'),data)
sys.source(system.file('examples/real_ppi.R',package='scwbNetworks'),envir=original)
node<-read.delim(file.path(data,'nodes.tsv'),colClasses='character',check.names=FALSE)
evidence<-read.delim(file.path(data,'edges.tsv'),colClasses='character',check.names=FALSE)
meta<-jsonlite::read_json(file.path(data,'provenance.json'))
for(n in names(meta$sha256))stopifnot(identical(wb_source_sha256(file.path(data,n)),meta$sha256[[n]]))
# One unit-strength edge per REAL unordered nonloop pair; evidence counts are metadata only.
nonloop<-evidence[evidence$source!=evidence$target,]
key<-paste(pmin(nonloop$source,nonloop$target),pmax(nonloop$source,nonloop$target),sep=':')
groups<-split(seq_len(nrow(nonloop)),key)
edges<-do.call(rbind,lapply(seq_along(groups),function(i){z<-nonloop[groups[[i]],];data.frame(edge_id=sprintf('intact.pair.%06d',i),source=min(z$source[1],z$target[1]),target=max(z$source[1],z$target[1]),evidence_records=nrow(z),source_row_ids=paste(z$edge_id,collapse=';'),stringsAsFactors=FALSE)}))
rownames(edges)<-NULL
scores<-data.frame(node_id=node$node_id,score=0,score_kind='illustrative_prior_not_measurement',stringsAsFactors=FALSE)
scores$score[match(c('P49959','Q92878','O60934'),scores$node_id)]<-c(1,.5,.25)
toy_nodes<-data.frame(node_id=c('A','B','C','D'),symbol=c('A','B','C','D'))
toy_edges<-data.frame(edge_id=paste0('toy.',1:5),source=c('A','B','A','A','D'),target=c('B','C','C','D','D'),strength=rep(1,5),sign=c(-1L,-1L,1L,1L,-1L))
toy_scores<-data.frame(node_id=c('A','D'),score=c(1,-.25))
b<-wb_init_bundle(file.path(root,'methods.bundle'))
src<-list(inputs=list(wb_source_input(path=file.path(data,'edges.tsv'),source_id='pinned_intact_unsigned_pair_projection',role='real_edge_evidence',format='tsv',scope='external_file',uri=meta$requests[[2]]$url),wb_source_input(path=file.path(data,'nodes.tsv'),source_id='pinned_uniprot_panel',role='node_ids',format='tsv',scope='external_file',uri=meta$mapping$url),wb_source_input(source_id='illustrative_prior_and_owned_regulatory_toy',role='synthetic_demonstration_NOT_experimental',format='wb_primitive',scope='in_memory')))
# All imports precede the session snapshot.
er<-wb_import_table(b,wb_prim_obs_table(edges),'real_simple_pairs',src,'edge_id')
nr<-wb_import_table(b,wb_prim_obs_table(node),'real_nodes',src,'node_id')
sr<-wb_import_table(b,wb_prim_obs_table(scores),'illustrative_scores',src,'node_id')
ter<-wb_import_table(b,wb_prim_obs_table(toy_edges),'owned_toy_edges',src,'edge_id')
tnr<-wb_import_table(b,wb_prim_obs_table(toy_nodes),'owned_toy_nodes',src,'node_id')
tsr<-wb_import_table(b,wb_prim_obs_table(toy_scores),'owned_toy_scores',src,'node_id')
a<-wb_session_run_op(wb_session_new(),b,'scwbnetworks::graph_from_edge_table',inputs=list(edges=er,nodes=nr,edge_id_column='edge_id',node_attributes='symbol',edge_attributes=c('evidence_records','source_row_ids')))
x<-wb_session_run_op(a$session,b,'scwbnetworks::graph_propagate',inputs=list(source=wb_ref_run(a$run$run_id,'result'),scores=sr,restart=.15,normalization='preserve_l1'))
y<-wb_session_run_op(x$session,b,'scwbnetworks::graph_communities',inputs=list(source=wb_ref_run(a$run$run_id,'result'),seed=572L,resolution=1,iterations=4L))
t<-wb_session_run_op(y$session,b,'scwbnetworks::graph_from_edge_table',inputs=list(edges=ter,nodes=tnr,edge_id_column='edge_id',direction='directed',node_attributes='symbol',edge_attributes=c('strength','sign')))
z<-wb_session_run_op(t$session,b,'scwbnetworks::graph_propagate',inputs=list(source=wb_ref_run(t$run$run_id,'result'),scores=tsr,score_mode='signed',edge_mode='signed',weight_attribute='strength',sign_attribute='sign',restart=.2))
prop<-lapply(x$run$outputs,`[[`,'table');comm<-lapply(y$run$outputs,`[[`,'table');signed<-lapply(z$run$outputs,`[[`,'table')
stopifnot(nrow(edges)==42L,a$run$outputs$import_summary$table$nodes==41L,a$run$outputs$import_summary$table$edges==42L,
 t$run$outputs$import_summary$table$nodes==4L,t$run$outputs$import_summary$table$edges==5L,
 abs(sum(prop$node_scores$magnitude)-1.75)<1e-9,abs(sum(signed$node_scores$magnitude)-1.25)<1e-9)
refs<-list(wb_ref_run(a$run$run_id,'result'),wb_ref_run(x$run$run_id,'node_scores'),wb_ref_run(y$run$run_id,'memberships'),wb_ref_run(t$run$run_id,'result'),wb_ref_run(z$run$run_id,'node_scores'))
kept<-wb_session_promote_current(b,z$session,outputs=refs)
proof<-list(tables=list(),graphs=list(),promoted=kept$promoted)
for(i in seq_len(nrow(kept$promoted))){r<-kept$promoted[i,];if(is.na(r$artifact_id))next;if(r$output=='result')proof$graphs[[r$artifact_id]]<-wb_art_graph_info(b,r$artifact_id)[c('content_identity','binding_identity','descriptor_identity','component_counts')] else proof$tables[[r$artifact_id]]<-wb_art_load(b,r$artifact_id)$table}
saveRDS(proof,file.path(root,'methods_expected.rds'))
for(group in c('prop','comm','signed'))for(name in names(get(group)))write.table(get(group)[[name]],file.path(root,paste0(group,'_',name,'.tsv')),sep='\t',quote=TRUE,row.names=FALSE)
write.table(scores,file.path(root,'illustrative_scores.tsv'),sep='\t',quote=TRUE,row.names=FALSE)
write.table(edges,file.path(root,'real_simple_pairs.tsv'),sep='\t',quote=TRUE,row.names=FALSE)
source(system.file('examples/real_ppi_methods_plot.R',package='scwbNetworks'),local=TRUE)
plot_ppi_methods(node,edges,prop,comm,toy_nodes,toy_edges,signed,read.delim(file.path(root,'original/network_layout.tsv')),root)
invisible(wb_session_discard(z$session));stopifnot(wb_finalize_recipient_bundle(b)$ready);wb_close_bundle(b)
file.copy(system.file('examples/read_network_methods.R',package='scwbNetworks'),file.path(root,'read_network_methods.R'))
jsonlite::write_json(list(real_source='Pinned IntAct41-protein unsigned physical PPI panel',simple_pairs=nrow(edges),scores='Illustrative prior1,.5,.25 on MRE11,RAD50,NBN; NOT experimental, DE or a discovered signature',propagation=prop$run_summary,communities=comm$run_summary,signed_toy='Owned4-node synthetic regulatory graph, separate from physical PPI',backend=as.character(packageVersion('igraph'))),file.path(root,'methods_result.json'),pretty=TRUE,auto_unbox=TRUE,na='null')
cat('REAL_UNSIGNED_PPI_ILLUSTRATIVE_PROPAGATION_LEIDEN_SEPARATE_SIGNED_TOY_PASS\n')
