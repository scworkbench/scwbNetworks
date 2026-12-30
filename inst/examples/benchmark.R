# Advanced direct-core qualification script. For an analyst workflow use
# wb$example("graph_node_metrics") in scwbClient.
args<-commandArgs(TRUE)
root<-if(length(args))args[[1L]] else tempfile('network-benchmark-')
dir.create(root,recursive=TRUE,showWarnings=FALSE)
phase<-function(s)writeLines(s,file.path(root,'PHASE'))
library(scworkbench)
wb_operation_pack_load('scwbNetworks')
cat('RUNTIME',as.character(getRversion()),as.character(packageVersion('scworkbench')),find.package('scworkbench'),as.character(packageVersion('scwbNetworks')),find.package('scwbNetworks'),as.character(packageVersion('igraph')),'\n')
n<-20000L;ne<-250000L;ndraw<-19L
set.seed(2468);node<-sprintf('node.%05d',seq_len(n));from<-sample.int(n,ne,replace=TRUE);to<-sample.int(n,ne,replace=TRUE)
e<-data.frame(edge_id=sprintf('edge.%06d',seq_len(ne)),source=node[from],target=node[to],stringsAsFactors=FALSE)
nt<-data.frame(node_id=node,stringsAsFactors=FALSE)
params<-list(node_ids=node[1:200],background_ids=character(),projection='undirected_only',unknown='error',exclude_selected=FALSE,draws=ndraw,seed=572L,memory_bytes=1073741824)
conn<-getFromNamespace('.connectivity','scwbNetworks')
phase('direct_topology')
top_time<-system.time({g<-list(nodes=node,edges=e$edge_id,inode=as.vector(rbind(e$source,e$target)),direction='undirected',topology=igraph::make_empty_graph(n,directed=FALSE));g$topology<-igraph::add_edges(g$topology,as.vector(rbind(from,to)))})[['elapsed']]
phase('direct_compute')
direct_time<-system.time(direct<-conn(g,params))[['elapsed']]
b<-wb_init_bundle(file.path(root,'network.bundle'));source<-list(inputs=list(wb_source_input(source_id='owned_synthetic_20k_250k',role='edge_table',format='wb_primitive',scope='in_memory')))
phase('source_import')
source_time<-system.time({er<-wb_import_table(b,wb_prim_obs_table(e),'benchmark_edges',source,'edge_id');nr<-wb_import_table(b,wb_prim_obs_table(nt),'benchmark_nodes',source,'node_id')})[['elapsed']]
rm(g);gc()
phase('registered_graph_import')
import_time<-system.time(a<-wb_session_run_op(wb_session_new(),b,'scwbnetworks::graph_from_edge_table',inputs=list(edges=er,nodes=nr,edge_id_column='edge_id',memory_bytes=1073741824)))[['elapsed']]
phase('registered_connectivity')
registered_time<-system.time(x<-wb_session_run_op(a$session,b,'scwbnetworks::graph_connectivity_test',inputs=c(list(source=wb_ref_run(a$run$run_id,'result')),params)))[['elapsed']]
for(k in names(direct))stopifnot(identical(direct[[k]],x$run$outputs[[k]]$table))
phase('promotion')
promotion_time<-system.time(kept<-wb_session_promote_current(b,x$session,outputs=list(wb_ref_run(a$run$run_id,'result'),wb_ref_run(x$run$run_id,'summary'))))[['elapsed']]
invisible(wb_session_discard(x$session))
phase('finalization')
finalize_time<-system.time(stopifnot(wb_finalize_recipient_bundle(b)$ready))[['elapsed']]
wb_close_bundle(b)
phase('reopen')
reopen_time<-system.time({b<-wb_open_bundle(file.path(root,'network.bundle'),read_only=TRUE);for(i in seq_len(nrow(kept$promoted))){r<-kept$promoted[i,];if(r$output=='result')stopifnot(wb_art_graph_info(b,r$artifact_id)$component_counts$nodes==as.character(n)) else if(r$output %in% names(direct))stopifnot(identical(wb_art_load(b,r$artifact_id)$table,direct[[r$output]]))};wb_close_bundle(b)})[['elapsed']]
files<-list.files(file.path(root,'network.bundle'),recursive=TRUE,full.names=TRUE,all.files=TRUE)
result<-list(nodes=n,edges=ne,selected=200L,draws=ndraw,direct_topology_seconds=top_time,direct_compute_seconds=direct_time,direct_total_seconds=top_time+direct_time,source_import_seconds=source_time,registered_graph_import_seconds=import_time,registered_read_compute_write_seconds=registered_time,promotion_seconds=promotion_time,finalize_seconds=finalize_time,reopen_seconds=reopen_time,bundle_bytes=sum(file.info(files)$size,na.rm=TRUE),table_bytes=as.numeric(object.size(direct)),summary=direct$summary)
saveRDS(result,file.path(root,'benchmark.rds'));jsonlite::write_json(result,file.path(root,'benchmark.json'),pretty=TRUE,auto_unbox=TRUE,na='null')
cat('OWNED_20K_250K_19_DRAWS_DIRECT_REGISTERED_EXACT_PASS\n')
