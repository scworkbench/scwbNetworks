run_method_lifecycle <- function(root) {
 dir.create(root,recursive=TRUE);b<-wb_init_bundle(file.path(root,'methods.bundle'))
 source<-list(inputs=list(wb_source_input(source_id='owned_signed_method_cases',role='graph_and_scores',format='wb_primitive',scope='in_memory')))
 e<-data.frame(edge_id=c('ab','bc','ac','negative_loop','opposing_ab','zero'),source=c('a','b','a','b','a','c'),target=c('b','c','c','b','b','d'),strength=c(1,2,1,.5,.2,0),sign=c(-1L,-1L,1L,-1L,1L,1L))
 n<-data.frame(node_id=c('d','a','b','c'),label=c('isolate','seed','middle','end'))
 scores<-data.frame(node_id=c('c','a'),score=c(-9,1))
 er<-wb_import_table(b,wb_prim_obs_table(e),'edges',source,'edge_id')
 nr<-wb_import_table(b,wb_prim_obs_table(n),'nodes',source,'node_id')
 sr<-wb_import_table(b,wb_prim_obs_table(scores),'scores',source,'node_id')
 ue<-e[c('edge_id','source','target','strength')]
 ur<-wb_import_table(b,wb_prim_obs_table(ue),'unsigned_edges',source,'edge_id')
 empty_scores<-wb_import_table(b,wb_prim_obs_table(data.frame(node_id=character(),score=numeric())),'empty_scores',source,'node_id')
 zero_scores<-wb_import_table(b,wb_prim_obs_table(data.frame(node_id=n$node_id,score=rep(0,nrow(n)))),'zero_scores',source,'node_id')
 certs<-lapply(c('edges','nodes','scores'),function(id)wb_entity_certificate(b,'artifact',id)$identity)
 # Staged score producer through accepted generic table route, no cell axis.
 cat('LIFECYCLE copy\n');copy<-wb_session_run_op(wb_session_new(),b,'networkownedfixture::copy_table',inputs=list(x=sr))
 cat('LIFECYCLE a\n');a<-wb_session_run_op(copy$session,b,'scwbnetworks::graph_from_edge_table',inputs=list(edges=er,nodes=nr,direction='directed',edge_id_column='edge_id',edge_attributes=c('strength','sign'),node_attributes='label'))
 ref<-wb_ref_run(a$run$run_id,'result')
 cat('LIFECYCLE x\n');x<-wb_session_run_op(a$session,b,'scwbnetworks::graph_propagate',inputs=list(source=ref,scores=wb_ref_run(copy$run$run_id,'result'),score_mode='signed',edge_mode='signed',weight_attribute='strength',sign_attribute='sign'))
 prop<-lapply(x$run$outputs,`[[`,'table')
 stopifnot(identical(prop$node_scores$node_id,n$node_id),abs(sum(prop$node_scores$magnitude)-10)<1e-9)
 # Communities use an independently declared unsigned topology, never strip inhibitory signs.
 cat('LIFECYCLE u\n');u<-wb_session_run_op(x$session,b,'scwbnetworks::graph_from_edge_table',inputs=list(edges=ur,nodes=nr,edge_id_column='edge_id',edge_attributes='strength'))
 cat('LIFECYCLE y\n');y<-wb_session_run_op(u$session,b,'scwbnetworks::graph_communities',inputs=list(source=wb_ref_run(u$run$run_id,'result'),weight_attribute='strength',seed=17L))
 comm<-lapply(y$run$outputs,`[[`,'table')
 stopifnot(identical(comm$memberships$node_id,n$node_id),comm$run_summary$isolates==1L)
 zero<-wb_session_run_op(y$session,b,'scwbnetworks::graph_propagate',inputs=list(source=wb_ref_run(u$run$run_id,'result'),scores=zero_scores,weight_attribute='strength'))
 empty<-wb_session_run_op(zero$session,b,'scwbnetworks::graph_propagate',inputs=list(source=wb_ref_run(u$run$run_id,'result'),scores=empty_scores,weight_attribute='strength'))
 stopifnot(all(zero$run$outputs$node_scores$table$magnitude==0),all(empty$run$outputs$node_scores$table$magnitude==0),!zero$run$outputs$run_summary$table$backend_executed,!empty$run$outputs$run_summary$table$backend_executed)
 # Public source-policy failure is scientific and leaves session reusable.
 error<-tryCatch(wb_session_run_op(y$session,b,'scwbnetworks::graph_communities',inputs=list(source=ref,weight_attribute='strength')),error=identity)
 stopifnot(inherits(error,'error'),grepl('explicit sum_undirected',conditionMessage(error),fixed=TRUE))
 cat('LIFECYCLE promotion\n');kept<-wb_session_promote_current(b,empty$session,outputs=list(ref,wb_ref_run(u$run$run_id,'result'),wb_ref_run(x$run$run_id,'node_scores'),wb_ref_run(y$run$run_id,'memberships'),wb_ref_run(zero$run$run_id,'node_scores'),wb_ref_run(empty$run$run_id,'node_scores')))
 print(kept$promoted);saveRDS(kept$promoted,file.path(root,'promotion.rds'))
 internal<-kept$promoted[is.na(kept$promoted$artifact_id),,drop=FALSE]
 stopifnot(all(internal$run_id==copy$run$run_id))
 public<-kept$promoted[!is.na(kept$promoted$artifact_id),,drop=FALSE]
 tables<-list();graphs<-list()
 for(i in seq_len(nrow(public))){r<-public[i,];if(r$output=='result'&&r$run_id %in% c(a$run$run_id,u$run$run_id))graphs[[r$artifact_id]]<-wb_art_graph_info(b,r$artifact_id)[c('content_identity','binding_identity','descriptor_identity')] else tables[[r$artifact_id]]<-wb_art_load(b,r$artifact_id)$table}
 stopifnot(identical(certs,lapply(c('edges','nodes','scores'),function(id)wb_entity_certificate(b,'artifact',id)$identity)))
 proof<-list(tables=tables,graphs=graphs,promoted=kept$promoted)
 saveRDS(proof,file.path(root,'expected.rds'));invisible(wb_session_discard(empty$session));stopifnot(wb_finalize_recipient_bundle(b)$ready);wb_close_bundle(b)
 cat('METHOD_PUBLIC_STAGED_SCORES_GRAPH_PROMOTION_FINALIZATION_PASS\n');proof
}
