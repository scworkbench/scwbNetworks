run_joint_method_chain <- function(root) {
 dir.create(root,recursive=TRUE);b<-wb_init_bundle(file.path(root,'joint.bundle'))
 src<-list(inputs=list(wb_source_input(source_id='owned_final_joint_chain',role='owned_graph_scores',format='wb_primitive',scope='in_memory')))
 node<-data.frame(node_id=letters[1:7],label=c('seed','bridge','triangle','other','pair','isolate','tail'))
 edge<-data.frame(edge_id=paste0('e',1:8),source=c('a','b','a','c','d','d','e','g'),target=c('b','c','c','d','e','e','e','a'),strength=c(2,1,2,.1,3,2,.2,1),flag=c(TRUE,FALSE,NA,TRUE,FALSE,TRUE,FALSE,NA),rank=seq_len(8L))
 score<-data.frame(node_id=c('c','a'),score=c(-3,1))
 er<-wb_import_table(b,wb_prim_obs_table(edge),'edges',src,'edge_id');nr<-wb_import_table(b,wb_prim_obs_table(node),'nodes',src,'node_id');sr<-wb_import_table(b,wb_prim_obs_table(score),'scores',src,'node_id')
 original<-lapply(c('edges','nodes','scores'),function(id)wb_entity_certificate(b,'artifact',id)$identity)
 cp<-wb_session_run_op(wb_session_new(),b,'networkownedfixture::copy_table',inputs=list(x=sr))
 a<-wb_session_run_op(cp$session,b,'scwbnetworks::graph_from_edge_table',inputs=list(edges=er,nodes=nr,edge_id_column='edge_id',edge_attributes=c('strength','flag','rank'),node_attributes='label'))
 s<-wb_session_run_op(a$session,b,'scwbnetworks::graph_subgraph',inputs=list(source=wb_ref_run(a$run$run_id,'result'),node_ids=c('a','b','c','d','e','f'),hops=0L))
 ref<-wb_ref_run(s$run$run_id,'result')
 c<-wb_session_run_op(s$session,b,'scwbnetworks::graph_connectivity_test',inputs=list(source=ref,node_ids=c('a','b'),draws=19L,seed=572L))
 p<-wb_session_run_op(c$session,b,'scwbnetworks::graph_propagate',inputs=list(source=ref,scores=wb_ref_run(cp$run$run_id,'result'),score_mode='signed',weight_attribute='strength'))
 l<-wb_session_run_op(p$session,b,'scwbnetworks::graph_communities',inputs=list(source=ref,weight_attribute='strength',seed=17L))
 # New typed node-score output is immediately reusable as generic keyed scores.
 again<-wb_session_run_op(l$session,b,'scwbnetworks::graph_propagate',inputs=list(source=ref,scores=wb_ref_run(p$run$run_id,'node_scores'),score_column='net',score_mode='signed',weight_attribute='strength',restart=1))
 stopifnot(isTRUE(all.equal(again$run$outputs$node_scores$table$net,p$run$outputs$node_scores$table$net,tolerance=1e-10)))
 # Positive control for nondefault source frame: old owned fixture writes16-row partitions.
 fixture<-wb_operation_pack_sdk_fixture(file.path(root,'frame-fixture'));fb<-fixture$bundle
 q<-wb_session_run_op(wb_session_new(),fb,'networkownedfixture::graph',inputs=list(matrix='counts',cell_set='set:sdk_subset',min_cells=1L,direction='directed'))
 qc<-wb_session_run_op(q$session,fb,'scwbnetworks::graph_communities',inputs=list(source=wb_ref_run(q$run$run_id,'result'),projection='sum_undirected'))
 qkept<-wb_session_promote_current(fb,qc$session,outputs=list(wb_ref_run(q$run$run_id,'result'),wb_ref_run(qc$run$run_id,'memberships')))
 stopifnot(any(qkept$promoted$op_name=='scwbnetworks::graph_communities'&qkept$promoted$status=='ok'))
 frameproof<-list(tables=list(),graphs=list())
 for(i in seq_len(nrow(qkept$promoted))){r<-qkept$promoted[i,];if(is.na(r$artifact_id))next;if(r$output=='result')frameproof$graphs[[r$artifact_id]]<-wb_art_graph_info(fb,r$artifact_id)[c('content_identity','binding_identity','descriptor_identity')] else frameproof$tables[[r$artifact_id]]<-wb_art_load(fb,r$artifact_id)$table}
 saveRDS(frameproof,file.path(root,'frame-expected.rds'))
 writeLines(fb$dir,file.path(root,'frame-bundle-path.txt'))
 invisible(wb_session_discard(qc$session));stopifnot(wb_finalize_recipient_bundle(fb)$ready);wb_close_bundle(fb)
 refs<-list(wb_ref_run(a$run$run_id,'result'),ref,wb_ref_run(c$run$run_id,'summary'),wb_ref_run(p$run$run_id,'node_scores'),wb_ref_run(l$run$run_id,'memberships'),wb_ref_run(again$run$run_id,'node_scores'))
 kept<-wb_session_promote_current(b,again$session,outputs=refs)
 stopifnot(identical(original,lapply(c('edges','nodes','scores'),function(id)wb_entity_certificate(b,'artifact',id)$identity)))
 proof<-list(tables=list(),graphs=list(),promoted=kept$promoted)
 for(i in seq_len(nrow(kept$promoted))){r<-kept$promoted[i,];if(is.na(r$artifact_id)){stopifnot(r$run_id==cp$run$run_id);next};if(r$output=='result')proof$graphs[[r$artifact_id]]<-wb_art_graph_info(b,r$artifact_id)[c('content_identity','binding_identity','descriptor_identity')] else proof$tables[[r$artifact_id]]<-wb_art_load(b,r$artifact_id)$table}
 stopifnot(length(proof$graphs)==2L,length(proof$tables)==12L)
 saveRDS(proof,file.path(root,'expected.rds'));invisible(wb_session_discard(again$session));stopifnot(wb_finalize_recipient_bundle(b)$ready);wb_close_bundle(b)
 cat('JOINT_ALL_FIVE_OPERATIONS_TYPED_SCORES_HETEROGENEOUS_FRAME_PROMOTION_PASS\n');proof
}
