test_import_contracts <- function(root) {
 b<-wb_init_bundle(root);on.exit(wb_close_bundle(b))
 source<-list(inputs=list(wb_source_input(source_id='owned_import_cases',role='edge_table',format='wb_primitive',scope='in_memory')))
 counter<-0L
 run<-function(e,n=NULL,...) {
  counter<<-counter+1L
  er<-wb_import_table(b,wb_prim_obs_table(e),paste0('edges_',counter),source)
  inputs<-c(list(edges=er),list(...))
  if(!is.null(n))inputs$nodes<-wb_import_table(b,wb_prim_obs_table(n),paste0('nodes_',counter),source)
  session<-wb_session_new();on.exit(try(wb_session_discard(session),silent=TRUE))
  r<-wb_session_run_op(session,b,'scwbnetworks::graph_from_edge_table',inputs=inputs);session<-r$session
  kept<-wb_session_promote_current(b,session,outputs='result')
  id<-kept$promoted$artifact_id[kept$promoted$output=='result' & kept$promoted$run_id==r$run$run_id]
  list(summary=r$run$outputs$import_summary$table,nodes=wb_art_graph_slice(b,id,'nodes'),edges=wb_art_graph_slice(b,id,'edges'),incidences=wb_art_graph_slice(b,id,'incidences'),fields=wb_art_graph_slice(b,id,'attribute_fields'),values=wb_art_graph_slice(b,id,'attribute_values'))
 }
 bad<-function(expr,pattern){e<-tryCatch({force(expr);NULL},error=identity);stopifnot(inherits(e,'error'),grepl(pattern,conditionMessage(e),fixed=TRUE))}
 empty<-data.frame(source=character(),target=character())
 x<-run(empty);stopifnot(length(x$nodes)==0L,length(x$edges)==0L,x$summary$generated_edge_ids)
 x<-run(empty,data.frame(node_id=c('isolate','雪'),flag=c(TRUE,NA)),node_attributes='flag')
 stopifnot(identical(vapply(x$nodes,`[[`,character(1),'node_id'),c('isolate','雪')),length(x$edges)==0L,length(x$values)==2L,is.null(x$values[[2]]$value))
 e<-data.frame(source=c('a','a','b'),target=c('b','b','b'),edge_id=c('one','two','loop'))
 x<-run(e,direction='directed',edge_id_column='edge_id')
 stopifnot(identical(vapply(x$edges,`[[`,character(1),'edge_id'),e$edge_id),all(vapply(x$edges,`[[`,character(1),'direction')=='directed'),identical(vapply(x$incidences,`[[`,character(1),'role'),rep(c('tail','head'),3L)))
 bad(run(e,data.frame(node_id='a')),'Unknown endpoint in explicit node table')
 bad(run(e,data.frame(node_id=c('a','a','b'))),'IDs must be unique')
 dup<-e;dup$edge_id[2]<-'one';bad(run(dup,edge_id_column='edge_id'),'IDs must be unique')
 missing<-e;missing$source[1]<-NA_character_;bad(run(missing),'IDs must be nonmissing')
 e$score<-c(0.9,Inf,NA_real_);bad(run(e,edge_attributes='score'),'Attributes reject NaN and infinite values')
 e$score<-c(0.9,NaN,NA_real_);bad(run(e,edge_attributes='score'),'Attributes reject NaN and infinite values')
 bad(run(e,edge_attributes='absent'),'Attribute columns must be unique existing columns')
 stopifnot(wb_finalize_recipient_bundle(b)$ready)
 cat('FOCUSED_EMPTY_DIRECTION_ID_ENDPOINT_ATTRIBUTE_IMPORT_CASES_PASS\n');TRUE
}
