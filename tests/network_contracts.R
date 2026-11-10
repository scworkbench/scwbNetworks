run_network_contracts <- function(root) {
 dir.create(root,recursive=TRUE,showWarnings=FALSE)
f<-wb_operation_pack_sdk_fixture(file.path(root,'fixture'));b<-f$bundle
before<-wb_entity_certificate(b,'matrix','counts')$identity
# Prepare an actual promoted cell-vector producer for the binding authority fixture.
mc<-wb_session_run_op(wb_session_new(),b,'networkownedfixture::copy_vector',inputs=list(matrix='counts',cell_set='set:sdk_subset',min_cells=1L))
vkept<-wb_session_promote_current(b,mc$session,outputs='result');vid<-vkept$promoted$artifact_id[1L];invisible(wb_session_discard(mc$session))
# Preserve the accepted matrix->graph path as a positive native control.
control<-wb_session_run_op(wb_session_new(),b,'networkownedfixture::graph',inputs=list(matrix='counts',cell_set='set:sdk_subset',min_cells=1L))
cat('PHASE_BOUND\n');bound<-wb_session_run_op(control$session,b,'networkownedfixture::bound',inputs=list(vector=wb_ref_artifact(vid,'result'),cell_set='set:sdk_subset',min_cells=1L))
err<-tryCatch(wb_session_run_op(bound$session,b,'scwbnetworks::graph_subgraph',inputs=list(source=wb_ref_run(bound$run$run_id,'result'),node_ids=f$selected)),error=identity)
stopifnot(inherits(err,'error'),grepl('binding policy',conditionMessage(err),fixed=TRUE))
invisible(wb_session_discard(bound$session))
source_decl<-list(inputs=list(wb_source_input(source_id='owned_network_contract',role='edge_table',format='wb_primitive',scope='in_memory')))
e<-data.frame(edge_id=c('ab','bc','ac','ab.parallel','cc.loop','df'),source=c('a','b','a','a','c','d'),target=c('b','c','c','b','c','f'),
 confidence=c(0.9,NA_real_,0.7,0.6,-0.0,0.5),flag=c(TRUE,FALSE,NA,TRUE,FALSE,TRUE),rank=c(1L,NA_integer_,3L,4L,5L,6L),citation=c('owned','雪',NA,'owned','owned','owned'),stringsAsFactors=FALSE)
n<-data.frame(node_id=letters[1:6],label=c('alpha',NA,'gamma','delta','isolate','pair'),reviewed=c(TRUE,NA,FALSE,TRUE,FALSE,TRUE))
er<-wb_import_table(b,wb_prim_obs_table(e),'owned_edges',source_decl,'edge_id')
nr<-wb_import_table(b,wb_prim_obs_table(n),'owned_nodes',source_decl,'node_id')
ecert<-wb_entity_certificate(b,'artifact','owned_edges')$identity
ncert<-wb_entity_certificate(b,'artifact','owned_nodes')$identity
# A typed staged table must identify its actual selected completed producer.
cat('PHASE_COPY_TABLE\n');copy<-wb_session_run_op(wb_session_new(),b,'networkownedfixture::copy_table',inputs=list(x=er))
edge_ref<-wb_ref_run(copy$run$run_id,'result')
cat('PHASE_IMPORT\n');p<-wb_session_run_op(copy$session,b,'scwbnetworks::graph_from_edge_table',inputs=list(edges=edge_ref,nodes=nr,edge_id_column='edge_id',edge_attributes=c('confidence','flag','rank','citation'),node_attributes=c('label','reviewed')))
stopifnot(identical(p$run$inputs$user_inputs$edges,edge_ref),identical(p$run$inputs$user_inputs$nodes,nr),p$run$outputs$import_summary$table$nodes==6L)
source<-wb_ref_run(p$run$run_id,'result')
expect_error<-function(expr,text){e<-tryCatch({force(expr);NULL},error=identity);if(inherits(e,'error'))cat('OBSERVED_ERROR',conditionMessage(e),'\n');stopifnot(inherits(e,'error'),grepl(text,conditionMessage(e),fixed=TRUE));cat('EXPECTED',text,'\n')}
expect_error(wb_session_run_op(p$session,b,'scwbnetworks::graph_subgraph',inputs=list(source=source,node_ids='missing')),'Unknown node IDs')
s<-wb_session_run_op(p$session,b,'scwbnetworks::graph_subgraph',inputs=list(source=source,node_ids=c('c','a','b')))
chain_stats<-wb_session_run_op(s$session,b,'scwbnetworks::graph_connectivity_test',inputs=list(source=wb_ref_run(s$run$run_id,'result'),node_ids=c('a','b'),draws=3L,seed=17L))
stopifnot(chain_stats$run$outputs$summary$table$eligible==3L,chain_stats$run$outputs$summary$table$empirical_p==1)
t<-wb_session_run_op(chain_stats$session,b,'scwbnetworks::graph_connectivity_test',inputs=list(source=source,node_ids=c('a','b'),draws=19L,seed=17L))
observed<-lapply(t$run$outputs,`[[`,'table');print(observed$summary)
stopifnot(observed$summary$largest_component==2L,observed$summary$internal_edges==1L,observed$summary$simple_edges==4,
 observed$summary$input_edges==6,observed$summary$eligible==6,observed$summary$selected_unknown==0)
# Independently calculate each draw statistic from literal owned adjacency.
m<-observed$null_membership;null<-observed$null_stats
for(i in seq_len(19)){
 ids<-m$node_id[m$draw_id==i];stopifnot(length(ids)==2L,!anyDuplicated(ids),all(ids %in% c('a','b','c','d','f')))
 connected<-all(ids %in% c('a','b','c')) || setequal(ids,c('d','f'))
 stopifnot(null$largest_component[i]==if(connected)2L else 1L,null$internal_edges[i]==as.integer(connected))
}
set.seed(17);expected<-replicate(19,sort(c('a','b','c','d','f')[sample.int(5,2,replace=FALSE)]),simplify=FALSE)
stopifnot(identical(lapply(split(m$node_id,m$draw_id),sort)[as.character(1:19)],setNames(expected,as.character(1:19))))
stopifnot(observed$summary$empirical_p==(1+sum(null$largest_component>=2))/20)
# Exact exhaustive conditional null has 4 connected pairs among 10 possible pairs.
pairs<-combn(c('a','b','c','d','f'),2,simplify=FALSE)
stopifnot(sum(vapply(pairs,function(z)all(z %in% c('a','b','c'))||setequal(z,c('d','f')),logical(1)))==4L)
again<-wb_session_run_op(t$session,b,'scwbnetworks::graph_connectivity_test',inputs=list(source=source,node_ids=c('a','b'),draws=19L,seed=17L))
stopifnot(identical(again$run$outputs,t$run$outputs))
empty<-wb_session_run_op(again$session,b,'scwbnetworks::graph_subgraph',inputs=list(source=source,node_ids=character()))
et<-wb_session_run_op(empty$session,b,'scwbnetworks::graph_connectivity_test',inputs=list(source=wb_ref_run(empty$run$run_id,'result'),node_ids=character(),draws=3L))
stopifnot(et$run$outputs$summary$table$largest_component==0L,et$run$outputs$summary$table$empirical_p==1,nrow(et$run$outputs$null_membership$table)==0L)
expect_error(wb_session_run_op(et$session,b,'scwbnetworks::graph_connectivity_test',inputs=list(source=source,node_ids=c('a','b'),background_ids=c('a','b'),exclude_selected=TRUE,draws=3L)),'Infeasible degree-stratified matching')
expect_error(wb_session_run_op(et$session,b,'scwbnetworks::graph_connectivity_test',inputs=list(source=source,node_ids='a',background_ids='d',draws=3L)),'Selected IDs outside eligible background')
known<-wb_session_run_op(et$session,b,'scwbnetworks::graph_connectivity_test',inputs=list(source=source,node_ids=c('a','a','missing','e'),background_ids=c('a','a','d'),unknown='omit',draws=3L))
stopifnot(known$run$outputs$summary$table$selected_duplicates==1L,known$run$outputs$summary$table$selected_unknown==1L,
 known$run$outputs$summary$table$selected_ineligible==1L,known$run$outputs$summary$table$background_duplicates==1L)
# Directed fixture and traversal use the same native writer path.
d<-wb_session_run_op(known$session,b,'networkownedfixture::graph',inputs=list(matrix='counts',cell_set='set:sdk_subset',min_cells=1L,direction='directed'))
ds<-wb_ref_run(d$run$run_id,'result')
expect_error(wb_session_run_op(d$session,b,'scwbnetworks::graph_connectivity_test',inputs=list(source=ds,node_ids='a',draws=3L)),'Directed graph requires explicit simple_undirected projection')
h<-wb_session_run_op(d$session,b,'scwbnetworks::graph_subgraph',inputs=list(source=ds,node_ids='c',hops=1L,mode='in'))
dt<-wb_session_run_op(h$session,b,'scwbnetworks::graph_connectivity_test',inputs=list(source=ds,node_ids=c('a','b'),draws=3L,projection='simple_undirected'))
refs<-list(wb_ref_run(chain_stats$run$run_id,'summary'),source,wb_ref_run(s$run$run_id,'result'),wb_ref_run(t$run$run_id,'summary'),wb_ref_run(empty$run$run_id,'result'),wb_ref_run(h$run$run_id,'result'))
kept<-wb_session_promote_current(b,dt$session,outputs=refs)
ids<-function(run,name)kept$promoted$artifact_id[kept$promoted$run_id==run & kept$promoted$output==name]
stopifnot(identical(copy$run$outputs$result$table,e))
components<-c('nodes','edges','incidences','attribute_fields','attribute_values','bindings','binding_mappings')
records<-function(id)setNames(lapply(components,function(c)wb_art_graph_slice(b,id,c)),components)
original<-records(ids(p$run$run_id,'result'));subset<-records(ids(s$run$run_id,'result'))
stopifnot(identical(vapply(original$nodes,`[[`,character(1),'node_id'),letters[1:6]),
 identical(vapply(subset$nodes,`[[`,character(1),'node_id'),letters[1:3]),
 identical(subset$edges,original$edges[1:5]),identical(subset$incidences,original$incidences[1:10]),
 identical(subset$attribute_fields,original$attribute_fields))
stopifnot(length(original$attribute_fields)==6L,length(original$attribute_values)==36L)
value<-function(scope,field,entity)Filter(function(x)x$scope==scope&&x$field_ordinal==as.character(field)&&x$entity_ordinal==as.character(entity),original$attribute_values)[[1L]]$value
stopifnot(identical(value('edge',0,0),'cdccccccccccec3f'),is.null(value('edge',0,1)),identical(value('edge',0,4),'0000000000000080'),identical(value('edge',1,0),TRUE),identical(value('edge',2,0),'1'),identical(value('edge',3,1),'雪'))
for(r in subset$attribute_values){orig<-Filter(function(x)identical(x$scope,r$scope)&&identical(x$field_ordinal,r$field_ordinal)&&identical(x$entity_ordinal,r$entity_ordinal),original$attribute_values);stopifnot(length(orig)==1L,identical(r,orig[[1L]]))}
stopifnot(length(records(ids(empty$run$run_id,'result'))$nodes)==0L,
 identical(vapply(records(ids(h$run$run_id,'result'))$nodes,`[[`,character(1),'node_id'),letters[1:3]))
for(name in names(observed))stopifnot(identical(wb_art_load(b,ids(t$run$run_id,name))$table,observed[[name]]))
# Compare topology with an independent direct igraph construction.
ig<-igraph::graph_from_edgelist(as.matrix(e[c('source','target')]),directed=FALSE)
ig<-igraph::add_vertices(ig,1L,name='e')
ig<-igraph::simplify(ig)
stopifnot(igraph::ecount(ig)==observed$summary$simple_edges,
 max(igraph::components(igraph::induced_subgraph(ig,c('a','b')))$csize)==observed$summary$largest_component)
stopifnot(identical(ecert,wb_entity_certificate(b,'artifact','owned_edges')$identity),identical(ncert,wb_entity_certificate(b,'artifact','owned_nodes')$identity),
 identical(wb_art_load(b,'owned_edges')$table,e),identical(wb_art_load(b,'owned_nodes')$table,n))
# Public failed import rollback followed by successful retry in the same session.
bad<-e;bad$source[1]<-NA_character_
br<-wb_import_table(b,wb_prim_obs_table(bad),'malformed_edges',source_decl,'edge_id')
count_before<-nrow(wb_art_list(b));rollback<-wb_session_new()
expect_error(wb_session_run_op(rollback,b,'scwbnetworks::graph_from_edge_table',inputs=list(edges=br,edge_id_column='edge_id')),'IDs must be nonmissing')
stopifnot(nrow(wb_art_list(b))==count_before)
retry<-wb_session_run_op(rollback,b,'scwbnetworks::graph_from_edge_table',inputs=list(edges=er,edge_id_column='edge_id'))
expect_error(wb_session_run_op(retry$session,b,'scwbnetworks::graph_connectivity_test',inputs=list(source=wb_ref_run(retry$run$run_id,'result'),node_ids=c('a','b'),draws=10000L,memory_bytes=1048576)), 'Materialization estimate')
# Without a node table, first-encounter order excludes the isolate.
stopifnot(retry$run$outputs$import_summary$table$nodes==5L)
gen<-wb_session_run_op(retry$session,b,'scwbnetworks::graph_from_edge_table',inputs=list(edges=er))
gen_kept<-wb_session_promote_current(b,gen$session,outputs='result')
gen_id<-gen_kept$promoted$artifact_id[gen_kept$promoted$output=='result' & gen_kept$promoted$run_id==gen$run$run_id]
stopifnot(identical(vapply(wb_art_graph_slice(b,gen_id,'nodes'),`[[`,character(1),'node_id'),c('a','b','c','d','f')),
 identical(vapply(wb_art_graph_slice(b,gen_id,'edges'),`[[`,character(1),'edge_id'),sprintf('edge.%09d',1:6)))
invisible(wb_session_discard(gen$session));invisible(wb_session_discard(dt$session))

saveRDS(list(promoted=kept$promoted,runs=c(producer=p$run$run_id,subgraph=s$run$run_id,stats=t$run$run_id,empty=empty$run$run_id,hops=h$run$run_id),observed=observed,before=before),file.path(root,'observed.rds'))

stopifnot(identical(before,wb_entity_certificate(b,'matrix','counts')$identity))
stopifnot(wb_finalize_recipient_bundle(b)$ready)
wb_close_bundle(b)
cat('FULL_PUBLIC_TABLE_GRAPH_CHAIN_PASS\n')
list(bundle=b$dir,promoted=kept$promoted,source=original,subset=subset,observed=observed)

}
