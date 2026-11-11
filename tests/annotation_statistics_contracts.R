# Independent tiny-graph arithmetic, exhaustive label assignments, negative cases.
.annotation_test_graph <- function(nodes,a,b,direction='undirected',w=NULL) {
  top<-igraph::make_empty_graph(length(nodes),directed=direction=='directed')
  if(length(a))top<-igraph::add_edges(top,as.vector(rbind(a,b)))
  g<-list(nodes=nodes,edges=paste0('e',seq_along(a)),inode=as.vector(rbind(nodes[a],nodes[b])),direction=direction,topology=top,fields=list(),values=list())
  if(!is.null(w)) {
    g$fields<-list(list(scope='edge',name='strength',type='float64_le_hex',field_ordinal='0'))
    g$values<-list(lapply(seq_along(w),function(i)list(scope='edge',field_ordinal='0',entity_ordinal=as.character(i-1L),value=scworkbench::wb_graph_encode_finite_f64(w[i])[[1L]])))
  }
  g
}
.annotation_test_params <- function(...) modifyList(list(draws=1999L,seed=42L,memory_bytes=2147483648,
  node_id_column='node_id',label_column='label',categories=list(),stratum_column=NULL,
  weight_attribute=NULL,missing='error'),list(...),keep.null=TRUE)
test_label_enrichment_science <- function() {
  f<-getFromNamespace('.label_enrichment','scwbNetworks');gg<-.annotation_test_graph
  ids<-c('P12345','Q9XYZ1','ENSP_3','isolated');g<-gg(ids,c(1,2),c(2,3))
  t<-data.frame(node_id=rev(ids),label=rev(c('A','A','B','B')))
  p<-.annotation_test_params(categories=c('A','B','absent'))
  set.seed(456);old<-.Random.seed;kind<-RNGkind();x<-f(g,t,p)
  stopifnot(identical(old,.Random.seed),identical(kind,RNGkind()),identical(x,f(g,t,p)),nrow(x$pairs)==6L,
    sum(x$pairs$observed_edges)==2L,all(x$pairs$inference_status[grepl('absent',paste(x$pairs$label_from,x$pairs$label_to))]=='invariant_sampled_null'))
  # Enumerate all six equally likely 2-of-4 A assignments, direct unordered counts.
  assignments<-combn(4,2,simplify=FALSE)
  exact<-sapply(assignments,function(a) {
    l<-rep('B',4);l[a]<-'A';pairs<-paste(pmin(l[c(1,2)],l[c(2,3)]),pmax(l[c(1,2)],l[c(2,3)]))
    as.numeric(table(factor(pairs,levels=c('A A','A B','B B'))))
  })
  got<-x$pairs[x$pairs$label_from!='absent'&x$pairs$label_to!='absent',]
  stopifnot(max(abs(got$null_mean-rowMeans(exact)))<.07)
  expected<-c(1,1,0);stopifnot(identical(got$observed_mass,expected))
  # Distribution/tails checked against enumeration, allowing Monte Carlo error.
  upper<-rowMeans(exact>=expected);lower<-rowMeans(exact<=expected)
  stopifnot(max(abs(got$p_upper-upper))<.07,max(abs(got$p_lower-lower))<.07)
  u<-gg(ids,c(1,1,1),c(1,2,2),w=c(2,3,4));ut<-data.frame(node_id=ids,label=c('A','B','B','B'))
  z<-f(u,ut,.annotation_test_params(weight_attribute='strength',draws=99L))
  stopifnot(sum(z$pairs$observed_mass)==9,sum(z$pairs$observed_edges)==3,z$summary$included_loops==1)
  dg<-u;dg$direction<-'directed';q<-f(dg,ut,.annotation_test_params(weight_attribute='strength',draws=99L))
  stopifnot(nrow(q$pairs)==4,q$pairs$observed_mass[q$pairs$label_from=='B'&q$pairs$label_to=='A']==0)
  one<-f(g,transform(t,label='only'),.annotation_test_params(draws=99L))
  stopifnot(is.na(one$pairs$p_two_sided),is.na(one$pairs$z),one$summary$movable_nodes==0)
  locked<-f(g,transform(t,stratum=node_id),.annotation_test_params(stratum_column='stratum',draws=99L))
  stopifnot(all(is.na(locked$pairs$p_two_sided)),locked$summary$locked_strata==4)
  err<-function(t,p=.annotation_test_params())inherits(tryCatch(f(g,t,p),error=identity),'error')
  stopifnot(err(rbind(t,t[1,])),err(transform(t,node_id=c(ids[1:3],'extra'))),err(t[-1,]),
    err(transform(t,label=NA_character_)),err(t,.annotation_test_params(categories='undeclared')),
    err(t,.annotation_test_params(weight_attribute='absent')))
  omit<-f(g,t[-1,],.annotation_test_params(missing='omit',draws=99L))
  stopifnot(omit$summary$excluded_nodes==1,identical(omit$node_domain$node_id,ids))
  # Strong planted same-label graph versus bipartite graph.
  n<-40;lab<-rep(c('A','B'),each=20);tt<-data.frame(node_id=paste0('cell-',1:n),label=lab)
  ed<-do.call(rbind,lapply(split(1:n,lab),function(ix)t(combn(ix,2))))
  hom<-f(gg(tt$node_id,ed[,1],ed[,2]),tt,.annotation_test_params(draws=199L))
  heted<-expand.grid(a=1:20,b=21:40)
  het<-f(gg(tt$node_id,heted$a,heted$b),tt,.annotation_test_params(draws=199L))
  cross<-function(x)x$pairs[x$pairs$label_from=='A'&x$pairs$label_to=='B',]
  stopifnot(cross(hom)$effect<0,cross(hom)$p_lower<=.01,cross(het)$effect>0,cross(het)$p_upper<=.01)
  # Nontrivial strata preserve stratum distributions; singleton stays fixed.
  tt$stratum<-c(rep('x',19),'single',rep('y',20));st<-f(gg(tt$node_id,ed[,1],ed[,2]),tt,.annotation_test_params(stratum_column='stratum',draws=99L))
  stopifnot(st$summary$singleton_strata==1,st$summary$locked_strata==3)
  cat('LABEL_ENRICHMENT_SCIENCE_PASS\n')
}
run_annotation_public <- function(root,kind='label') {
  dir.create(root,recursive=TRUE);b<-wb_init_bundle(file.path(root,'annotation.bundle'))
  src<-list(inputs=list(wb_source_input(source_id='annotation_hand_fixture',role='nodes_edges_annotations',format='wb_primitive',scope='in_memory')))
  ids<-c('P12345','Q9XYZ1','cell:external-003','isolated')
  nt<-data.frame(node_id=ids);et<-data.frame(edge_id=paste0('edge',1:3),source=ids[c(1,2,1)],target=ids[c(2,3,2)],strength=c(2,3,1))
  at<-data.frame(node_id=rev(ids),label=c('B','B','A','A'),value=c(3,1,0,-2),stratum=c('s2','s2','s1','s1'))
  imp<-function(x,id,key)wb_import_table(b,wb_prim_obs_table(x),id,src,key)
  nr<-imp(nt,'nodes','node_id');er<-imp(et,'edges','edge_id');ar<-imp(at,'annotations','node_id')
  gr<-wb_session_run_op(wb_session_new(),b,'scwbnetworks::graph_from_edge_table',inputs=list(nodes=nr,edges=er,edge_id_column='edge_id',edge_attributes='strength'))
  op<-if(kind=='label')'graph_label_enrichment' else 'graph_numeric_autocorrelation'
  params<-if(kind=='label')list(label_column='label') else list(variables='value')
  rr<-wb_session_run_op(gr$session,b,paste0('scwbnetworks::',op),inputs=c(list(source=wb_ref_run(gr$run$run_id,'result'),annotations=ar,weight_attribute='strength',draws=99L),params))
  expected<-lapply(rr$run$outputs,function(x)x$table)
  before<-length(rr$session$runs)
  bad<-tryCatch(wb_session_run_op(rr$session,b,paste0('scwbnetworks::',op),inputs=c(list(source=wb_ref_run(gr$run$run_id,'result'),annotations=ar,weight_attribute='nonexistent',draws=99L),params)),error=identity)
  stopifnot(inherits(bad,'error'),length(rr$session$runs)==before)
  kept<-wb_session_promote_current(b,rr$session,outputs=lapply(names(expected),function(n)wb_ref_run(rr$run$run_id,n)))
  rows<-kept$promoted;tables<-list()
  for(n in names(expected)) {
    id<-rows$artifact_id[rows$run_id==rr$run$run_id&rows$output==n]
    stopifnot(length(id)==1,identical(wb_art_load(b,id)$table,expected[[n]]));tables[[id]]<-expected[[n]]
  }
  wb_session_discard(if(is.null(kept$session))rr$session else kept$session)
  stopifnot(wb_finalize_recipient_bundle(b)$ready);wb_close_bundle(b)
  saveRDS(tables,file.path(root,'expected.rds'))
  stopifnot(file.rename(file.path(root,'annotation.bundle'),file.path(root,'relocated.bundle')))
  cat(toupper(kind),'_PUBLIC_PROMOTION_FINALIZE_RELOCATE_PASS\n',sep='')
}
