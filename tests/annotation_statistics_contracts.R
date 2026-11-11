# Independent tiny-graph arithmetic, exhaustive label assignments, negative cases.
.annotation_test_graph <- function(nodes,a,b,direction='undirected',w=NULL) {
  top<-igraph::make_empty_graph(length(nodes),directed=direction=='directed')
  if(length(a))top<-igraph::add_edges(top,as.vector(rbind(a,b)))
  g<-list(nodes=nodes,edges=if(length(a))paste0('e',seq_along(a)) else character(),inode=as.vector(rbind(nodes[a],nodes[b])),direction=direction,topology=top,fields=list(),values=list())
  if(!is.null(w)) {
    g$fields<-list(list(scope='edge',name='strength',type='float64_le_hex',field_ordinal='0'))
    g$values<-list(lapply(seq_along(w),function(i)list(scope='edge',field_ordinal='0',entity_ordinal=as.character(i-1L),value=scworkbench::wb_graph_encode_finite_f64(w[i])[[1L]])))
  }
  g
}
.annotation_test_params <- function(...) modifyList(list(draws=1999L,seed=42L,memory_bytes=2147483647,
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
  for(scale in c(1e-20,1e20)) {
    scaled<-f(gg(ids,c(1,1,1),c(1,2,2),w=c(2,3,4)*scale),ut,.annotation_test_params(weight_attribute='strength',draws=99L))
    stopifnot(identical(scaled$pairs$inference_status,z$pairs$inference_status),
      identical(scaled$pairs$p_two_sided,z$pairs$p_two_sided),
      max(abs(scaled$pairs$observed_mass/scale-z$pairs$observed_mass))<1e-12)
  }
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

test_numeric_autocorrelation_science <- function() {
  stopifnot(requireNamespace('spdep',quietly=TRUE))
  f<-getFromNamespace('.numeric_autocorrelation','scwbNetworks');gg<-.annotation_test_graph
  p<-.annotation_test_params(variables=c('x','affine','constant'),normalization='row',draws=999L)
  ids<-c('P12345','cell:B','node-z','isolated');g<-gg(ids,c(1,2,1),c(2,3,2),w=c(2,3,1))
  x<-c(-2,0,1,3);t<-data.frame(node_id=ids,x=x,affine=10-2*x,constant=1)
  for(norm in c('row','raw')) {
    p$normalization<-norm;p$weight_attribute<-'strength';out<-f(g,t,p)
    w<-matrix(0,4,4);w[1,2]<-w[2,1]<-3;w[2,3]<-w[3,2]<-3
    lw<-spdep::mat2listw(w,style=if(norm=='row')'W' else 'B',zero.policy=TRUE)
    # General strengths: create listw with raw neighbour/weight vectors.
    if(norm=='raw') {
      nb<-spdep::mat2listw(w,style='W',zero.policy=TRUE)$neighbours
      glist<-lapply(seq_len(nrow(w)),function(i) {j<-nb[[i]];if(identical(j,0L))numeric() else w[i,j]})
      lw<-spdep::nb2listw(nb,glist=glist,style='B',zero.policy=TRUE)
    }
    oracle<-spdep::moran(x,lw,n=4,S0=spdep::Szero(lw),zero.policy=TRUE)$I
    loc<-spdep::localmoran(x,lw,zero.policy=TRUE,mlvar=TRUE,adjust.x=FALSE)[,'Ii']
    stopifnot(abs(out$statistics$observed_I[1]-oracle)<1e-12,
      max(abs(out$local_contributions$local_I[1:4]-loc))<1e-12,
      abs(out$statistics$observed_I[1]-out$statistics$observed_I[2])<1e-12,
      abs(mean(loc)-spdep::Szero(lw)/4*oracle)<1e-12,
      out$statistics$inference_status[3]=='undefined_constant',is.na(out$statistics$p_two_sided[3]),
      out$statistics$isolates[1]==1)
    for(scale in c(1e-20,1e20)) {
      scaled<-f(gg(ids,c(1,2,1),c(2,3,2),w=c(2,3,1)*scale),t,p)
      stopifnot(max(abs(scaled$statistics$observed_I[1:2]-out$statistics$observed_I[1:2]))<1e-12,
        identical(scaled$statistics$p_two_sided,out$statistics$p_two_sided))
    }
    set.seed(234);old<-.Random.seed;again<-f(g,t,p)
    stopifnot(identical(old,.Random.seed),identical(again,out))
    revt<-t[4:1,];stopifnot(identical(f(g,revt,p),out))
    # All 24 permutations are an independent tiny oracle for moments and tails.
    permute<-function(a)if(length(a)==1)list(a) else unlist(lapply(seq_along(a),function(i)lapply(permute(a[-i]),function(z)c(a[i],z))),recursive=FALSE)
    raww<-if(norm=='row'){d<-rowSums(w);w/pmax(d,1)} else w
    exact<-vapply(permute(1:4),function(ix){z<-x[ix]-mean(x);4/sum(raww)*sum(raww*outer(z,z))/sum(z*z)},numeric(1))
    obs<-out$statistics$observed_I[1]
    stopifnot(abs(out$statistics$null_mean[1]-mean(exact))<.06,
      abs(out$statistics$p_upper[1]-mean(exact>=obs-1e-12))<.06)
  }
  # Hand path: z=(-1,0,1), raw and row lag products sum zero => I=0.
  hand<-f(gg(ids[1:3],1:2,2:3),data.frame(node_id=ids[1:3],x=1:3),
    .annotation_test_params(variables='x',normalization='row',draws=99L))
  stopifnot(hand$statistics$observed_I==0,all(hand$local_contributions$inference=='descriptive_only_no_local_test'))
  # Order invariance in both graph and annotation axes.
  rg<-gg(rev(ids),c(4,3,4),c(3,2,3),w=c(2,3,1))
  p$variables<-'x';out<-f(g,t,p);reordered<-f(rg,t,p)
  stopifnot(abs(out$statistics$observed_I-reordered$statistics$observed_I)<1e-12)
  err<-function(ggg=g,tt=t,pp=p)inherits(tryCatch(f(ggg,tt,pp),error=identity),'error')
  dg<-g;dg$direction<-'directed'
  stopifnot(err(dg),err(gg(ids,1,1)),err(tt=transform(t,x=Inf)),err(tt=transform(t,x=NaN)),
    err(tt=t[-1,]),err(tt=rbind(t,t[1,])),err(tt=transform(t,node_id=c(ids[1:3],'extra'))),
    err(pp=modifyList(p,list(weight_attribute='absent'))),
    err(gg(ids,1,2,w=-1)),err(pp=modifyList(p,list(variables=c('x','x')))))
  zero<-f(gg(ids,integer(),integer()),t,modifyList(p,list(weight_attribute=NULL),keep.null=TRUE))
  stopifnot(zero$statistics$inference_status=='undefined_zero_total_weight',is.na(zero$statistics$observed_I))
  small<-f(gg(ids[1:2],1,2),t[1:2,],modifyList(p,list(weight_attribute=NULL),keep.null=TRUE))
  stopifnot(small$statistics$inference_status=='undefined_small_domain')
  missing<-t;missing$x[1]<-NA_real_;omit<-f(g,missing,modifyList(p,list(missing='omit')))
  stopifnot(omit$summary$excluded_nodes==1,omit$statistics$n==3)
  locked<-f(g,transform(t,stratum=node_id),modifyList(p,list(stratum_column='stratum')))
  stopifnot(locked$statistics$movable_nodes==0,is.na(locked$statistics$p_two_sided))
  for(scale in c(1e-20,1e20)) {
    scaled<-f(g,transform(t,x=x*scale),p)
    stopifnot(abs(scaled$statistics$observed_I-out$statistics$observed_I)<1e-12,
      identical(scaled$statistics$p_two_sided,out$statistics$p_two_sided))
  }
  for(scale in c(1e-200,-1e-200,1e-161,-1e-161)) {
    tiny<-tryCatch(f(g,transform(t,x=x*scale),p),error=identity)
    stopifnot(inherits(tiny,'error'),grepl('underflow',conditionMessage(tiny)))
  }
  empty<-f(gg(character(),integer(),integer()),t[FALSE,],modifyList(p,list(weight_attribute=NULL),keep.null=TRUE))
  stopifnot(empty$statistics$n==0L,empty$statistics$inference_status=='undefined_small_domain',
    nrow(empty$local_contributions)==0L,is.character(empty$local_contributions$node_id),
    is.double(empty$local_contributions$local_I),nrow(empty$node_domain)==0L)
  # A genuinely moving within-stratum null, with one locked singleton.
  st<-f(g,transform(t,stratum=c('pair','pair','a','b')),modifyList(p,list(stratum_column='stratum')))
  stopifnot(st$statistics$movable_nodes==2,st$summary$singleton_strata==2)
  cat('NUMERIC_MORAN_SPDEP_SCIENCE_PASS\n')
}
