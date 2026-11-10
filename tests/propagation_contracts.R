# Independent matrix equations use literal arcs, never the runner's transition helper.
test_propagation_science <- function() {
 f<-getFromNamespace('.propagate','scwbNetworks')
 validate<-getFromNamespace('.validate_rank','scwbNetworks')
 defaults<-function(...)modifyList(list(node_id_column='node_id',score_column='score',score_mode='signed',edge_mode='signed',weight_attribute='strength',sign_attribute='sign',traversal='out',restart=.2,normalization='preserve_l1',tolerance=1e-8,memory_bytes=536870912),list(...),keep.null=TRUE)
 fixture<-function(n,a,b,w=rep(1,length(a)),sign=rep(1,length(a)),direction='directed') {
  fields<-list(list(scope='edge',name='strength',field_ordinal='0',type='float64_le_hex'),list(scope='edge',name='sign',field_ordinal='1',type='int64_decimal_string'))
  values<-c(lapply(seq_along(w),function(i)list(scope='edge',field_ordinal='0',entity_ordinal=as.character(i-1L),value=scworkbench::wb_graph_encode_finite_f64(w[i])[[1L]])),lapply(seq_along(sign),function(i)list(scope='edge',field_ordinal='1',entity_ordinal=as.character(i-1L),value=as.character(sign[i]))))
  list(nodes=sprintf('n%d',seq_len(n)),edges=sprintf('e%d',seq_along(a)),inode=as.vector(rbind(sprintf('n%d',a),sprintf('n%d',b))),fields=fields,values=list(values),direction=direction)
 }
 oracle<-function(n,a,b,w,sign,s,r,direction='directed',traversal='out') {
  # Literal dense lifted matrix, independent normalizing loops and solving equation.
  A<-matrix(0,2*n,2*n)
  for(k in seq_along(a)) {
   pairs<-if(direction=='undirected'||traversal=='all')unique(rbind(c(a[k],b[k]),c(b[k],a[k]))) else if(traversal=='in')matrix(c(b[k],a[k]),1) else matrix(c(a[k],b[k]),1)
   for(j in seq_len(nrow(pairs)))for(channel in 0:1) {
    i<-pairs[j,1]+channel*n;target<-pairs[j,2]+if(sign[k]<0)(1-channel)*n else channel*n
    A[i,target]<-A[i,target]+w[k]
   }
  }
  for(i in seq_len(2*n)){if(sum(A[i,])==0)A[i,i]<-1;A[i,]<-A[i,]/sum(A[i,])}
  seed<-c(pmax(s,0),pmax(-s,0));expected<-solve(diag(2*n)-(1-r)*t(A),r*seed)
  # Additional sparse solve on the same independently constructed operator.
  sparse<-as.numeric(Matrix::solve(Matrix::Diagonal(2*n)-(1-r)*Matrix::t(Matrix::Matrix(A,sparse=TRUE)),r*seed))
  stopifnot(max(abs(expected-sparse))<1e-10)
  if(r<1&&sum(seed)>0){
   direct_graph<-igraph::graph_from_adjacency_matrix(A,mode='directed',weighted=TRUE,diag=TRUE)
   direct<-igraph::page_rank(direct_graph,algo='prpack',directed=TRUE,damping=1-r,personalized=seed/sum(seed),weights=igraph::edge_attr(direct_graph,'weight'))$vector*sum(seed)
   stopifnot(max(abs(expected-direct))<1e-7)
  }
  expected
 }
 check<-function(n,a,b,w,sign,s,r=.2,direction='directed',traversal='out') {
  g<-fixture(n,a,b,w,sign,direction);p<-defaults(restart=r,traversal=traversal)
  tab<-data.frame(node_id=g$nodes,score=s)
  out<-f(g,tab,p);wanted<-oracle(n,a,b,w,sign,s,r,direction,traversal)
  stopifnot(max(abs(c(out$node_scores$positive,out$node_scores$negative)-wanted),0)<1e-7,
    identical(out$node_scores$node_id,g$nodes),abs(sum(out$node_scores$magnitude)-sum(abs(s)))<1e-8,
    out$run_summary$normalized_error_bound_l1<=1e-8)
  rescale<-f(g,transform(tab,score=score*7),p)
  stopifnot(max(abs(rescale$node_scores$net-out$node_scores$net*7),0)<1e-7)
  flipped<-f(g,transform(tab,score=-score),p)
  stopifnot(max(abs(flipped$node_scores$positive-out$node_scores$negative),0)<1e-7,max(abs(flipped$node_scores$negative-out$node_scores$positive),0)<1e-7)
  unit<-f(g,tab,modifyList(p,list(normalization='unit_l1')))
  if(sum(abs(s)))stopifnot(max(abs(unit$node_scores$magnitude*sum(abs(s))-out$node_scores$magnitude))<1e-8)
  out
 }
 # Negative path, dangling endpoint and disconnected isolate, highly unequal input channels.
 x<-check(4,c(1,2),c(2,3),c(1,2),c(-1,-1),c(1,-10,0,3))
 # Two negative links restore sign; signed self-loop, opposing parallel signs, zeros.
 check(3,c(1,1,2,2),c(2,2,2,3),c(1,1,3,0),c(1,-1,-1,1),c(1,0,0))
 check(3,c(1,2,2),c(2,2,3),c(2,1,4),c(-1,-1,1),c(1,-2,0),direction='undirected')
 check(3,c(1,2),c(2,3),c(1,1),c(1,-1),c(0,0,2),traversal='in')
 check(3,c(1,2),c(2,3),c(1,1),c(1,-1),c(2,0,0),traversal='all')
 # Restart endpoint and small-r chain approaching absorbing state.
 check(3,c(1,2),c(2,3),c(1,1),c(1,1),c(1,0,0),r=1)
 small<-check(3,c(1,2),c(2,3),c(1,1),c(1,1),c(1,0,0),r=.001)
 stopifnot(small$node_scores$positive[3]>.997)
 # Cancellation preserves positive+negative mass, not just net output.
 cancel<-check(2,c(1,1),c(2,2),c(1,1),c(1,-1),c(1,0))
 stopifnot(abs(cancel$node_scores$net[2])<1e-12,cancel$node_scores$magnitude[2]>.7)
 # Positive lift and one layer equivalent, even with signed input option requested.
 g<-fixture(3,c(1,2),c(2,3));t<-data.frame(node_id=g$nodes,score=c(1,0,0))
 a<-f(g,t,defaults(edge_mode='unsigned',sign_attribute=NULL,score_mode='nonnegative'))
 b<-f(g,t,defaults(edge_mode='unsigned',sign_attribute=NULL,score_mode='signed'))
 stopifnot(max(abs(a$node_scores$net-b$node_scores$net))<1e-10)
 unequal<-f(g,data.frame(node_id=g$nodes,score=c(1,-10,0)),defaults(edge_mode='unsigned',sign_attribute=NULL))
 stopifnot(abs(sum(unequal$node_scores$positive)-1)<1e-9,abs(sum(unequal$node_scores$negative)-10)<1e-9)
 zero<-f(g,transform(t,score=0),defaults());stopifnot(all(zero$node_scores$magnitude==0),!zero$run_summary$backend_executed,is.na(zero$run_summary$backend_mass))
 empty<-f(g,t[FALSE,],defaults());stopifnot(all(empty$node_scores$magnitude==0))
 ng<-fixture(0,integer(),integer());e<-f(ng,data.frame(node_id=character(),score=numeric()),defaults());stopifnot(nrow(e$node_scores)==0)
 err<-function(expr,pattern){z<-tryCatch(force(expr),error=identity);stopifnot(inherits(z,'error'),grepl(pattern,conditionMessage(z),fixed=TRUE))}
 err(f(g,t,defaults(restart=0)),'Invalid restart');err(f(g,t,defaults(restart=1e-20)),'too small')
 err(f(g,t,defaults(tolerance=NA_real_)),'Invalid tolerance')
 err(f(g,rbind(t,t[1,]),defaults()),'unique');err(f(g,transform(t,node_id=c('unknown','n2','n3')),defaults()),'Unknown')
 err(f(g,transform(t,score=NA_real_),defaults()),'finite numeric')
 err(f(g,transform(t,score=-1),defaults(score_mode='nonnegative')),'Nonnegative')
 err(f(g,t,defaults(sign_attribute=NULL)),'require sign_attribute')
 err(f(g,t,defaults(weight_attribute='missing')),'Missing edge attribute')
 err(f(fixture(2,1,2,-1),data.frame(node_id='n1',score=1),defaults()),'nonnegative')
 err(f(fixture(2,1,2,1,0),data.frame(node_id='n1',score=1),defaults()),'exactly')
 err(f(fixture(2,c(1,1),c(2,2),c(1e308,1e308)),data.frame(node_id='n1',score=1),defaults()),'aggregate outgoing')
 err(validate(c(0,0),2),'aggregate')
 for(bad in list(c(Inf,1),c(-.1,1),c(NA_real_,1)))err(validate(bad,2),'Invalid')
 err(f(g,t,defaults(memory_bytes=1)),'Materialization estimate')
 missing<-g;missing$values[[1]][[1]]$value<-NULL
 err(f(missing,t,defaults()),'missing values')
 wide<-g;wide$fields[[1]]$type<-'int64_decimal_string';wide$values[[1]][[1]]$value<-'9007199254740993'
 err(f(wide,t,defaults()),'exact binary64')
 err(f(g,transform(t,score=c(1e308,1e308,0)),defaults()),'input score mass')
 err(validate(c(1e308,1e308),2),'backend result mass')
 err(f(g,t,defaults(edge_mode='unsigned')),'unsigned edges forbid')
 cat('PROPAGATION_DENSE_SPARSE_LIFT_MASS_BOUNDARY_ORACLES_PASS\n');TRUE
}
