test_community_science <- function() {
 f<-getFromNamespace('.communities','scwbNetworks')
 manifest <- jsonlite::read_json(system.file("scworkbench", "operation-pack.json", package="scwbNetworks"))
 budgets <- Filter(Negate(is.null), lapply(manifest$operations,
   function(op) op$params_schema$properties$memory_bytes))
 stopifnot(length(budgets)==10L, all(vapply(budgets, function(x) !"default" %in% names(x), logical(1))))
 check <- getFromNamespace(".memory", "scwbNetworks")
 check(885212464, NULL)
 check(885212464, 1610612736)
 stopifnot(inherits(try(check(885212464, 536870912), silent=TRUE), "try-error"))
 params<-function(...)modifyList(list(weight_attribute='w',sign_attribute=NULL,projection='undirected_only',resolution=1,beta=.01,iterations=4L,seed=17L,memory_bytes=536870912),list(...),keep.null=TRUE)
 fixture<-function(n,a,b,w=rep(1,length(a)),direction='undirected')list(nodes=sprintf('n%d',seq_len(n)),edges=sprintf('e%d',seq_along(a)),inode=as.vector(rbind(sprintf('n%d',a),sprintf('n%d',b))),direction=direction,
  fields=list(list(scope='edge',name='w',field_ordinal='0',type='float64_le_hex')),
  values=list(lapply(seq_along(w),function(i)list(scope='edge',field_ordinal='0',entity_ordinal=as.character(i-1L),value=scworkbench::wb_graph_encode_finite_f64(w[i])[[1L]]))))
 eq<-function(a,b)identical(outer(a,a,'=='),outer(b,b,'=='))
 # Two planted triangles with weak bridge, parallel evidence and selfloop; one isolate.
 a<-c(1,1,2,4,4,5,3,1,2);b<-c(2,3,3,5,6,6,4,2,2);w<-c(2,2,2,2,2,2,.01,.5,.2)
 g<-fixture(7,a,b,w);p<-params();out<-f(g,p);m<-out$memberships$community_id
 no_budget <- p
 no_budget$memory_bytes <- NULL
 stopifnot(identical(out, f(g,no_budget)))
 stopifnot(length(unique(m[1:3]))==1L,length(unique(m[4:6]))==1L,m[1]!=m[4],!m[7] %in% m[1:6],
   identical(out,f(g,p)),identical(out$memberships$node_id,g$nodes))
 # Independently derive weighted modularity from literal edge list and returned partition.
 literal_modularity<-function(m,a,b,w,resolution) {
  total<-sum(w);degree<-numeric(length(m));internal<-0
  for(i in seq_along(w)){degree[a[i]]<-degree[a[i]]+w[i];degree[b[i]]<-degree[b[i]]+w[i];if(m[a[i]]==m[b[i]])internal<-internal+w[i]}
  internal/total-resolution*sum(vapply(unique(m),function(c)(sum(degree[m==c])/(2*total))^2,numeric(1)))
 }
 stopifnot(abs(out$run_summary$modularity-literal_modularity(m,a,b,w,1))<1e-12)
 for(group in unique(m)){
  r<-out$communities[out$communities$community_id==group,]
  inside<-m[a]==group & m[b]==group;crossing<-xor(m[a]==group,m[b]==group)
  literal_strength<-sum(w*(as.numeric(m[a]==group)+as.numeric(m[b]==group)))
  stopifnot(r$nodes==sum(m==group),abs(r$internal_weight-sum(w[inside]))<1e-12,abs(r$cut_weight-sum(w[crossing]))<1e-12,abs(r$total_strength-literal_strength)<1e-12)
 }
 # Direct backend on literal input, seed scope separate from implementation helper.
 top<-igraph::make_empty_graph(6,FALSE);top<-igraph::add_edges(top,as.vector(rbind(a,b)))
 set.seed(17);direct<-igraph::cluster_leiden(top,objective_function='modularity',weights=w,resolution=1,beta=.01,n_iterations=4)
 stopifnot(eq(as.character(igraph::membership(direct)),m[1:6]))
 # Resolution checked at fixed declared values, no outcome-driven tuning.
 high<-f(g,params(resolution=10));stopifnot(nrow(high$communities)>=nrow(out$communities))
 stopifnot(abs(high$run_summary$modularity-literal_modularity(high$memberships$community_id,a,b,w,10))<1e-12)
 # Empty, edge-free, zero weights and isolate singleton treatment.
 e<-f(fixture(0,integer(),integer()),p);stopifnot(nrow(e$memberships)==0,is.na(e$run_summary$modularity))
 no<-f(fixture(3,integer(),integer()),p);stopifnot(nrow(no$communities)==3,is.na(no$run_summary$modularity))
 z<-f(fixture(3,1,2,0),p);stopifnot(nrow(z$communities)==3,z$run_summary$zero_edges==1)
 pair<-f(fixture(4,c(1,3),c(2,4)),p);stopifnot(eq(pair$memberships$community_id,c(1,1,2,2)))
 # Explicit reciprocal directed projection preserves summed strengths.
 dg<-fixture(3,c(1,2,2),c(2,1,2),c(2,3,1),'directed')
 projected<-f(dg,params(projection='sum_undirected'))
 ug<-fixture(3,c(1,2),c(2,2),c(5,1))
 reference<-f(ug,p)
 stopifnot(eq(projected$memberships$community_id,reference$memberships$community_id),identical(projected$communities,reference$communities),projected$run_summary$total_weight==6)
 # Existing RNG helper must restore caller RNG even for stochastic algorithm.
 set.seed(876);state<-.Random.seed;invisible(f(g,p));stopifnot(identical(state,.Random.seed))
 err<-function(expr,pattern){e<-tryCatch(force(expr),error=identity);stopifnot(inherits(e,'error'),grepl(pattern,conditionMessage(e),fixed=TRUE))}
 err(f(dg,p),'explicit sum_undirected');err(f(g,params(sign_attribute='sign')),'Signed graphs')
 err(f(fixture(2,1,2,-1),p),'nonnegative');err(f(g,params(resolution=0)),'Invalid resolution')
 err(f(g,params(iterations=0)),'Invalid iterations');err(f(g,params(iterations=1.5)),'integer')
 err(f(fixture(2,1,2,1e308),p),'total strength overflow')
 err(f(fixture(2,1,2,1e-310),p),'effective resolution')
 err(f(fixture(2,1,2,1e250),params(resolution=1e-100)),'effective resolution')
 err(f(g,params(memory_bytes=1)),'Materialization estimate')
 cat('LEIDEN_LITERAL_MODULARITY_PARTITION_PROJECTION_BOUNDARY_ORACLES_PASS\n');TRUE
}
