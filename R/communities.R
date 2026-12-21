.community_topology <- function(g,p) {
  if(!is.null(p$sign_attribute)).fail('Signed graphs are unsupported by modularity Leiden')
  if(!p$projection %in% c('undirected_only','sum_undirected')).fail('Unsupported community projection')
  if(g$direction=='directed'&&p$projection!='sum_undirected').fail('Directed graph requires explicit sum_undirected projection')
  weight<-.edge_numeric(g,p$weight_attribute)
  if(any(weight<0)).fail('Community edge strengths must be nonnegative')
  total<-.finite_sum(weight,'community total weight')
  if(!is.finite(2*total)).fail('Community total strength overflow')
  keep<-which(weight>0);n<-length(g$nodes)
  odd<-2L*keep-1L
  endpoints<-if(!is.null(g$src)) as.vector(rbind(g$src[keep],g$dst[keep])) else match(g$inode[as.vector(rbind(odd,odd+1L))],g$nodes)
  top<-igraph::make_empty_graph(n,directed=FALSE)
  if(length(keep)) {
    top<-igraph::add_edges(top,endpoints)
    top<-igraph::set_edge_attr(top,'strength',value=weight[keep])
    top<-igraph::simplify(top,remove.multiple=TRUE,remove.loops=FALSE,edge.attr.comb=list(strength='sum','ignore'))
    w<-igraph::edge_attr(top,'strength')
    if(any(!is.finite(w))).fail('Community parallel weight overflow')
  } else w<-numeric()
  list(topology=top,weights=w,input_zero_edges=sum(weight==0),total=total)
}
.communities <- function(g,p) {
  .scalar(p$resolution,'resolution',0,Inf,TRUE);.scalar(p$beta,'beta',0,Inf,TRUE)
  .scalar(p$iterations,'iterations',1,100);if(p$iterations!=floor(p$iterations)).fail('iterations must be integer')
  .scalar(p$seed,'seed',0,2147483647);if(p$seed!=floor(p$seed)).fail('seed must be integer')
  .memory(as.numeric(object.size(g))*2+length(g$nodes)*2048+length(g$edges)*2048,p$memory_bytes)
  input<-.community_topology(g,p);top<-input$topology;w<-input$weights;n<-length(g$nodes)
  strength<-igraph::strength(top,weights=w,loops=TRUE)
  if(any(!is.finite(strength))||!is.finite(sum(strength))).fail('Community aggregate strength overflow')
  active<-which(strength>0);isolates<-which(strength==0)
  membership<-integer(n)
  if(length(active)) {
    active_top<-igraph::induced_subgraph(top,active)
    aw<-igraph::edge_attr(active_top,'strength')
    # igraph's modularity wrapper derives this same strength sum and quotient.
    # Check its actual scale, but pass the original resolution to avoid scaling twice.
    active_strength<-.finite_sum(igraph::strength(active_top,weights=aw),'active Leiden strength',TRUE)
    effective_resolution<-p$resolution/active_strength
    if(!is.finite(effective_resolution)||effective_resolution<=0).fail('Leiden effective resolution must be finite and positive')
    found<-.with_rng(p$seed,igraph::cluster_leiden(active_top,objective_function='modularity',weights=aw,resolution=p$resolution,
      beta=p$beta,n_iterations=p$iterations,initial_membership=NULL,vertex_weights=NULL))
    if(!is.null(found$quality)&&(!is.numeric(found$quality)||length(found$quality)!=1L||!is.finite(found$quality))).fail('Nonfinite or invalid Leiden backend quality')
    membership[active]<-as.integer(igraph::membership(found))
  }
  if(length(isolates))membership[isolates]<-max(c(membership,0L))+seq_along(isolates)
  canonical<-match(membership,unique(membership));labels<-sprintf('community.%06d',canonical)
  k<-length(unique(canonical));internal<-numeric(k);cut<-numeric(k)
  edges<-igraph::as_edgelist(top,names=FALSE)
  if(length(w)) {
    ca<-canonical[edges[,1L]];cb<-canonical[edges[,2L]];same<-ca==cb
    internal<-.accumulate(w[same],ca[same],k)
    cut<-.accumulate(c(w[!same],w[!same]),c(ca[!same],cb[!same]),k)
  }
  total_strength<-.accumulate(strength,canonical,k)
  sizes<-tabulate(canonical,nbins=k)
  objective<-if(input$total>0)sum(internal/input$total-p$resolution*(total_strength/(2*input$total))^2) else NA_real_
  if(input$total>0&&!is.finite(objective)).fail('Nonfinite modularity objective')
  list(memberships=data.frame(node_id=g$nodes,community_id=labels,stringsAsFactors=FALSE),
    communities=data.frame(community_id=sprintf('community.%06d',seq_len(k)),nodes=as.integer(sizes),internal_weight=internal,cut_weight=cut,total_strength=total_strength,stringsAsFactors=FALSE),
    run_summary=data.frame(method='Leiden',backend='igraph::cluster_leiden',backend_version=as.character(utils::packageVersion('igraph')),objective='modularity',
      resolution=p$resolution,beta=p$beta,seed=as.integer(p$seed),requested_iterations=as.integer(p$iterations),backend_executed=length(active)>0,convergence_available=FALSE,
      modularity=objective,nodes=n,communities=k,input_edges=length(g$edges),projected_positive_edges=length(w),zero_edges=input$input_zero_edges,isolates=length(isolates),
      projection=p$projection,weight_attribute=if(is.null(p$weight_attribute))NA_character_ else p$weight_attribute,
      total_weight=input$total,memory_estimate_bytes=as.numeric(object.size(g))*2+n*2048+length(g$edges)*2048,stringsAsFactors=FALSE))
}
.graph_communities <- function(readers,writers,params,context) {
  g<-.read_graph(readers$source(),params$memory_bytes,compact=TRUE,weight_attribute=params$weight_attribute)
  out<-.communities(g,params)
  for(n in names(out)).table(writers,n,out[[n]])
  invisible(NULL)
}
