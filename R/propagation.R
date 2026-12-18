# Scientific transformations of SDK-issued values. No storage or stage authority.
.scalar <- function(x, name, lower=-Inf, upper=Inf, open_lower=FALSE) {
  if(!is.numeric(x)||length(x)!=1L||!is.finite(x)||x>upper||
     if(open_lower)x<=lower else x<lower) .fail(paste('Invalid',name))
  invisible(x)
}
.finite_sum <- function(x,name,positive=FALSE) {
  z<-sum(x)
  if(!is.finite(z)||(positive&&z<=0)) .fail(paste('Nonfinite or nonpositive aggregate',name))
  z
}
# Selected typed values only; unselected graph fields never become implicit weights.
.edge_numeric <- function(g,name,default=1) {
  if(is.null(name))return(rep(default,length(g$edges)))
  if (identical(name, g$selected_weight$name)) return(g$selected_weight$values)
  f <- .numeric_field(g, name)
  out<-rep(NA_real_,length(g$edges))
  for(chunk in g$values)for(r in chunk)if(r$scope=='edge'&&r$field_ordinal==f$field_ordinal)
    out[as.integer(r$entity_ordinal)+1L] <- .numeric_value(r$value, f$type)
  if(any(!is.finite(out))).fail('Selected edge attribute must be finite and complete')
  out
}
.numeric_field <- function(g, name) {
  fields<-Filter(function(f)f$scope=='edge'&&f$name==name,g$fields)
  if(length(fields)!=1L).fail(paste('Missing edge attribute',name))
  f<-fields[[1L]]
  if(!f$type %in% c('float64_le_hex','int64_decimal_string')).fail('Selected edge attribute must be numeric')
  f
}
.numeric_value <- function(value, type) {
  if(is.null(value)).fail('Selected edge attribute has missing values')
  if(type=='int64_decimal_string') {
    text<-sub('^-','',value);boundary<-'9007199254740992'
    if(nchar(text)>16L||(nchar(text)==16L&&text>boundary)).fail('Selected int64 exceeds exact binary64 range')
    x<-as.numeric(value);if(!is.finite(x)||abs(x)>2^53).fail('Selected int64 exceeds exact binary64 range');x
  } else readBin(as.raw(strtoi(substring(value,seq(1,15,2),seq(2,16,2)),16L)),double(),n=1L,size=8L,endian='little')
}
.accumulate <- function(value,index,n) {
  out<-numeric(n)
  if(length(index)){a<-rowsum(value,index,reorder=FALSE);out[as.integer(rownames(a))]<-a[,1L]}
  out
}
.arcs <- function(g,weight_attribute,traversal='out',sign_attribute=NULL) {
  w<-.edge_numeric(g,weight_attribute)
  if(any(w<0)).fail('Edge strengths must be nonnegative')
  sign<-if(is.null(sign_attribute))rep(1,length(w)) else .edge_numeric(g,sign_attribute)
  if(any(!sign %in% c(-1,1))).fail('Edge signs must be exactly -1 or +1')
  odd<-if(length(w))seq.int(1L,2L*length(w),2L) else integer()
  a<-match(g$inode[odd],g$nodes);b<-match(g$inode[odd+1L],g$nodes)
  if(g$direction=='directed'&&traversal=='in'){tmp<-a;a<-b;b<-tmp}
  reverse<-if(g$direction=='undirected'||traversal=='all')which(a!=b) else integer()
  result<-list(from=c(a,b[reverse]),to=c(b,a[reverse]),weight=c(w,w[reverse]),sign=c(sign,sign[reverse]))
  keep<-result$weight>0
  lapply(result,function(x)x[keep])
}
.propagation_params <- function(p) {
  .scalar(p$restart,'restart',0,1,TRUE)
  if(1-p$restart>=1).fail('restart is too small for representable damping below one')
  .scalar(p$tolerance,'tolerance',1e-12,1e-3)
  if(!p$score_mode %in% c('nonnegative','signed')||!p$edge_mode %in% c('unsigned','signed')||
     !p$traversal %in% c('in','out','all')||!p$normalization %in% c('preserve_l1','unit_l1')).fail('Unsupported propagation mode')
  if((p$edge_mode=='signed')==is.null(p$sign_attribute)).fail('Signed edges require sign_attribute; unsigned edges forbid it')
}
.validate_rank <- function(x,n) {
  if(!is.numeric(x)||length(x)!=n||any(!is.finite(x))||any(x < -1e-14)).fail('Invalid PRPACK result')
  .finite_sum(x,'backend result mass',TRUE)
  adjustment<-sum(abs(pmin(x,0)));x<-pmax(x,0)
  mass<-.finite_sum(x,'nonnegative backend result mass',TRUE)
  list(value=x/mass,adjustment=adjustment,backend_mass=mass)
}
.propagate <- function(g,scores,p) {
  .propagation_params(p)
  ids<-.ids(.column(scores,p$node_id_column),TRUE)
  values<-.column(scores,p$score_column)
  if(!is.numeric(values)||is.object(values)||any(!is.finite(values))).fail('Scores must be finite numeric values')
  if(any(!ids %in% g$nodes)).fail('Unknown score node IDs')
  if(p$score_mode=='nonnegative'&&any(values<0)).fail('Nonnegative scores required')
  n<-length(g$nodes);v<-numeric(n);v[match(ids,g$nodes)]<-values
  mass<-.finite_sum(abs(v),'input score mass')
  lifted<-p$edge_mode=='signed'||p$score_mode=='signed';states<-if(lifted)2*n else n
  .memory(as.numeric(object.size(g))*2+length(g$edges)*(if(lifted)4096 else 2048)+states*2048,p$memory_bytes)
  a<-.arcs(g,p$weight_attribute,p$traversal,p$sign_attribute)
  original_arcs<-length(a$from)
  if(lifted){neg<-a$sign<0;from<-c(a$from,a$from+n);to<-c(a$to+ifelse(neg,n,0),a$to+ifelse(neg,0,n));weight<-rep(a$weight,2)}
  else {from<-a$from;to<-a$to;weight<-a$weight}
  strength<-.accumulate(weight,from,states)
  if(any(!is.finite(strength))).fail('Nonfinite aggregate outgoing strength')
  .finite_sum(weight,'total transition strength')
  dangling<-which(strength==0)
  from<-c(from,dangling);to<-c(to,dangling);weight<-c(weight,rep(1,length(dangling)))
  strength[dangling]<-1
  .memory(as.numeric(object.size(g))*2+length(from)*1024+states*1024,p$memory_bytes)
  probability<-weight/strength[from]
  seed<-if(lifted)c(pmax(v,0),pmax(-v,0)) else v
  if(mass>0)seed<-seed/mass
  adjustment<-0;backend_mass<-NA_real_;backend_executed<-FALSE
  f<-seed
  if(states&&mass>0&&p$restart<1) {
    topology<-igraph::make_empty_graph(states,directed=TRUE)
    topology<-igraph::add_edges(topology,as.vector(rbind(from,to)))
    rank<-.validate_rank(igraph::page_rank(topology,algo='prpack',directed=TRUE,damping=1-p$restart,personalized=seed,weights=weight)$vector,states)
    f<-rank$value;adjustment<-rank$adjustment;backend_mass<-rank$backend_mass;backend_executed<-TRUE
  }
  residual<-sum(abs(f-p$restart*seed-(1-p$restart)*.accumulate(f[from]*probability,to,states)))
  bound<-residual/p$restart
  if(!is.finite(bound)||bound>p$tolerance).fail('PRPACK fixed-point error bound exceeds tolerance')
  scale<-if(p$normalization=='preserve_l1')mass else as.numeric(mass>0)
  absolute_bound<-bound*scale
  if(!is.finite(absolute_bound)).fail('Absolute output error bound overflow')
  pos<-f[seq_len(n)]*scale;neg<-if(lifted)f[n+seq_len(n)]*scale else numeric(n)
  if(any(!is.finite(c(pos,neg,pos+neg)))).fail('Propagated output overflow')
  out<-data.frame(node_id=g$nodes,input_score=v,positive=pos,negative=neg,net=pos-neg,magnitude=pos+neg,stringsAsFactors=FALSE)
  summary<-data.frame(method='random_walk_with_restart',backend='igraph::page_rank/prpack',backend_version=as.character(utils::packageVersion('igraph')),
    restart=p$restart,damping=1-p$restart,score_mode=p$score_mode,edge_mode=p$edge_mode,traversal=p$traversal,
    normalization=p$normalization,weight_attribute=if(is.null(p$weight_attribute))NA_character_ else p$weight_attribute,
    sign_attribute=if(is.null(p$sign_attribute))NA_character_ else p$sign_attribute,nodes=n,input_edges=length(g$edges),original_positive_arcs=original_arcs,
    lifted=lifted,states=states,transition_arcs=length(from),dangling_states=length(dangling),input_l1=mass,
    positive_mass=.finite_sum(pos,'positive output mass'),negative_mass=.finite_sum(neg,'negative output mass'),combined_mass=.finite_sum(pos+neg,'combined output mass'),net_mass=.finite_sum(pos-neg,'net output mass'),
    normalized_residual_l1=residual,normalized_error_bound_l1=bound,absolute_error_bound_l1=absolute_bound,tolerance=p$tolerance,
    backend_executed=backend_executed,backend_mass=backend_mass,negative_rounding_adjustment=adjustment,iterations_available=FALSE,
    memory_estimate_bytes=as.numeric(object.size(g))*2+length(from)*1024+states*1024,stringsAsFactors=FALSE)
  list(node_scores=out,run_summary=summary)
}
.graph_propagate <- function(readers,writers,params,context) {
  g<-.read_graph(readers$source(),params$memory_bytes)
  out<-.propagate(g,readers$scores()$table,params)
  for(n in names(out)).table(writers,n,out[[n]])
  invisible(NULL)
}
