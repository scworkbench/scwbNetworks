# Only scientific values cross these helpers; core owns all stage and storage authority.
register_operation_pack <- function() {
  scworkbench::wb_operation_pack_register(
    system.file("scworkbench", "operation-pack.json", package="scwbNetworks"),
    list(`scwbnetworks::graph_from_edge_table`=.graph_from_edge_table,
         `scwbnetworks::graph_from_neighbors`=.graph_from_neighbors,
         `scwbnetworks::communities_to_cells`=.communities_to_cells,
         `scwbnetworks::graph_subgraph`=.graph_subgraph,
         `scwbnetworks::graph_connectivity_test`=.graph_connectivity_test,
         `scwbnetworks::graph_label_enrichment`=.graph_label_enrichment,
         `scwbnetworks::graph_numeric_autocorrelation`=.graph_numeric_autocorrelation,
         `scwbnetworks::graph_propagate`=.graph_propagate,
         `scwbnetworks::graph_communities`=.graph_communities,
         `scwbnetworks::graph_node_metrics`=.graph_node_metrics,
         `scwbnetworks::network_compare`=.network_compare_runner))
}
.fail <- function(x) stop(x, call.=FALSE)
.ids <- function(x, unique=FALSE) {
  if(is.list(x) && all(vapply(x,function(v)is.character(v)&&length(v)==1L,logical(1)))) x<-as.character(unlist(x,use.names=FALSE))
  if (!is.character(x) || anyNA(x) || any(!nzchar(x)) ||
      any(nchar(x,type="bytes")>256L) || any(!validUTF8(x)) ||
      any(grepl("[[:cntrl:]]",x))) .fail("IDs must be nonmissing UTF-8 strings, 1..256 bytes, without controls")
  if(unique && anyDuplicated(x)) .fail("IDs must be unique")
  x
}
.memory <- function(bytes, limit) {
  if (is.null(limit)) return(invisible(NULL))
  if(!is.finite(bytes) || bytes>limit) .fail(sprintf("Materialization estimate %.0f bytes exceeds memory_bytes %.0f",bytes,limit))
}
.table <- function(writers,name,x) writers$write_terminal_primitive(name,
  scworkbench::wb_prim_obs_table(x,paste0("network_",name),"generic"))
.column <- function(t,n) {
  if(length(n)!=1L || !n %in% names(t)) .fail(paste("Missing column",n))
  t[[n]]
}
.attrs <- function(t,columns) {
  columns <- as.character(unlist(columns,use.names=FALSE))
  if(anyDuplicated(columns) || !all(columns %in% names(t))) .fail("Attribute columns must be unique existing columns")
  lapply(columns,function(name) {
    v <- t[[name]]
    if(is.object(v) || !is.atomic(v)) .fail("Unsupported attribute column class")
    if(is.double(v) && any(is.nan(v)|is.infinite(v))) .fail("Attributes reject NaN and infinite values")
    type <- switch(typeof(v),logical="bool",integer="int64_decimal_string",double="float64",character="utf8",
      .fail("Unsupported attribute type"))
    list(name=name,type=type,nullable=anyNA(v),values=if(is.integer(v)) as.character(v) else v)
  })
}
.graph_from_edge_table <- function(readers,writers,params,context) {
  e<-readers$edges()$table
  nt<-if(!is.null(context$inputs$nodes)) readers$nodes()$table else NULL
  .publish_edges(e, nt, writers, params)
}
.publish_edges <- function(e, nt, writers, params) {
  s<-.ids(.column(e,params$source_column));t<-.ids(.column(e,params$target_column))
  n<-if(is.null(nt)) unique(as.vector(rbind(s,t))) else .ids(.column(nt,params$node_id_column),TRUE)
  if(any(!s %in% n)|any(!t %in% n)) .fail("Unknown endpoint in explicit node table")
  id<-if(!is.null(params$edge_id_column)) .ids(.column(e,params$edge_id_column),TRUE) else sprintf("edge.%09d",seq_len(nrow(e)))
  if(is.null(nt)&&length(params$node_attributes)) .fail("node_attributes require a node table")
  .memory(as.numeric(object.size(e))+as.numeric(object.size(nt))+length(n)*256+nrow(e)*1024,params$memory_bytes)
  g <- scworkbench::wb_prim_graph(n,id,match(s,n),match(t,n),params$direction,
    node_attributes=if(is.null(nt)) list() else .attrs(nt,params$node_attributes),
    edge_attributes=.attrs(e,params$edge_attributes))
  writers$write_graph("result",g)
  .table(writers,"import_summary",data.frame(nodes=length(n),edges=length(id),loops=sum(s==t),direction=params$direction,
    generated_edge_ids=is.null(params$edge_id_column),stringsAsFactors=FALSE))
  invisible(NULL)
}
.read_graph <- function(reader,limit,compact=FALSE,weight_attribute=NULL) {
  value <- reader$read_columns()
  if(length(value$associations)) .fail("Bound graphs unsupported by this operation")
  x <- value$content
  g <- list(direction=x$direction_mode,nodes=x$nodes,edges=x$edges,src=x$src,dst=x$dst,attributes=x$attributes)
  .memory(as.numeric(object.size(g))*3,limit)
  if (!compact) {
    g$topology <- igraph::make_empty_graph(length(x$nodes),directed=g$direction=="directed")
    if(length(x$edges)) g$topology <- igraph::add_edges(g$topology,as.vector(rbind(x$src,x$dst)))
  }
  g
}
.write_subset <- function(g,keep,writers) {
  es <- keep[g$src] & keep[g$dst]
  ns <- which(keep)
  subset_fields <- function(fields,at) lapply(fields,function(f){f$values <- f$values[at]; f})
  value <- scworkbench::wb_prim_graph(g$nodes[keep],g$edges[es],match(g$src[es],ns),match(g$dst[es],ns),
    g$direction,g$attributes$graph,subset_fields(g$attributes$node,keep),subset_fields(g$attributes$edge,es))
  writers$write_graph("result",value)
  invisible(NULL)
}
.selection <- function(ids,g,unknown) {
  ids<-.ids(ids);missing<-setdiff(unique(ids),g$nodes)
  if(length(missing)&&unknown=="error") .fail("Unknown node IDs")
  list(index=which(g$nodes %in% ids),unknown=length(missing),duplicates=length(ids)-length(unique(ids)),requested=length(ids))
}
.graph_subgraph <- function(readers,writers,params,context) {
  g<-.read_graph(readers$source(),params$memory_bytes)
  s<-.selection(params$node_ids,g,params$unknown)$index
  if(params$hops>0 && length(s)) {
    keep<-logical(length(g$nodes))
    for(seed in s)keep[as.integer(igraph::ego(g$topology,order=params$hops,nodes=seed,mode=params$mode)[[1L]])]<-TRUE
    s<-which(keep)
  }
  .write_subset(g,seq_along(g$nodes)%in%s,writers)
}
.stats <- function(topology,ids) {
  if(!length(ids))return(c(nodes=0,internal_edges=0,components=0,largest_component=0))
  x<-igraph::induced_subgraph(topology,ids);c<-igraph::components(x)
  c(nodes=length(ids),internal_edges=igraph::ecount(x),components=c$no,largest_component=max(c$csize))
}
.with_rng <- function(seed,code) {
  oldkind<-RNGkind();had<-exists(".Random.seed",.GlobalEnv,inherits=FALSE)
  if(had)oldseed<-get(".Random.seed",.GlobalEnv)
  on.exit({do.call(RNGkind,as.list(oldkind));if(had)assign(".Random.seed",oldseed,.GlobalEnv) else if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))rm(".Random.seed",envir=.GlobalEnv)})
  RNGkind("Mersenne-Twister","Inversion","Rejection");set.seed(seed);force(code)
}
.connectivity <- function(g,params) {
  if(g$direction=="directed" && params$projection!="simple_undirected") .fail("Directed graph requires explicit simple_undirected projection")
  top<-if(igraph::is_directed(g$topology))igraph::as_undirected(g$topology,mode="collapse") else g$topology
  top<-igraph::simplify(top,remove.multiple=TRUE,remove.loops=TRUE)
  deg<-igraph::degree(top);bin<-floor(log2(deg+1))
  s<-.selection(params$node_ids,g,params$unknown)
  bg<-if(length(params$background_ids)) .selection(params$background_ids,g,params$unknown) else list(index=seq_along(g$nodes),unknown=0L,duplicates=0L,requested=length(g$nodes))
  ineligible<-setdiff(s$index,bg$index)
  if(length(ineligible)&&params$unknown=="error") .fail("Selected IDs outside eligible background")
  selected<-intersect(s$index,bg$index);pool<-if(params$exclude_selected)setdiff(bg$index,selected) else bg$index
  bins<-sort(unique(c(bin[selected],bin[pool])))
  groups<-lapply(bins,function(b)pool[bin[pool]==b]);need<-vapply(bins,function(b)sum(bin[selected]==b),integer(1))
  available<-lengths(groups)
  if(any(need>available)) .fail("Infeasible degree-stratified matching; no relaxation performed")
  .memory(as.numeric(object.size(g))*3+params$draws*length(selected)*256+params$draws*512,params$memory_bytes)
  observed<-.stats(top,selected)
  draws<-.with_rng(params$seed,lapply(seq_len(params$draws),function(i) {
    ix<-unlist(lapply(seq_along(groups),function(j) {p<-groups[[j]];if(!need[j])integer() else p[sample.int(length(p),need[j],replace=FALSE)]}),use.names=FALSE)
    sort(ix)
  }))
  null<-do.call(rbind,lapply(seq_along(draws),function(i) {
    d<-draws[[i]];st<-.stats(top,d)
    data.frame(draw_id=as.integer(i),nodes=as.integer(st[1]),internal_edges=as.integer(st[2]),components=as.integer(st[3]),largest_component=as.integer(st[4]),
      mean_degree=if(length(d))mean(deg[d]) else 0,degree_mean_difference=if(length(d))mean(deg[d])-mean(deg[selected]) else 0,row.names=NULL)
  }))
  membership<-data.frame(draw_id=rep(seq_along(draws),lengths(draws)),node_id=g$nodes[unlist(draws,use.names=FALSE)],
    stratum=as.integer(bin[unlist(draws,use.names=FALSE)]),degree=as.integer(deg[unlist(draws,use.names=FALSE)]),stringsAsFactors=FALSE)
  strata<-data.frame(stratum=as.integer(bins),requested=as.integer(need),available=as.integer(available),
    observed_mean_degree=vapply(bins,function(b){d<-deg[selected[bin[selected]==b]];if(length(d))mean(d) else NA_real_},numeric(1)))
  exceed<-sum(null$largest_component>=observed[4]);pv<-(1+exceed)/(1+params$draws)
  odd<-if(length(g$inode))seq.int(1L,length(g$inode),by=2L) else integer()
  selected_edges<-sum(g$inode[odd] %in% g$nodes[selected] & g$inode[odd+1L] %in% g$nodes[selected])
  loops<-sum(igraph::which_loop(g$topology))
  summary<-data.frame(nodes=as.integer(observed[1]),internal_edges=as.integer(observed[2]),components=as.integer(observed[3]),largest_component=as.integer(observed[4]),
    primary_statistic="largest_component",empirical_p=pv,exceedances=as.integer(exceed),draws=as.integer(params$draws),seed=as.integer(params$seed),
    tail="upper_inclusive_plus_one",rng="Mersenne-Twister/Inversion/Rejection",eligible=length(bg$index),draw_pool=length(pool),exclude_selected=params$exclude_selected,
    selected_requested=s$requested,selected_duplicates=s$duplicates,selected_unknown=s$unknown,selected_ineligible=length(ineligible),
    background_unknown=bg$unknown,background_duplicates=bg$duplicates,projection="simple_undirected",input_edges=length(g$edges),simple_edges=igraph::ecount(top),loops_removed=as.integer(loops),parallel_edges_collapsed=as.integer(length(g$edges)-loops-igraph::ecount(top)),selected_input_edges=as.integer(selected_edges),
    mean_degree=if(length(selected))mean(deg[selected]) else 0,null_mean_largest_component=mean(null$largest_component),
    lcc_effect=unname(observed[4])-mean(null$largest_component),stringsAsFactors=FALSE,row.names=NULL)
  list(summary=summary,null_stats=null,null_membership=membership,strata=strata)
}
.graph_connectivity_test <- function(readers,writers,params,context) {
  g<-.read_graph(readers$source(),params$memory_bytes);out<-.connectivity(g,params)
  for(n in names(out)).table(writers,n,out[[n]])
  invisible(NULL)
}
