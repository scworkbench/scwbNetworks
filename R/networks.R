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
.emit <- function(w, component, n, row) {
  if(n) for(start in seq.int(1L,n,by=1024L))
    w$write_part(component,lapply(seq.int(start,min(n,start+1023L)),row))
}
.table <- function(writers,name,x) writers$write_terminal_primitive(name,
  scworkbench::wb_prim_obs_table(x,paste0("network_",name),"generic"))
.column <- function(t,n) {
  if(length(n)!=1L || !n %in% names(t)) .fail(paste("Missing column",n))
  t[[n]]
}
.attrs <- function(t,columns,scope) {
  columns<-as.character(unlist(columns,use.names=FALSE))
  if(anyDuplicated(columns) || !all(columns %in% names(t))) .fail("Attribute columns must be unique existing columns")
  types<-vapply(t[columns],function(v) {
    if(is.object(v) || !is.atomic(v)) .fail("Unsupported attribute column class")
    if(is.double(v) && any(is.nan(v) | (!is.na(v)&!is.finite(v)))) .fail("Attributes reject NaN and infinite values")
    switch(typeof(v),logical="bool",integer="int64_decimal_string",double="float64_le_hex",character="utf8",.fail("Unsupported attribute type"))
  },character(1))
  list(table=t[columns],columns=columns,types=types,scope=scope)
}
# Plain decimal strings let the native validator inspect complete parts.
# as.character(integer) uses deferred strings and forces scalar fallback.
.write_attrs <- function(w,a,component) {
  for(j in seq_along(a$columns)) {
    v<-a$table[[j]];type<-a$types[j]
    if(component=="attribute_fields")w$write_part(component,list(list(scope=a$scope,field_ordinal=sprintf("%d",j-1L),name=a$columns[j],type=unname(type),nullable=anyNA(v))))
    else .emit(w,component,length(v),function(i) {
      value<-if(is.na(v[i])) NULL else switch(type,bool=unname(v[i]),utf8=unname(v[i]),
        int64_decimal_string=as.character(v[i]),float64_le_hex=scworkbench::wb_graph_encode_finite_f64(v[i])[[1L]])
      list(scope=a$scope,field_ordinal=sprintf("%d",j-1L),entity_ordinal=sprintf("%d",i-1L),value=value)
    })
  }
}
.graph_from_edge_table <- function(readers,writers,params,context) {
  e<-readers$edges()$table
  nt<-if(!is.null(context$inputs$nodes)) readers$nodes()$table else NULL
  .publish_edges(e, nt, writers, params)
}
.publish_edges <- function(e, nt, writers, params, w=NULL) {
  s<-.ids(.column(e,params$source_column));t<-.ids(.column(e,params$target_column))
  n<-if(is.null(nt)) unique(as.vector(rbind(s,t))) else .ids(.column(nt,params$node_id_column),TRUE)
  if(any(!s %in% n)|any(!t %in% n)) .fail("Unknown endpoint in explicit node table")
  id<-if(!is.null(params$edge_id_column)) .ids(.column(e,params$edge_id_column),TRUE) else sprintf("edge.%09d",seq_len(nrow(e)))
  if(is.null(nt)&&length(params$node_attributes)) .fail("node_attributes require a node table")
  .memory(as.numeric(object.size(e))+as.numeric(object.size(nt))+length(n)*256+nrow(e)*1024,params$memory_bytes)
  attributes<-list()
  if(!is.null(nt))attributes[[1L]]<-.attrs(nt,params$node_attributes,"node")
  attributes[[length(attributes)+1L]]<-.attrs(e,params$edge_attributes,"edge")
  if(is.null(w)) w<-writers$open_graph("result",list(schema="scworkbench.graph.content.v1",direction_mode=params$direction))
  .emit(w,"nodes",length(n),function(i)list(node_id=n[i]))
  .emit(w,"edges",length(id),function(i)list(edge_id=id[i],kind="ordinary",direction=params$direction))
  .emit(w,"incidences",2L*length(id),function(i) {
    j<-(i+1L)%/%2L; tail<-i%%2L==1L
    list(incidence_id=sprintf("incidence.%09d",i),edge_id=id[j],node_id=if(tail)s[j] else t[j],
      role=if(params$direction=="undirected")"member" else if(tail)"tail" else "head",ordinal=if(tail)0 else 1)
  })
  for(component in c("attribute_fields","attribute_values"))for(a in attributes).write_attrs(w,a,component)
  w$finish()
  .table(writers,"import_summary",data.frame(nodes=length(n),edges=length(id),loops=sum(s==t),direction=params$direction,
    generated_edge_ids=is.null(params$edge_id_column),stringsAsFactors=FALSE))
  invisible(NULL)
}
# Compact scientific columns, not wb_graph_to_igraph's duplicate JSON carrier.
.read_graph <- function(reader,limit,compact=FALSE,weight_attribute=NULL) {
  h<-reader$header;c<-h$component_counts
  count<-function(n) as.integer(c[[n]])
  nn<-count("nodes");ne<-count("edges");ni<-count("incidences")
  # Leiden requires only the selected numeric weights. Decode them during
  # streaming to avoid retaining two JSON row lists per neighbor edge.
  attr_bytes <- if (compact) ne * 8 else count("attribute_values") * 1024
  .memory(nn*256+ne*512+ni*256+attr_bytes+count("attribute_fields")*1024,limit)
  if (compact && is.function(reader$read_columns)) {
    x <- reader$read_columns()
    g <- list(direction=h$direction_mode,nodes=x$nodes,edges=seq_len(ne),src=x$src,dst=x$dst)
    if (!is.null(weight_attribute)) {
      if (!weight_attribute %in% c("weight","distance")) .fail(paste("Missing edge attribute",weight_attribute))
      g$selected_weight <- list(name=weight_attribute,values=x[[weight_attribute]])
    }
    .memory(as.numeric(object.size(g))*3,limit)
    return(g)
  }
  if (compact && !is.null(weight_attribute)) weights <- rep(NA_real_, ne)
  g<-list(direction=h$direction_mode,nodes=character(nn),edges=character(ne),kind=character(ne),edir=character(ne),
    iid=character(ni),ie=character(ni),inode=character(ni),role=character(ni),ordinal=numeric(ni),fields=list(),values=list())
  pos<-setNames(integer(3),c("nodes","edges","incidences"))
  repeat {
    p<-reader$next_part();if(is.null(p))break
    r<-p$rows;comp<-p$component
    if(comp %in% names(pos)) {
      ix<-pos[[comp]]+seq_along(r);pos[[comp]]<-pos[[comp]]+length(r)
      get<-function(n) vapply(r,`[[`,character(1),n)
      if(comp=="nodes") g$nodes[ix]<-get("node_id")
      if(comp=="edges") {g$edges[ix]<-get("edge_id");g$kind[ix]<-get("kind");g$edir[ix]<-get("direction")}
      if(comp=="incidences") {g$iid[ix]<-get("incidence_id");g$ie[ix]<-get("edge_id");g$inode[ix]<-get("node_id");g$role[ix]<-get("role");g$ordinal[ix]<-vapply(r,`[[`,numeric(1),"ordinal")}
    } else if(comp=="attribute_fields") g$fields<-c(g$fields,r)
    else if(comp=="attribute_values") {
      if (!compact) g$values[[length(g$values)+1L]] <- r
      else if (!is.null(weight_attribute)) {
        field <- .numeric_field(g, weight_attribute)
        for (row in r) if (row$scope == "edge" && row$field_ordinal == field$field_ordinal)
          weights[as.integer(row$entity_ordinal)+1L] <- .numeric_value(row$value, field$type)
      }
    }
    else if(comp %in% c("bindings","binding_mappings") && length(r)) .fail("Bound graphs unsupported by this slice")
  }
  if(any(g$kind!="ordinary") || !g$direction %in% c("directed","undirected") || any(g$edir!=g$direction)) .fail("Only homogeneous ordinary graphs supported")
  if(ni!=2*ne) .fail("Ordinary graph requires two incidences per edge")
  # Native streams order incidences by edge and ordinal; verify the supported representation.
  if(!identical(g$ie,rep(g$edges,each=2L)) || !identical(g$ordinal,rep(c(0,1),ne))) .fail("Unsupported incidence ordering")
  wanted<-if(g$direction=="directed") rep(c("tail","head"),ne) else rep("member",ni)
  if(!identical(g$role,wanted)) .fail("Unsupported incidence roles")
  if (compact) {
    if (!is.null(weight_attribute)) {
      .numeric_field(g, weight_attribute)
      if (any(!is.finite(weights))) .fail("Selected edge attribute must be finite and complete")
      g$selected_weight <- list(name=weight_attribute, values=weights)
    }
    g <- g[intersect(c("direction","nodes","edges","inode","selected_weight"), names(g))]
    .memory(as.numeric(object.size(g))*3,limit)
    return(g)
  }
  endpoints<-match(g$inode,g$nodes)
  g$topology<-igraph::make_empty_graph(nn,directed=g$direction=="directed")
  if(ni)g$topology<-igraph::add_edges(g$topology,endpoints)
  .memory(as.numeric(object.size(g))*3,limit)
  g
}
.write_subset <- function(g,keep,writers) {
  odd<-if(length(g$inode))seq.int(1L,length(g$inode),by=2L) else integer()
  even<-odd+1L
  ek<-g$inode[odd] %in% g$nodes[keep] &
    g$inode[even] %in% g$nodes[keep]
  if(!length(g$edges))ek<-logical()
  ik<-rep(ek,each=2L);ns<-which(keep);es<-which(ek);ii<-which(ik)
  w<-writers$open_graph("result",list(schema="scworkbench.graph.content.v1",direction_mode=g$direction))
  .emit(w,"nodes",length(ns),function(j)list(node_id=g$nodes[ns[j]]))
  .emit(w,"edges",length(es),function(j){i<-es[j];list(edge_id=g$edges[i],kind=g$kind[i],direction=g$edir[i])})
  .emit(w,"incidences",length(ii),function(j){i<-ii[j];list(incidence_id=g$iid[i],edge_id=g$ie[i],node_id=g$inode[i],role=g$role[i],ordinal=g$ordinal[i])})
  if(length(g$fields))w$write_part("attribute_fields",g$fields)
  maps<-list(graph=0L,node=match(seq_along(g$nodes),ns)-1L,edge=match(seq_along(g$edges),es)-1L,incidence=match(seq_along(g$iid),ii)-1L)
  for(chunk in g$values) {
    out<-list()
    for(r in chunk) {i<-as.integer(r$entity_ordinal)+1L;m<-maps[[r$scope]][i]
      if(!is.na(m)){r$entity_ordinal<-as.character(m);out[[length(out)+1L]]<-r}}
    if(length(out))w$write_part("attribute_values",out)
  }
  w$finish();invisible(NULL)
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
