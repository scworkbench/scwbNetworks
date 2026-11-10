register_operation_pack <- function() scworkbench::wb_operation_pack_register(
 system.file("scworkbench","operation-pack.json",package="scwbNetworkOwnedGraph"),list(`networkownedfixture::graph`=.graph,`networkownedfixture::bound`=.bound,`networkownedfixture::copy_table`=.copy_table,`networkownedfixture::copy_vector`=.copy_vector))
.graph <- function(readers,writers,params,context) {
 readers$chunks(cells=context$effective_cells)
 n<-letters[1:6];from<-c("a","b","a","a","c","d");to<-c("b","c","c","b","c","f");eid<-c("ab","bc","ac","ab.parallel","cc.loop","df")
 w<-writers$open_graph("result",list(schema="scworkbench.graph.content.v1",direction_mode=params$direction))
 w$write_part("nodes",lapply(n,function(x)list(node_id=x)))
 w$write_part("edges",lapply(eid,function(x)list(edge_id=x,kind="ordinary",direction=params$direction)))
 w$write_part("incidences",lapply(seq_len(12),function(i) {
 j<-(i+1L)%/%2L;tail<-i%%2L==1L
 list(incidence_id=paste0("i",i),edge_id=eid[j],node_id=if(tail)from[j] else to[j],role=if(params$direction=="undirected")"member" else if(tail)"tail" else "head",ordinal=if(tail)0 else 1)
 }))
 scopes<-c("graph","node","edge","incidence");types<-c("int64_decimal_string","utf8","bool","float64_le_hex")
 w$write_part("attribute_fields",lapply(seq_along(scopes),function(i)list(scope=scopes[i],field_ordinal="0",name=paste0(scopes[i],"_attribute"),type=types[i],nullable=TRUE)))
 counts<-c(1,6,6,12)
 for(j in seq_along(scopes))w$write_part("attribute_values",lapply(seq_len(counts[j]),function(i)list(scope=scopes[j],field_ordinal="0",entity_ordinal=as.character(i-1L),value=if(i==2L)NULL else switch(types[j],int64_decimal_string="42",utf8=paste0("label_",n[i]),bool=i%%2L==1L,float64_le_hex=scworkbench::wb_graph_encode_finite_f64(i+0.25)[[1L]]))))
 w$finish();invisible(NULL)
}

.copy_table <- function(readers,writers,params,context) {
 x<-readers$x()
 writers$write_terminal_primitive("result",scworkbench::wb_prim_obs_table(x$table))
}
.bound <- function(readers,writers,params,context) {
 m<-readers$vector()
 w<-writers$open_graph("result",list(schema="scworkbench.graph.content.v1",direction_mode="undirected"))
 w$write_part("nodes",lapply(m$cell_id,function(x)list(node_id=x)))
 binding<-scworkbench::wb_graph_binding_from_source(context$graph_source_axes$result[[1L]],"cell_binding",
   lapply(m$cell_id,function(x)list(node_id=x,axis_id=x)))
 mapping<-binding$mapping;binding$mapping<-NULL;binding$binding_ordinal<-"0"
 w$write_part("bindings",list(binding))
 w$write_part("binding_mappings",lapply(seq_along(mapping),function(i)c(list(binding_id="cell_binding",mapping_ordinal=as.character(i-1L)),mapping[[i]])))
 w$finish();invisible(NULL)
}

.copy_vector <- function(readers,writers,params,context) {
 m<-readers$chunks(cells=context$effective_cells)
 readers$selected()
 writers$write_terminal_primitive("result",scworkbench::wb_prim_cell_vector(stats::setNames(rep("fixture",length(m$cell_id)),m$cell_id)))
}
