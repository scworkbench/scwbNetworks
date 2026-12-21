register_operation_pack <- function() scworkbench::wb_operation_pack_register(
 system.file("scworkbench","operation-pack.json",package="scwbNetworkOwnedGraph"),list(`networkownedfixture::graph`=.graph,`networkownedfixture::bound`=.bound,`networkownedfixture::copy_table`=.copy_table,`networkownedfixture::copy_vector`=.copy_vector))
.graph <- function(readers,writers,params,context) {
 readers$chunks(cells=context$effective_cells)
 n<-letters[1:6];from<-c("a","b","a","a","c","d");to<-c("b","c","c","b","c","f");eid<-c("ab","bc","ac","ab.parallel","cc.loop","df")
 field <- function(name,type,values) list(name=name,type=type,values=values,nullable=TRUE)
 writers$write_graph("result",scworkbench::wb_prim_graph(n,eid,match(from,n),match(to,n),params$direction,
   graph_attributes=list(field("graph_attribute","int64_decimal_string","42")),
   node_attributes=list(field("node_attribute","utf8",replace(paste0("label_",n),2L,NA_character_))),
   edge_attributes=list(field("edge_attribute","bool",c(TRUE,NA,TRUE,FALSE,TRUE,FALSE)))))
 invisible(NULL)
}

.copy_table <- function(readers,writers,params,context) {
 x<-readers$x()
 writers$write_terminal_primitive("result",scworkbench::wb_prim_obs_table(x$table))
}
.bound <- function(readers,writers,params,context) {
 m<-readers$vector()
 binding<-scworkbench::wb_graph_binding_from_source(context$graph_source_axes$result[[1L]],"cell_binding",
   lapply(m$cell_id,function(x)list(node_id=x,axis_id=x)))
 writers$write_graph("result",scworkbench::wb_prim_graph(m$cell_id,character(),integer(),integer(),
   "undirected",associations=list(binding)))
 invisible(NULL)
}

.copy_vector <- function(readers,writers,params,context) {
 m<-readers$chunks(cells=context$effective_cells)
 readers$selected()
 writers$write_terminal_primitive("result",scworkbench::wb_prim_cell_vector(stats::setNames(rep("fixture",length(m$cell_id)),m$cell_id)))
}
