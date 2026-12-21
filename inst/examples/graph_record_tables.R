# Export a retained ordinary graph with public bounded getters.
# Imported results are attributed source tables. Core records the ingestion
# boundary and does not certify an external script as an operation invocation.
graph_record_tables <- function(bundle, artifact_id, direction, weight_attribute=NULL,
                                sign_attribute=NULL, max_rows=1000000L) {
  requireNamespace("scworkbench")
  stopifnot(direction %in% c("directed", "undirected"), length(direction)==1L,
    is.numeric(max_rows), length(max_rows)==1L, is.finite(max_rows),
    max_rows>=1, max_rows<=1000000)
  info <- scworkbench::wb_art_graph_info(bundle, artifact_id)
  stopifnot(identical(info$source_authority$status, "verified"))
  counts <- vapply(info$component_counts, as.numeric, numeric(1))
  stopifnot(all(is.finite(counts)), all(counts>=0), all(counts<=max_rows),
    counts[["bindings"]]==0, counts[["binding_mappings"]]==0)
  x <- scworkbench::wb_art_graph_columns(bundle,artifact_id)$content
  stopifnot(identical(x$direction_mode,direction))
  node_ids <- x$nodes
  edge_table <- data.frame(edge_id=x$edges,source=node_ids[x$src],target=node_ids[x$dst])
  requested <- c(weight=weight_attribute,sign=sign_attribute)
  for (role in names(requested)) {
    field <- Filter(function(f) f$name==requested[[role]],x$attributes$edge)
    stopifnot(length(field)==1L,field[[1L]]$type %in% c("float64","int64_decimal_string"))
    values <- field[[1L]]$values
    stopifnot(!anyNA(values))
    if (field[[1L]]$type=="int64_decimal_string") {
      digits <- sub("^-","",values)
      stopifnot(all(nchar(digits)<16L | (nchar(digits)==16L & digits<="9007199254740992")))
      values <- as.numeric(values)
    }
    edge_table[[role]] <- values
  }
  after <- scworkbench::wb_art_graph_info(bundle, artifact_id)
  stopifnot(identical(info,after))
  list(nodes=data.frame(node_id=node_ids),edges=edge_table,direction=direction,
    graph_certificate=scworkbench::wb_entity_certificate(bundle,"artifact",artifact_id),
    source_identity=list(inputs=list(scworkbench::wb_source_input(
      source_id=artifact_id,role="public_native_graph_table_export",
      format="scworkbench_graph",scope="in_memory")),
      graph_identities=info[c("content_identity","binding_identity","descriptor_identity")]))
}
