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
  read_component <- function(component) {
    chunks <- list()
    offset <- 0
    repeat {
      part <- scworkbench::wb_art_graph_slice(bundle, artifact_id, component,
        offset=as.character(offset), limit=512L, partition_bytes=1048576)
      if (!length(part)) break
      chunks[[length(chunks)+1L]] <- part
      offset <- offset + length(part)
    }
    stopifnot(offset==counts[[component]])
    unlist(chunks, recursive=FALSE, use.names=FALSE)
  }
  nodes <- read_component("nodes")
  edges <- read_component("edges")
  incidences <- read_component("incidences")
  get <- function(rows, name) vapply(rows, `[[`, character(1), name)
  node_ids <- get(nodes, "node_id")
  edge_ids <- get(edges, "edge_id")
  stopifnot(all(get(edges, "kind")=="ordinary"),
    all(get(edges, "direction")==direction), length(incidences)==2*length(edges),
    identical(get(incidences, "edge_id"), rep(edge_ids, each=2L)),
    identical(vapply(incidences, `[[`, numeric(1), "ordinal"), rep(c(0,1), length(edges))))
  roles <- if (direction=="directed") rep(c("tail","head"),length(edges)) else
    rep("member",length(incidences))
  stopifnot(identical(get(incidences,"role"),roles))
  endpoint <- get(incidences, "node_id")
  odd <- if (length(edges)) seq.int(1L, length(incidences), by=2L) else integer()
  edge_table <- data.frame(edge_id=edge_ids, source=endpoint[odd], target=endpoint[odd+1L],
    stringsAsFactors=FALSE)
  requested <- c(weight=weight_attribute, sign=sign_attribute)
  if (length(requested)) {
    fields <- read_component("attribute_fields")
    values <- read_component("attribute_values")
    for (role in names(requested)) {
      field <- Filter(function(x) x$scope=="edge" && x$name==requested[[role]], fields)
      stopifnot(length(field)==1L,
        field[[1L]]$type %in% c("float64_le_hex", "int64_decimal_string"))
      rows <- Filter(function(x) x$scope=="edge" &&
        x$field_ordinal==field[[1L]]$field_ordinal, values)
      stopifnot(length(rows)==length(edges),
        identical(get(rows,"entity_ordinal"),as.character(seq_along(edges)-1L)))
      decode <- function(row) {
        stopifnot(!is.null(row$value))
        if (field[[1L]]$type=="int64_decimal_string") {
          digits <- sub("^-", "", row$value)
          stopifnot(nchar(digits)<16L || (nchar(digits)==16L && digits<="9007199254740992"))
          value <- as.numeric(row$value)
        } else {
          bytes <- as.raw(strtoi(substring(row$value, seq(1,15,2), seq(2,16,2)),16L))
          value <- readBin(bytes,double(),n=1L,size=8L,endian="little")
        }
        stopifnot(length(value)==1L,is.finite(value))
        value
      }
      edge_table[[role]] <- vapply(rows, decode, numeric(1))
    }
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
