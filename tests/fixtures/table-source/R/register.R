register_operation_pack <- function() scworkbench::wb_operation_pack_register(
  system.file("scworkbench", "operation-pack.json", package="scwbTableFixture"),
  list(`tablefixture::produce`=.produce))

.produce <- function(readers, writers, params, context) {
  ids <- context$effective_cells
  stopifnot(length(ids) == 12L)
  x <- readers$space()$values[ids,,drop=FALSE]
  d <- as.matrix(stats::dist(x))
  rows <- do.call(rbind, lapply(seq_along(ids), function(i) {
    j <- order(d[i,])[1:4]
    data.frame(query_cell_id=ids[i], cell_id=ids[j], distance=d[i,j],
               neighbor_rank=as.numeric(1:4), extra=TRUE, row.names=NULL)
  }))
  emit <- function(n, data, type="knn_neighbors", entity="cell") {
    writers$write_terminal_primitive(n,
      scworkbench::wb_prim_obs_table(data, table_type=type, entity_kind=entity))
  }
  emit("alternate", rows)
  emit("missing", subset(rows, select=-distance))
  emit("badtype", transform(rows, distance=as.character(distance)))
  emit("wrongrole", rows, "generic")
  emit("fit_summary", data.frame(n_cells=length(ids)), "peakvi_fit_summary", "generic")
  invisible(NULL)
}
