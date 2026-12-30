# Rscript graph-columns.R <unused writable directory>
library(scworkbench)
wb_operation_pack_load("scwbNetworks")
wb_operation_pack_load("scwbRepresentation")
args <- commandArgs(TRUE)
root <- if (length(args)) args[[1L]] else tempfile("graph-smoke-")
stopifnot(dir.create(root, recursive=TRUE))
root <- normalizePath(root)
path <- file.path(root, "bundle")
b <- wb_init_bundle(path)
ids <- letters[1:12]
wb_define_cells(b,ids)
set.seed(3)
wb_add_space(b,"latent",matrix(rnorm(36),12,dimnames=list(ids,paste0("D",1:3))))
s <- wb_session_create(b,root)
nn <- wb_session_run_op(s,b,"scwbrepresentation::knn_neighbors",inputs=list(space="latent",
  query_cells=ids,candidate_cells=ids,k=4L,backend="rann_exact"))
ref <- function(z, key) wb_ref_run(z$run$run_id,key)
g <- wb_session_run_op(nn$session,b,"scwbnetworks::graph_from_neighbors",
  inputs=list(neighbors=ref(nn,"neighbors"),k=3L,symmetrize="union",weighting="inverse_distance"))
wb_close_bundle(wb_session_view(g$session))
s <- wb_session_resume(b,g$session$durable$workspace)
leiden <- function(s,source) wb_session_run_op(s,b,"scwbnetworks::graph_communities",
  inputs=list(source=source,weight_attribute="weight",resolution=1.2,iterations=2L,seed=4L))
cl <- leiden(s,ref(g,"result"))
# A completed publication can retire its stage. Preserve only this
# test fixture's staged graph and seal for the independent Python reader.
files <- Sys.glob(file.path(root, "session*", "stage", "operation_calls", "*",
                            "outputs", "result", "graph.h5"))
stopifnot(length(files)==1L)
fixture <- file.path(root, "staged-example")
stopifnot(dir.create(fixture), all(file.copy(
  c(files,file.path(dirname(files),"payload.json")),fixture)))
kept <- wb_session_promote_current(b,cl$session,outputs=list(ref(nn,"neighbors"),
  ref(g,"result"),ref(cl,"memberships")))$promoted
id <- kept$artifact_id[kept$run_id==g$run$run_id & kept$output=="result"]
wb_close_bundle(b)
b <- wb_open_bundle(path)
info <- wb_art_graph_info(b,id)
edges <- wb_art_graph_edges(b,id)
stopifnot(info$storage_profile=="graph_hdf5_v2", nrow(edges)==23L,
  identical(info$content_identity,g$run$outputs$result$content_identity),
  identical(edges$weight,1/(1+edges$distance)),
  wb_art_graph_slice(b,id,"edges",offset="1",limit=1L)[[1]]$edge_id=="edge.000000002")
again <- leiden(wb_session_new(),wb_ref_artifact(id,"result"))
stopifnot(identical(cl$run$outputs$memberships$table,again$run$outputs$memberships$table))
invisible(wb_session_discard(again$session))
wb_close_bundle(b)
writeLines(id,file.path(root,"artifact.txt"))
cat("PASS graph columns",root,"\n")
