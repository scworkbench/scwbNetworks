library(scwbClient)
args <- commandArgs(TRUE)
fresh <- args[1]=="read"
path <- args[2]
ids <- paste0("cell", 1:32)
if (!fresh) {
  b <- scworkbench::wb_init_bundle(path)
  invisible(scworkbench::wb_define_cells(b, ids))
  set.seed(12)
  z <- matrix(rnorm(32*4), 32, dimnames=list(ids, NULL))
  invisible(scworkbench::wb_add_space(b, "latent", z))
  scworkbench::wb_close_bundle(b)
}
open <- function() scwb_open(path, packs=c("scwbRepresentation","scwbNetworks"), progress=FALSE)
wb <- open()
nets <- wb$ops$scwbnetworks
graph <- nets$graph_from_neighbors
stopifnot(identical(scworkbench::wb_op_interface("scwbnetworks::graph_communities")$inputs$source$graph_contract,
                    "ordinary_undirected_auto_v1"))
if (!fresh) {
  nn <- wb$ops$scwbrepresentation$knn_neighbors(space="latent",query_cells=ids,
    candidate_cells=ids,k=6L,include_query=TRUE,backend="rann_exact")
  g <- graph(neighbors=nn,k=5L,symmetrize="union",weighting="inverse_distance")
} else {
  keys <- readRDS(paste0(path,".rds"))
  g <- wb$reopen(keys)
}
cluster <- function(x) nets$graph_communities(source=x,weight_attribute="weight",
  resolution=1.2,iterations=2L,seed=4L)
chosen <- cluster(g)
direct <- cluster(g$result)
binding <- function(x) wb$history(x$memberships)$run$inputs$user_inputs
stopifnot(identical(binding(chosen),binding(direct)), !is.null(binding(chosen)$source))
if (!fresh) {
  saved <- wb$keep(result=g$result, other=nn$neighbor_distance,.warn=FALSE)
  saveRDS(wb$keys(saved),paste0(path,".rds"))
} else {
  before <- wb$staged()
  duplicate <- wb$reopen(c(first=g$result$key,second=g$result$key))
  err <- tryCatch(cluster(duplicate), scwb_selection_error=identity)
  stopifnot(identical(err$status,"ambiguous"), identical(before,wb$staged()), !wb$summary()$paused)
}
wb$close()
cat("PASS graph selection",args[1],"\n")
