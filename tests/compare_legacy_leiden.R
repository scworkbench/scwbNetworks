# Optional cross-pack numerical migration check. Run with both packs installed.
# This fixture has no tied distances at the neighborhood cutoff.
library(scwbNetworks)
library(scwbRepresentation)
library(igraph)
set.seed(22)
z <- matrix(rnorm(500), ncol=5,dimnames=list(sprintf("cell%03d",1:100),NULL))
legacy <- getFromNamespace(".repr_knn_graph","scwbRepresentation")(z,20L,TRUE)
nn <- getFromNamespace(".repr_knn_rann_exact","scwbRepresentation")(z,z,20L,1024L)
graph <- getFromNamespace(".neighbor_edges","scwbNetworks")(nn,NULL,"union","inverse_distance",2^30)
edges <- graph$edges
e <- as_data_frame(legacy)
key <- function(x,y) paste(pmin(x,y),pmax(x,y))
ord <- match(key(e$from,e$to),key(edges$source,edges$target))
stopifnot(identical(graph$nodes$node_id,rownames(z)),nrow(e)==nrow(edges), !anyNA(ord), !anyDuplicated(ord))
cat("edges",nrow(e),"max abs weight difference",max(abs(e$weight-edges$weight[ord])),"\n")
stopifnot(max(abs(e$weight-edges$weight[ord]))<1e-12)
g <- list(direction="undirected",nodes=rownames(z),edges=seq_len(nrow(e)),src=match(edges$source,rownames(z)),dst=match(edges$target,rownames(z)),attributes=list(edge=list(list(name="weight",type="float64",values=edges$weight))))
set.seed(4L)
old <- membership(cluster_leiden(legacy,weights=E(legacy)$weight,resolution_parameter=1.2,n_iterations=2L,objective_function="modularity"))
p <- list(weight_attribute="weight",projection="undirected_only",resolution=1.2,beta=.01,iterations=2L,seed=4L,memory_bytes=1610612736L)
new <- getFromNamespace(".communities","scwbNetworks")(g,p)$memberships$community_id
cat("partitions",length(unique(old)),length(unique(new)),compare(old,as.integer(factor(new)),method="adjusted.rand"),"\n")
stopifnot(identical(match(old,unique(old)),match(new,unique(new))))
