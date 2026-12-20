# Install tests/fixtures/table-source first. Run stage and read in separate R processes.
library(scworkbench)
args <- commandArgs(TRUE)
stopifnot(length(args) %in% 2:3, args[1] %in% c("stage","read"))
stage <- args[1] == "stage"
preflight <- identical(args[3], "preflight")
path <- args[2]
for(pkg in c("scwbRepresentation","scwbNetworks","scwbTableFixture"))
  invisible(wb_operation_pack_load(pkg))

ids <- paste0("cell", 1:12)
if (stage) {
  set.seed(22)
  b <- wb_init_bundle(path)
  invisible(wb_define_cells(b, ids))
  invisible(wb_add_space(b, "latent", matrix(rnorm(36),12,dimnames=list(ids,NULL))))
} else {
  b <- wb_open_bundle(path)
}
s <- wb_session_new()
run <- function(op, ...) {
  inputs <- list(...)
  cat("run",op,"\n")
  z <- wb_session_run_op(s,b,op,inputs=inputs)
  for (name in intersect(names(inputs),c("neighbors","memberships")))
    stopifnot(identical(z$run$inputs$user_inputs[[name]],inputs[[name]]))
  s <<- z$session
  z$run
}
refs <- function(run) {
  keys <- names(run$outputs)
  setNames(lapply(keys,function(k) wb_ref_run(run$run_id,k)),keys)
}
reject <- function(expr, expected) {
  msg <- tryCatch({force(expr);NULL},error=conditionMessage)
  if (is.null(msg) || !grepl(expected,msg,fixed=TRUE))
    stop("Expected ",expected,", got ",msg)
  cat("rejected",expected,"\n")
}
graph_op <- "scwbnetworks::graph_from_neighbors"
label_op <- "scwbnetworks::communities_to_cells"
graph <- function(ref,k=3L) run(graph_op, neighbors=ref, k=k)
partition <- function(g) run("scwbnetworks::graph_communities", source=refs(g)$result,
                             weight_attribute="weight",seed=4L,iterations=2L,resolution=1.2)
labels <- function(ref) run(label_op, memberships=ref,space="latent")$outputs$clusters$value
if (stage) {
  nn <- refs(run("scwbrepresentation::knn_neighbors",space="latent",
                 query_cells=ids,candidate_cells=ids,k=4L,include_query=TRUE,backend="rann_exact"))
  other <- refs(run("tablefixture::produce",space="latent"))
  part <- refs(partition(graph(nn$neighbors)))
} else {
  inputs <- readRDS(paste0(path,".rds"))
  nn <- inputs$nn
  other <- inputs$other
  part <- inputs$part
}
if (preflight) {
  check <- function(candidates, status, selected=NULL, op=graph_op, input="neighbors") {
    res <- wb_client_compatibility(b,op,input,candidates,s)
    if (!identical(res$status,status) || !identical(res$selected,selected)) {
      print(res)
      stop("Expected ",status," ",selected)
    }
  }
  check(nn,"unique","neighbors")
  check(other[c("alternate","missing","badtype","fit_summary")],"unique","alternate")
  check(other,"unknown")
  check(other["fit_summary"],"incompatible")
  check(c(nn,other),"ambiguous")
  check(c(nn,list(unavailable=NULL)),"unknown")
  check(part,"unique","memberships",label_op,"memberships")
  cat("PASS preflight\n")
}
reject(graph(other$fit_summary),"Expected table type")
reject(graph(other$wrongrole),"Expected table type")
reject(graph(other$missing),"Missing column distance")
reject(graph(other$badtype),"Column distance requires")
reject(graph(other$alternate,4L),"Insufficient other neighbors")
reject(labels(part$communities),"Expected table type")
a <- labels(part$memberships)
alt <- partition(graph(other$alternate))
z <- labels(refs(alt)$memberships)
stopifnot(length(a)==12L,identical(a,z))
if (!stage) {
  stopifnot(identical(a,inputs$labels), identical(a,labels(refs(partition(graph(nn$neighbors)))$memberships)))
  invisible(wb_session_discard(s))
} else {
  receipt <- wb_session_promote_current(b,s,outputs=c(unname(nn),unname(other),unname(part)))
  p <- receipt$promoted
  retained <- function(ref) {
    id <- p$artifact_id[p$run_id==ref$run_id & p$output==ref$output]
    stopifnot(length(id)==1L, !is.na(id))
    wb_ref_artifact(id,ref$output)
  }
  saveRDS(list(nn=lapply(nn,retained),other=lapply(other,retained),
               part=lapply(part,retained),labels=a),paste0(path,".rds"))
}
wb_close_bundle(b)
cat("PASS",args[1],"table contracts\n")
