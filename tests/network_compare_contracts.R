network_compare_fixture <- function() {
  list(a_nodes=data.frame(node_id=c("iso","b","a","c")),
    b_nodes=data.frame(node_id=c("c","a","b","d")),
    a_edges=data.frame(edge_id=c("ab1","ab2","aa","bc","ac"),
      source=c("a","a","a","b","a"),target=c("b","b","a","c","c"),
      weight=c(2,0,3,4,5),sign=c(1L,-1L,-1L,1L,1L)),
    b_edges=data.frame(edge_id=c("bd","aa","ab2","ca"),
      source=c("b","a","a","c"),target=c("d","a","b","a"),
      weight=c(6,1,2,9),sign=c(1L,-1L,1L,-1L)),
    params=list(a_node_key="node_id",b_node_key="node_id",
      a_edge_key="edge_id",b_edge_key="edge_id",a_source="source",a_target="target",
      b_source="source",b_target="target",node_namespace="literal_nodes",
      edge_namespace="shared_edge_records",a_direction="directed",b_direction="directed",
      node_universe="union",a_weight="weight",b_weight="weight",
      a_sign="sign",b_sign="sign",memory_bytes=536870912))
}

test_network_compare_science <- function() {
  compare <- getFromNamespace(".network_compare","scwbNetworks")
  f <- network_compare_fixture()
  run <- function(f) compare(f$a_nodes,f$b_nodes,f$a_edges,f$b_edges,f$params)
  x <- run(f)
  stopifnot(identical(x$nodes$node_id,c("iso","b","a","c","d")),
    identical(x$nodes$membership,c("a_only","shared","shared","shared","b_only")),
    identical(x$edges$edge_id,c("ab1","ab2","aa","bc","ac","bd","ca")),
    identical(x$edges$membership,c("a_only","shared","shared","a_only","a_only","b_only","b_only")),
    identical(x$edges$loop,c(FALSE,FALSE,TRUE,FALSE,FALSE,FALSE,FALSE)),
    identical(x$edges$weight_delta_a_minus_b,c(NA,-2,2,NA,NA,NA,NA)),
    identical(x$edges$sign_agreement,c(NA,FALSE,TRUE,NA,NA,NA,NA)),
    identical(x$summary$intersection_count,c(3L,2L)),
    identical(x$summary$union_count,c(5L,7L)),
    identical(x$summary$jaccard,c(3/5,2/7)))
  # Reordering B never changes the aligned A memberships or numeric correspondence.
  reordered <- f
  reordered$b_nodes <- f$b_nodes[4:1,,drop=FALSE]
  reordered$b_edges <- f$b_edges[4:1,,drop=FALSE]
  y <- run(reordered)
  stopifnot(identical(y$summary,x$summary),
    identical(y$edges[seq_len(5L),],x$edges[seq_len(5L),]))
  intersection <- f
  intersection$params$node_universe <- "intersection"
  y <- run(intersection)
  stopifnot(identical(y$nodes$node_id,c("b","a","c")),nrow(y$edges)==6L,
    identical(y$summary$jaccard,c(1,1/3)),all(y$summary$excluded_b_edge_records==1L))
  undirected <- f
  undirected$params$a_direction <- undirected$params$b_direction <- "undirected"
  undirected$b_edges$edge_id[4] <- "ac"
  y <- run(undirected)
  stopifnot(y$summary$intersection_count[2]==3L,y$summary$union_count[2]==6L,
    y$summary$jaccard[2]==.5,y$edges$weight_delta_a_minus_b[5]==-4)
  empty <- f
  for (name in c("a_nodes","b_nodes","a_edges","b_edges")) empty[[name]] <- f[[name]][FALSE,,drop=FALSE]
  y <- run(empty)
  stopifnot(nrow(y$nodes)==0L,nrow(y$edges)==0L,
    all(is.na(y$summary$jaccard)),all(y$summary$status=="empty_universe"),
    is.character(y$nodes$membership),is.character(y$edges$membership))
  disjoint <- f
  disjoint$b_nodes$node_id <- paste0("new_",f$b_nodes$node_id)
  disjoint$b_edges$edge_id <- paste0("new_",f$b_edges$edge_id)
  disjoint$b_edges$source <- paste0("new_",f$b_edges$source)
  disjoint$b_edges$target <- paste0("new_",f$b_edges$target)
  y <- run(disjoint)
  stopifnot(all(y$summary$jaccard==0),identical(y$summary$union_count,c(8L,9L)))
  fail <- function(f,pattern) {
    error <- tryCatch(run(f),error=identity)
    stopifnot(inherits(error,"error"),grepl(pattern,conditionMessage(error),fixed=TRUE))
  }
  bad <- f;bad$a_nodes <- rbind(bad$a_nodes,bad$a_nodes[1,,drop=FALSE]);fail(bad,"unique")
  bad <- f;bad$a_edges$edge_id[2] <- bad$a_edges$edge_id[1];fail(bad,"unique")
  bad <- f;bad$b_edges$source[3] <- "b";bad$b_edges$target[3] <- "a";fail(bad,"inconsistent endpoints")
  bad <- f;bad$a_edges$target[1] <- "unknown";fail(bad,"declared node table")
  bad <- f;bad$a_edges$source[1] <- NA;fail(bad,"nonmissing")
  bad <- f;bad$params$b_direction <- "undirected";fail(bad,"directions")
  bad <- f;bad$params$b_weight <- NULL;fail(bad,"both weight")
  bad <- f;bad$a_edges$weight[1] <- -1;fail(bad,"nonnegative")
  bad <- f;bad$a_edges$weight[1] <- NA;fail(bad,"finite numeric")
  bad <- f;bad$a_edges$weight <- as.character(bad$a_edges$weight);fail(bad,"finite numeric")
  bad <- f;bad$b_edges$sign[1] <- 0;fail(bad,"exactly")
  bad <- f;bad$params$a_node_key <- "absent";fail(bad,"Missing column")
  bad <- f;bad$params$memory_bytes <- 1;fail(bad,"memory_bytes")
  TRUE
}
