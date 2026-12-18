test_neighbor_edges <- function() {
  calc <- getFromNamespace(".neighbor_edges", "scwbNetworks")
  # Cell b ties cell a at zero and is its own second result.
  rows <- data.frame(query_cell_id = rep(c("a","b","c","d"), each = 3),
    cell_id = c("a","b","c", "a","b","c", "c","b","a", "d","c","b"),
    neighbor_rank = rep(1:3,4), distance = c(0,0,2, 0,0,2, 0,2,2, 0,1,3))
  graph <- function(x=rows, k=1L, mode="union", weights="inverse_distance")
    calc(x,k,mode,weights,2^28)
  uni <- graph()
  stopifnot(identical(uni$nodes$node_id, letters[1:4]),
    identical(uni$edges$source,c("a","b","c")),
    identical(uni$edges$target,c("b","c","d")),
    identical(uni$edges$weight,c(1,1/3,1/2)))
  mutual <- graph(mode="mutual")
  stopifnot(identical(mutual$nodes, uni$nodes), nrow(mutual$edges)==1L,
    identical(graph(weights="binary")$edges$weight, rep(1,3)))
  for (x in list(transform(rows, cell_id=replace(cell_id,1,"unknown")),
                 transform(rows, cell_id=replace(cell_id,2,"a")),
                 transform(rows, distance=replace(distance,4,0.5)),
                 transform(rows, distance=replace(distance,2,-1)),
                 transform(rows, neighbor_rank=replace(neighbor_rank,4,2L))))
    stopifnot(inherits(try(graph(x), silent=TRUE),"try-error"))
  stopifnot(inherits(try(graph(k=3L), silent=TRUE),"try-error"))
  TRUE
}
test_community_alignment <- function() {
  run <- getFromNamespace(".communities_to_cells", "scwbNetworks")
  out <- NULL
  attach_labels <- function(ids) run(list(
    memberships=function()list(table=data.frame(node_id=ids,community_id=c("X","Y","X"))),
    space=function() NULL),
    list(write_terminal_primitive=function(name,x) { out <<- x }),
    list(),list(effective_cells=c("b","c","a")))
  attach_labels(c("a","b","c"))
  stopifnot(identical(out$cell_id,c("b","c","a")),identical(unname(out$value),c("Y","X","X")))
  for (ids in list(c("a","b","d"), c("a","b","b")))
    stopifnot(inherits(try(attach_labels(ids),silent=TRUE),"try-error"))
  TRUE
}
