.network_compare <- function(a_nodes, b_nodes, a_edges, b_edges, params) {
  if (params$a_direction != params$b_direction)
    .fail("Network directions must agree explicitly")
  if (!nzchar(trimws(params$node_namespace)) || !nzchar(trimws(params$edge_namespace)))
    .fail("Network namespaces must be nonblank")
  tables <- list(a_nodes, b_nodes, a_edges, b_edges)
  if (!all(vapply(tables, is.data.frame, logical(1))) ||
      any(vapply(tables, function(x) anyDuplicated(names(x)) > 0L, logical(1))))
    .fail("Network inputs require data frames with distinct column names")
  .memory(sum(vapply(tables, function(x) as.numeric(object.size(x)), numeric(1))) * 3 +
    (nrow(a_nodes) + nrow(b_nodes) + nrow(a_edges) + nrow(b_edges)) * 512,
    params$memory_bytes)
  an <- .ids(.column(a_nodes, params$a_node_key), TRUE)
  bn <- .ids(.column(b_nodes, params$b_node_key), TRUE)
  edge_table <- function(tab, side, nodes) {
    get <- function(role) .column(tab, params[[paste0(side, "_", role)]])
    id <- .ids(get("edge_key"), TRUE)
    source <- .ids(get("source"))
    target <- .ids(get("target"))
    if (any(!source %in% nodes) || any(!target %in% nodes))
      .fail("Edge endpoints must belong to their declared node table")
    data.frame(edge_id=id, source=source, target=target, stringsAsFactors=FALSE)
  }
  ae <- edge_table(a_edges, "a", an)
  be <- edge_table(b_edges, "b", bn)
  selected <- function(role) {
    a <- params[[paste0("a_", role)]]
    b <- params[[paste0("b_", role)]]
    if (xor(is.null(a), is.null(b))) .fail(paste("Select both", role, "fields together"))
    !is.null(a)
  }
  weights <- selected("weight")
  signs <- selected("sign")
  numeric_field <- function(tab, name, sign=FALSE) {
    value <- .column(tab, name)
    if (!is.numeric(value) || is.object(value) || any(!is.finite(value)))
      .fail("Selected edge values must be plain finite numeric values")
    if (sign && any(!value %in% c(-1, 1))) .fail("Edge signs must be exactly -1 or +1")
    if (!sign && any(value < 0)) .fail("Edge strengths must be nonnegative")
    as.double(value)
  }
  a_weights <- b_weights <- numeric()
  a_signs <- b_signs <- numeric()
  if (weights) {
    a_weights <- numeric_field(a_edges, params$a_weight)
    b_weights <- numeric_field(b_edges, params$b_weight)
  }
  if (signs) {
    a_signs <- numeric_field(a_edges, params$a_sign, TRUE)
    b_signs <- numeric_field(b_edges, params$b_sign, TRUE)
  }
  nodes <- if (params$node_universe == "union") c(an, bn[!bn %in% an]) else an[an %in% bn]
  am <- nodes %in% an
  bm <- nodes %in% bn
  membership <- function(a, b) ifelse(a & b, "shared", ifelse(a, "a_only", "b_only"))
  node_membership <- data.frame(node_id=nodes, in_a=am, in_b=bm,
    membership=as.character(membership(am, bm)), stringsAsFactors=FALSE)
  a_keep <- ae$source %in% nodes & ae$target %in% nodes
  b_keep <- be$source %in% nodes & be$target %in% nodes
  a_index <- which(a_keep)
  b_index <- which(b_keep)
  a <- ae[a_keep, , drop=FALSE]
  b <- be[b_keep, , drop=FALSE]
  ids <- c(a$edge_id, b$edge_id[!b$edge_id %in% a$edge_id])
  ai <- match(ids, a$edge_id)
  bi <- match(ids, b$edge_id)
  shared <- !is.na(ai) & !is.na(bi)
  same <- a$source[ai[shared]] == b$source[bi[shared]] &
    a$target[ai[shared]] == b$target[bi[shared]]
  if (params$a_direction == "undirected") same <- same |
    (a$source[ai[shared]] == b$target[bi[shared]] &
      a$target[ai[shared]] == b$source[bi[shared]])
  if (any(!same)) .fail("Shared edge record IDs have inconsistent endpoints")
  source <- a$source[ai]
  target <- a$target[ai]
  source[is.na(ai)] <- b$source[bi[is.na(ai)]]
  target[is.na(ai)] <- b$target[bi[is.na(ai)]]
  edge_membership <- data.frame(edge_id=ids, source=source, target=target,
    in_a=!is.na(ai), in_b=!is.na(bi), membership=as.character(
      membership(!is.na(ai), !is.na(bi))), loop=source == target,
    a_weight=rep(NA_real_, length(ids)), b_weight=rep(NA_real_, length(ids)),
    weight_delta_a_minus_b=rep(NA_real_, length(ids)),
    a_sign=rep(NA_real_, length(ids)), b_sign=rep(NA_real_, length(ids)),
    sign_agreement=rep(NA, length(ids)), stringsAsFactors=FALSE)
  if (weights) {
    edge_membership$a_weight <- a_weights[a_index[ai]]
    edge_membership$b_weight <- b_weights[b_index[bi]]
    edge_membership$weight_delta_a_minus_b[shared] <-
      edge_membership$a_weight[shared] - edge_membership$b_weight[shared]
  }
  if (signs) {
    edge_membership$a_sign <- a_signs[a_index[ai]]
    edge_membership$b_sign <- b_signs[b_index[bi]]
    edge_membership$sign_agreement[shared] <-
      edge_membership$a_sign[shared] == edge_membership$b_sign[shared]
  }
  counts <- function(table, element) {
    intersection <- sum(table$in_a & table$in_b)
    union <- nrow(table)
    data.frame(element=element, a_count=sum(table$in_a), b_count=sum(table$in_b),
      intersection_count=intersection, union_count=union,
      a_only=sum(table$in_a & !table$in_b), b_only=sum(!table$in_a & table$in_b),
      jaccard=if (union) intersection / union else NA_real_,
      status=if (union) "ok" else "empty_universe", stringsAsFactors=FALSE)
  }
  summary <- rbind(counts(node_membership, "nodes"), counts(edge_membership, "edge_records"))
  summary$direction <- params$a_direction
  summary$node_universe <- params$node_universe
  summary$node_namespace <- params$node_namespace
  summary$edge_namespace <- params$edge_namespace
  summary$excluded_a_edge_records <- sum(!a_keep)
  summary$excluded_b_edge_records <- sum(!b_keep)
  summary$weights_selected <- weights
  summary$signs_selected <- signs
  summary$shared_weight_pairs <- if (weights) sum(shared) else 0L
  summary$shared_sign_pairs <- if (signs) sum(shared) else 0L
  summary$sign_agreements <- if (signs) sum(edge_membership$sign_agreement, na.rm=TRUE) else 0L
  list(nodes=node_membership, edges=edge_membership, summary=summary)
}

.network_compare_runner <- function(readers, writers, params, context) {
  result <- .network_compare(readers$a_nodes()$table, readers$b_nodes()$table,
    readers$a_edges()$table, readers$b_edges()$table, params)
  for (name in names(result)) .table(writers, name, result[[name]])
  invisible(NULL)
}
