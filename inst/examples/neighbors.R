# A within-population embedding with 30 cells. Requires scwbRepresentation.
library(scworkbench)
set.seed(22)
ids <- paste0("cell", 1:30)
z <- matrix(rnorm(90), nrow = 30, dimnames = list(ids, NULL))
path <- tempfile()
b <- wb_init_bundle(path)
wb_define_cells(b, ids)
wb_add_space(b, "latent", z)
wb_close_bundle(b)

wb <- scwbClient::scwb_open(path, packs = c("scwbRepresentation", "scwbNetworks"))
nn <- wb$ops$knn_neighbors(space = "latent", query_cells = ids, candidate_cells = ids,
                            k = 5L, backend = "rann_exact")
g <- wb$ops$graph_from_neighbors(neighbors = nn$neighbors, k = 5L)
part <- wb$ops$graph_communities(source = g$result, weight_attribute = "weight",
                                  seed = 37L, iterations = 2L, resolution = 0.8)
out <- wb$ops$communities_to_cells(memberships = part$memberships, space = "latent")
saved <- wb$keep(out)
print(table(saved$clusters$data()))
wb$close()
