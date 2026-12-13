# The fusion constant and lane weights, around the best of grid.R.
#   Rscript eval/rerank/grid_k.R
source("eval/rerank/grid.R")
g <- c("main", "gemma"); g3 <- c("main", "gemma", "nomic-prefixed")
configs <- list(
  "shipped"                         = list(),
  "no title, gemma, k 5"            = list(w_title = 0, vector_lanes = g, k_rrf = 5),
  "no title, gemma, k 10"           = list(w_title = 0, vector_lanes = g, k_rrf = 10),
  "no title, gemma, k 20"           = list(w_title = 0, vector_lanes = g, k_rrf = 20),
  "no title, gemma, k 30"           = list(w_title = 0, vector_lanes = g, k_rrf = 30),
  "title 0.5, gemma, k 10"          = list(w_title = 0.5, vector_lanes = g, k_rrf = 10),
  "title 0.5, gemma, k 20"          = list(w_title = 0.5, vector_lanes = g, k_rrf = 20),
  "no title, gemma, k 10, bm25 0.5" = list(w_title = 0, vector_lanes = g, k_rrf = 10, w_bm25 = 0.5),
  "no title, gemma, k 10, vec 1"    = list(w_title = 0, vector_lanes = g, k_rrf = 10, w_vector = 1),
  "no title, 3 emb, k 10"           = list(w_title = 0, vector_lanes = g3, k_rrf = 10),
  "no title, 3 emb, k 20"           = list(w_title = 0, vector_lanes = g3, k_rrf = 20),
  "no title, nomic only, k 10"      = list(w_title = 0, k_rrf = 10),
  "shipped lanes, k 10"             = list(k_rrf = 10))
print(run_grid(configs), row.names = FALSE)
