# Embed every passage with another model, into a side table, so search can be
# scored with it (eval/run_eval.R --embeddings=<tag>) without touching the
# main index.
#
#   Rscript scripts/embed_experiment.R <tag> <ollama model> [document prefix]
#
#   Rscript scripts/embed_experiment.R nomic-prefixed nomic-embed-text "search_document: "
#
# (The EmbeddingGemma lane search uses is no longer an experiment: R/lanes.R
# builds it beside the index, and ingest_all() keeps it current.)
#
# Writes data/experiments/<tag>.duckdb with one row per passage: doc_id,
# chunk_id and the vector. The prefix is what the model's card asks for on
# documents; search adds the matching query prefix (see EMBED_EXPERIMENTS in
# R/search.R).

suppressPackageStartupMessages({ library(DBI); library(duckdb) })
source("R/fetch_common.R"); source("R/config.R")
a <- commandArgs(TRUE)
if (length(a) < 2) stop("usage: Rscript scripts/embed_experiment.R <tag> <model> [prefix]", call. = FALSE)
tag <- a[1]; model <- a[2]; prefix <- if (length(a) > 2) a[3] else ""
cfg <- kb_config()

con <- dbConnect(duckdb(), cfg$store_path, read_only = TRUE)
ch <- dbGetQuery(con, "SELECT e.doc_id, e.chunk_id, e.context, d.text[e.start:e.end] AS text
                         FROM embeddings e JOIN documents d USING (doc_id) WHERE e.plan_id = 'dhcs_apl'")
dbDisconnect(con, shutdown = TRUE)
input <- paste0(prefix, ch$context, "\n", ch$text)

embed <- function(x) httr2::request(paste0(cfg$ollama_base_url, "/api/embed")) |>
  httr2::req_body_json(list(model = model, input = as.list(x), keep_alive = -1, truncate = TRUE)) |>
  httr2::req_timeout(600) |> httr2::req_retry(max_tries = 3) |>
  httr2::req_perform() |> httr2::resp_body_json(simplifyVector = TRUE)

t0 <- Sys.time(); bs <- 32L; out <- vector("list", ceiling(length(input) / bs))
for (i in seq_along(out)) {
  j <- ((i - 1) * bs + 1):min(i * bs, length(input))
  out[[i]] <- embed(input[j])$embeddings
  if (i %% 50 == 0) message(sprintf("%s: %d/%d passages, %.1f min", tag, max(j), length(input),
                                    as.numeric(Sys.time() - t0, units = "mins")))
}
m <- do.call(rbind, out)
dir.create(file.path(dirname(cfg$store_path), "experiments"), showWarnings = FALSE)
path <- file.path(dirname(cfg$store_path), "experiments", paste0(tag, ".duckdb"))
unlink(path)
oc <- dbConnect(duckdb(), path)
dbExecute(oc, sprintf("CREATE TABLE emb (doc_id INTEGER, chunk_id INTEGER, embedding FLOAT[%d])", ncol(m)))
df <- data.frame(doc_id = ch$doc_id, chunk_id = ch$chunk_id)
df$embedding <- lapply(seq_len(nrow(m)), function(i) m[i, ])
duckdb::duckdb_register(oc, "tmp", df)
dbExecute(oc, sprintf("INSERT INTO emb SELECT doc_id, chunk_id, embedding::FLOAT[%d] FROM tmp", ncol(m)))
dbDisconnect(oc, shutdown = TRUE)
message(sprintf("%s: %d passages, %d dimensions, %.1f min -> %s", tag, nrow(m), ncol(m),
                as.numeric(Sys.time() - t0, units = "mins"), path))
