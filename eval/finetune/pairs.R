# Training pairs for fine-tuning the second lane's embedding model
# (EmbeddingGemma) on how readers ask about these letters: each generated
# question with the passage it was written from, in exactly the text the
# app embeds -- the lane's document prefix + context + passage (build_lane()
# in R/lanes.R) and the query prefix + question (VECTOR_LANES in R/search.R).
#
#   Rscript eval/finetune/pairs.R [--source data/experiments/expansion_fable.jsonl]
#
# Writes data/experiments/finetune/{train,val}.jsonl ({query, positive,
# chunk_id, letter}) and val_corpus.jsonl. A tenth of the passages, chosen by
# a fixed seed, are held out for validation with all their questions. The
# questions come only from the pilot's passages, so no pair touches a page
# the harder set's questions were written from.

local({
  d <- normalizePath(getwd(), winslash = "/")
  while (!file.exists(file.path(d, "plans", "registry.yml")) && dirname(d) != d) d <- dirname(d)
  setwd(d)
})
suppressMessages(source("R/lanes.R"))
argv <- commandArgs(TRUE)
src <- if ("--source" %in% argv) argv[match("--source", argv) + 1] else "data/experiments/expansion_fable.jsonl"
cfg <- kb_config()
spec <- LANE_SPECS$gemma

exp <- lapply(readLines(src, warn = FALSE), jsonlite::fromJSON)
q <- do.call(rbind, lapply(exp, function(e) data.frame(chunk_id = e$chunk_id, question = e$questions)))
con <- dbConnect(duckdb(), cfg$store_path, read_only = TRUE)
ch <- dbGetQuery(con, "SELECT e.doc_id, e.chunk_id, e.policy_number AS letter, e.context, d.text[e.start:e.end] AS text
                         FROM embeddings e JOIN documents d USING (doc_id)")
dbDisconnect(con, shutdown = TRUE)
ch$positive <- paste0(spec$doc_prefix, ch$context, "\n", ch$text)


pid <- unique(q$chunk_id)
set.seed(7)
val_ids <- sample(pid, round(length(pid) / 10))
q$query <- paste0(spec$query_prefix, q$question)
q <- merge(q, ch[, c("chunk_id", "letter", "positive")], by = "chunk_id")
out <- file.path(dirname(cfg$store_path), "experiments", "finetune")
dir.create(out, showWarnings = FALSE, recursive = TRUE)
w <- function(d, f) writeLines(vapply(seq_len(nrow(d)), function(i) jsonlite::toJSON(as.list(d[i, ]), auto_unbox = TRUE), ""), file.path(out, f))
set.seed(11)
tr <- q[!q$chunk_id %in% val_ids, c("query", "positive", "chunk_id", "letter")]
w(tr[sample(nrow(tr)), ], "train.jsonl")
w(q[q$chunk_id %in% val_ids, c("query", "positive", "chunk_id", "letter")], "val.jsonl")
# Validation searches every pilot passage, so a held-out question has 2,999
# wrong passages to beat, many from its own letter.
w(ch[ch$chunk_id %in% pid, c("chunk_id", "letter", "positive")], "val_corpus.jsonl")
nc <- nchar(ch$positive[ch$chunk_id %in% pid])
cat(sprintf("%d training pairs from %d passages; %d validation questions on %d held-out passages; corpus %d\n",
            nrow(tr), length(setdiff(pid, val_ids)), sum(q$chunk_id %in% val_ids), length(val_ids), sum(ch$chunk_id %in% pid)))
cat(sprintf("passage length: median %.0f chars, 90%% %.0f, max %.0f\n", median(nc), quantile(nc, .9), max(nc)))
