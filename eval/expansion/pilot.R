# The pilot set: the first 3,000 passages in generate.R's seeded order,
# without the pages the harder set's questions were written from, written
# out as shards for writers other than generate.R (Fable subagents), with
# the same instructions generate.R gives the local model.
#
#   Rscript eval/expansion/pilot.R [--n 3000] [--shards 24]
#
# data/experiments/pilot_chunks.csv lists the pilot's passages; score.R
# --only reads it, so every writer is scored on the same passages.

local({
  d <- normalizePath(getwd(), winslash = "/")
  while (!file.exists(file.path(d, "plans", "registry.yml")) && dirname(d) != d) d <- dirname(d)
  setwd(d)
})
suppressMessages(source("R/search.R"))
argv <- commandArgs(TRUE)
arg <- function(name, default) if (name %in% argv) argv[match(name, argv) + 1] else default
n <- as.integer(arg("--n", 3000)); shards <- as.integer(arg("--shards", 24))
cfg <- kb_config()
con <- dbConnect(duckdb(), cfg$store_path, read_only = TRUE)
ch <- dbGetQuery(con, sprintf(
  "SELECT e.doc_id, e.chunk_id, e.policy_number AS id, e.title, e.page, d.text[e.start:e.end] AS text
     FROM embeddings e JOIN documents d USING (doc_id) WHERE e.plan_id = '%s' ORDER BY e.chunk_id", SEARCH_SOURCE))
dbDisconnect(con, shutdown = TRUE)
set.seed(20261214)                       # generate.R's order
ch <- ch[sample(nrow(ch)), , drop = FALSE]

# The harder set's source passages: every passage on that letter's page,
# and any passage holding the start of the quoted text.
tp <- utils::read.csv("eval/hard/passages.csv", colClasses = "character")
norm <- function(x) gsub("\\s+", " ", tolower(x))
held <- vapply(seq_len(nrow(ch)), function(i) {
  m <- tp$letter == ch$id[i]
  any(m) && (any(as.integer(tp$page[m]) == ch$page[i]) ||
             any(vapply(tp$passage[m], function(p) grepl(substr(norm(p), 1, 80), norm(ch$text[i]), fixed = TRUE), NA)))
}, NA)
cat(sprintf("%d passages held out as the harder set's sources\n", sum(held)))

pilot <- utils::head(ch[!held, , drop = FALSE], n)
out <- file.path(dirname(cfg$store_path), "experiments")
utils::write.csv(data.frame(chunk_id = pilot$chunk_id), file.path(out, "pilot_chunks.csv"), row.names = FALSE)
dir.create(file.path(out, "fable"), showWarnings = FALSE)
s <- split(seq_len(nrow(pilot)), rep(seq_len(shards), length.out = nrow(pilot)))
for (k in seq_along(s)) {
  f <- file.path(out, "fable", sprintf("shard_%02d.jsonl", k))
  writeLines(vapply(s[[k]], function(i) jsonlite::toJSON(list(chunk_id = pilot$chunk_id[i], letter_title = clean_title(pilot$title[i]),
    passage = substr(gsub("\\s+", " ", pilot$text[i]), 1, 3000)), auto_unbox = TRUE), ""), f)
}
cat(sprintf("%d pilot passages in %d shards of about %d -> %s\n", nrow(pilot), length(s), length(s[[1]]), file.path(out, "fable")))
