# Document expansion, experiment: for every passage, a local model writes the
# questions it answers in the words staff use, once, at build time. Search
# can then match "over the phone" to a passage that says "audio-only
# telehealth" by words alone, with no model at search time.
#
#   Rscript eval/expansion/generate.R [--model apl-qwen3.5:latest] [--limit N]
#
# Writes data/experiments/expansion.jsonl, one line per passage, and resumes
# where it stopped: passages already written are skipped. Passages go in a
# seeded random order, so a partial file covers every letter evenly and can
# be scored before the run ends (eval/expansion/score.R).
#
# The writer is a local model on purpose. The harder question set was
# written by Claude subagents from sampled passages; questions for those
# same passages from the same kind of writer would match them for that
# reason alone. And a server adding next month's letters can run a local
# model, not a chat session.

local({
  d <- normalizePath(getwd(), winslash = "/")
  while (!file.exists(file.path(d, "plans", "registry.yml")) && dirname(d) != d) d <- dirname(d)
  setwd(d)
})
suppressMessages(source("R/search.R"))

argv <- commandArgs(TRUE)
arg <- function(name, default) if (name %in% argv) argv[match(name, argv) + 1] else default
model <- arg("--model", "apl-qwen3.5:latest")
limit <- as.integer(arg("--limit", NA))
n_q <- 3L

cfg <- kb_config()
out <- file.path(dirname(cfg$store_path), "experiments", "expansion.jsonl")
dir.create(dirname(out), showWarnings = FALSE, recursive = TRUE)

con <- dbConnect(duckdb(), cfg$store_path, read_only = TRUE)
ch <- dbGetQuery(con, sprintf(
  "SELECT e.doc_id, e.chunk_id, e.policy_number AS id, e.title, d.text[e.start:e.end] AS text
     FROM embeddings e JOIN documents d USING (doc_id) WHERE e.plan_id = '%s' ORDER BY e.chunk_id", SEARCH_SOURCE))
dbDisconnect(con, shutdown = TRUE)
set.seed(20261214)
ch <- ch[sample(nrow(ch)), , drop = FALSE]

done <- if (file.exists(out)) {
  l <- readLines(out, warn = FALSE)
  vapply(l, function(x) tryCatch(jsonlite::fromJSON(x)$chunk_id, error = function(e) NA_integer_), 1L, USE.NAMES = FALSE)
} else integer()
todo <- ch[!ch$chunk_id %in% done, , drop = FALSE]
if (!is.na(limit)) todo <- utils::head(todo, limit)
message(sprintf("%s: %d passages, %d done, %d to write", model, nrow(ch), length(done), nrow(todo)))

prompt_for <- function(title, text) paste0(
  "Below is a passage from a California Department of Health Care Services All Plan Letter to Medi-Cal managed care plans",
  if (nzchar(title %||% "")) sprintf(" (\"%s\")", clean_title(title)), ".\n\n",
  "Write ", n_q, " different questions that this passage answers, the way clinic, call-centre or health plan staff ",
  "would ask them: in everyday words rather than the passage's official terms. ",
  "One question per line, no numbering, nothing else.\n\nPassage:\n", substr(gsub("\\s+", " ", text), 1, 3000))

parse_questions <- function(x) {
  l <- trimws(sub("^\\s*([-*•]|\\d+[.)])\\s*", "", strsplit(x %||% "", "\n")[[1]]))
  l <- l[nchar(l) >= 12 & !grepl("^(here are|questions?:)", l, ignore.case = TRUE)]
  utils::head(l, n_q)
}

t0 <- Sys.time()
for (i in seq_len(nrow(todo))) {
  r <- todo[i, ]
  res <- tryCatch(
    httr2::request(paste0(sub("/+$", "", cfg$ollama_base_url), "/api/generate")) |>
      httr2::req_body_json(list(model = model, prompt = prompt_for(r$title, r$text), stream = FALSE, think = FALSE,
                                keep_alive = "30m", options = list(num_predict = 140, temperature = 0.3))) |>
      httr2::req_timeout(300) |> httr2::req_retry(max_tries = 3) |>
      httr2::req_perform() |> httr2::resp_body_json(),
    error = function(e) { message("passage ", r$chunk_id, ": ", conditionMessage(e)); NULL })
  if (is.null(res)) next
  q <- parse_questions(res$response)
  if (!length(q)) next
  cat(jsonlite::toJSON(list(chunk_id = r$chunk_id, doc_id = r$doc_id, id = r$id, model = model, questions = q),
                       auto_unbox = TRUE), "\n", file = out, append = TRUE, sep = "")
  if (i %% 100 == 0) {
    el <- as.numeric(Sys.time() - t0, units = "hours")
    message(sprintf("%d/%d, %.2f h, about %.1f h left", i, nrow(todo), el, el / i * (nrow(todo) - i)))
  }
}
message(sprintf("done: %d written in %.1f h -> %s", nrow(todo), as.numeric(Sys.time() - t0, units = "hours"), out))
